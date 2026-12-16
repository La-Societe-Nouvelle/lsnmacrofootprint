# La Société Nouvelle

#' ----------------------------------------------------------------------------------------------------
#' Non-financial FIGARO accounts builder for hazardous substances use (HAZ)
#'
#' Main sources :
#'   - PRODCOM (Eurostat), total and sold production
#'   - Production of chemicals by hazard class, env_chmhaz (Eurostat)
#'   - Fertilizers production (FAOSTAT), for countries outside PRODCOM
#'   - FIGARO (C20 output and intermediate uses of C20 products)
#'
#' Output data
#'   Accounts are in tonnes
#'
#' Production is estimated for every FIGARO country, then allocated to users:
#' captive use to the producing C20 industry, sales to the purchasers of C20
#' products, domestic and foreign.
#'
#' build_haz_obs_accounts()

build_haz_obs_accounts <- function(
  years = 2010:2024,
  use_temp_data = TRUE,
  verbose = FALSE,
  write_output = TRUE
) {
  if (verbose) message("Build HAZ accounts for observed data")
  # -------------------------------------------------------------------
  # Utils

  source("utils/utils_figaro_data.R")
  source("utils/utils_accounts_sources.R", encoding = "UTF-8-BOM")
  source("obs_accounts/haz/haz_accounts_sources.R", encoding = "UTF-8-BOM")
  source("obs_accounts/haz/haz_production.R", encoding = "UTF-8-BOM")
  source("utils/utils_imputations.R")

  # -------------------------------------------------------------------
  # Metadata

  if (verbose) cat("Loading metadata...\n")

  years <- tibble(year = as.character(years))

  figaro_industries <- read_delim(
      "metadata/metadata_figaro_industries.csv",
      delim = ";",
      show_col_types = FALSE
    ) %>%
    filter(code != "TOTAL") %>%
    rename(
      industry = code
    ) %>%
    select(industry)

  figaro_countries <- read_delim(
      "metadata/metadata_figaro_countries.csv",
      delim = ";",
      show_col_types = FALSE
    ) %>%
    rename(
      country = code
    ) %>%
    select(country)

  haz_countries <- read_delim(
    "obs_accounts/haz/haz_countries.csv",
    delim = ";",
    show_col_types = FALSE
  )

  # -------------------------------------------------------------------
  if (verbose) cat("Metadata loaded\n")

  # FIGARO Economic data

  if (verbose) cat("Loading FIGARO data...\n")

  main_aggregates_data_raw <- map_dfr(
    years$year,
    load_local_figaro_main_aggregates
  )

  prd_c20 <- main_aggregates_data_raw %>%
    filter(industry == "C20", aggregate == "PRD") %>%
    transmute(year = as.character(year), country, prd = value)

  if (verbose) cat("FIGARO data loaded\n")

  # -------------------------------------------------------------------
  # FIGARO Economic data (C20 ressources)

  if (verbose) cat("Loading FIGARO chemicals inputs data...\n")

  intermediate_inputs_c20_data_raw <- map_dfr(
    years$year,
    load_local_figaro_intermediate_inputs,
    resource_industries = "C20"
  )

  figaro_resource_c20 <- intermediate_inputs_c20_data_raw %>%
    filter(resource_industry == "C20") %>%
    select(year, use_country, use_industry, resource_country, resource_industry, value)

  # -------------------------------------------------------------------
  # Production of hazardous substances by country (tonnes)

  haz_production <- build_haz_production(
    prodcom = load_prodcom_haz_source(years$year, use_temp_data, verbose),
    chmhaz = load_chmhaz_source(years$year, use_temp_data, verbose),
    fertilizers = load_faostat_haz_source(years$year, use_temp_data, verbose),
    prd_c20 = prd_c20,
    countries = haz_countries
  )

  # -------------------------------------------------------------------
  # Use of hazardous substances by country & industry (tonnes)

  # Sales : shares of each user in the intermediate uses of C20 products
  sales_use <- figaro_resource_c20 %>%
    mutate(year = as.character(year)) %>%
    group_by(year, resource_country) %>%
    mutate(share = value / sum(value, na.rm = TRUE)) %>%
    ungroup() %>%
    inner_join(haz_production, by = c("year", "resource_country" = "country")) %>%
    transmute(
      year,
      country = use_country,
      industry = use_industry,
      haz_use = sold * share,
      estimated = haz_use * estimated_share
    )

  # Captive use : consumed by the producing industry
  captive_use <- haz_production %>%
    transmute(
      year,
      country,
      industry = "C20",
      haz_use = captive,
      estimated = haz_use * estimated_share
    )

  haz_use <- bind_rows(sales_use, captive_use) %>%
    group_by(year, country, industry) %>%
    summarise(across(c(haz_use, estimated), ~ sum(.x, na.rm = TRUE)), .groups = "drop")

  # Mass balance : every tonne produced is allocated to a user
  balance <- haz_use %>%
    group_by(year) %>%
    summarise(use = sum(haz_use), .groups = "drop") %>%
    inner_join(
      haz_production %>%
        group_by(year) %>%
        summarise(production = sum(captive + sold), .groups = "drop"),
      by = "year"
    )
  if (any(abs(balance$use / balance$production - 1) > 1e-6)) {
    error_data <<- balance
    stop("ERROR - Production not fully allocated to users (HAZ)")
  }

  # HAZ accounts data for each FIGARO Country/Industry

  if (verbose) cat("Building FIGARO accounts...\n")

  figaro_haz_accounts_raw <- figaro_industries %>%
    merge(figaro_countries) %>%
    crossing(years) %>%
    left_join(
      haz_use,
      by = c("year", "country", "industry")
    ) %>%
    mutate(
      value = round(haz_use, digits = 0),
      flag = if_else(coalesce(estimated > 0.5 * haz_use, FALSE), "e", "")
    ) %>%
    select(year, country, industry, value, flag)

  # Years not covered by PRODCOM
  figaro_haz_accounts <- figaro_haz_accounts_raw %>%
    complete_series(min_value = 0) %>%
    select(year, country, industry, value, flag)

  # Check
  size <- nrow(years)*nrow(figaro_industries)*nrow(figaro_countries)
  if (nrow(figaro_haz_accounts) != size) {
    error_data <<- figaro_haz_accounts
    stop("ERROR - Wrong size for obs accounts (HAZ)")
  } else if (any(is.na(figaro_haz_accounts$value))) {
    error_data <<- figaro_haz_accounts
    stop("ERROR - NA values in obs accounts (HAZ)")
  }

  if (verbose) message("Accounts ready !")

  # -------------------------------------------------------------------
  # Formatting data

  formatted_data <- figaro_haz_accounts %>%
    mutate(
      serie_id    = "haz_obs",
      value       = round(value, digits = 0),
      unit        = "T",
      lastupdate  = Sys.Date()
    ) %>%
    select(serie_id, country, industry, year, value, unit, flag, lastupdate) %>%
    arrange(serie_id, country, industry, year)

  if (verbose) print(formatted_data %>% as_tibble())

  # -------------------------------------------------------------------
  # Save data

  if (write_output) {
    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
    accounts_data_path  <- file.path(output_dir, "accounts_obs_haz.csv")
    write.csv(formatted_data, accounts_data_path, row.names = FALSE)
  }

  # Return
  return(formatted_data)
}
