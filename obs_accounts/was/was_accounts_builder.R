# La Société Nouvelle

#' ----------------------------------------------------------------------------------------------------
#' Environmental accounts builder for waste generation (WAS)
#'
#' Main sources :
#'   - Generation of waste by waste category, hazardousness and NACE Rev. 2 activity (Eurostat)
#'      Source : https://ec.europa.eu/eurostat/databrowser/view/env_wasgen/default/table?lang=fr
#'   - Waste by sector (OECD)
#'      Source : https://data-explorer.oecd.org/vis?df[ds]=DisseminateFinalDMZ&df[id]=DSD_WSECTOR%40DF_WSECTOR&df[ag]=OECD.ENV.EPI&dq=FRA.A.TOTAL.T.A%2BA01%2BB%2BC%2BC10T12%2BC13T15%2BC16%2BC17_18%2BC17%2BC18%2BC19%2BC20_21%2BC20T22%2BC22%2BC23%2BC24_25%2BC24T33%2BC24%2BC25T28%2BC25%2BC26T30%2BC29_30%2BC29T33%2BC31T33%2BD%2BE%2BF%2BT%2BT98%2B_O%2B_T&lom=LASTNPERIODS&lo=1&to[TIME_PERIOD]=false&vw=tb
#'
#' Output data
#'   Accounts are in tonnes (T)
#'
#' Missing values filled by proxy using industry and country similarity.#
#'
#' to execute: build_was_obs_accounts()

build_was_obs_accounts <- function(
  years = seq(2010, 2022, 2),
  use_temp_data = TRUE,
  verbose = FALSE,
  write_output = TRUE
) {
  if (verbose) message("Build WAS accounts for observed data")
  # -------------------------------------------------------------------
  # Utils

  source("utils/utils_figaro_data.R")
  source("utils/utils_imputations.R")
  source("utils/utils_proxy_by_similarity.R")
  source("utils/utils_outliers.R")
  source("utils/utils_accounts_sources.R", encoding = "UTF-8-BOM")
  source("obs_accounts/was/was_accounts_sources.R", encoding = "UTF-8-BOM")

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

  eurostat_correspondence_table_nace_r2 <- read_delim(
      "obs_accounts/was/eurostat_correspondence_table_nace_r2.csv",
      delim = ";",
      show_col_types = FALSE
    ) %>%
    rename(industry = figaro_industry) %>%
    select(industry, nace_r2)

  table_passage_ocde_data <- read_delim(
      "obs_accounts/was/table_passage_ocde.csv",
      delim = ";",
      show_col_types = FALSE
    ) %>%
    rename(
      industry = figaro_industry
    ) %>%
    select(oecd_activity, oecd_activity_level, industry)

  # -------------------------------------------------------------------
  if (verbose) cat("Metadata loaded\n")

  # FIGARO Economic data

  if (verbose) cat("Loading FIGARO data...\n")

  if (verbose) print("Load FIGARO data")

  main_aggregates_data_raw <- map_dfr(
    years$year,
    load_local_figaro_main_aggregates
  )

  main_aggregates_data <- main_aggregates_data_raw %>%
    filter(industry != "TOTAL") %>%
    pivot_wider(names_from = aggregate, values_from = value) %>%
    select(country, industry, year, NVA, GVA, PRD)

  if (verbose) cat("FIGARO data loaded\n")

  # -------------------------------------------------------------------
  # Eurostat data

  if (verbose) print("Load EUROSTAT data")

  eurostat_data <- load_eurostat_was_source(years$year, use_temp_data, verbose)

  # -------------------------------------------------------------------
  # OECD data

  # Russie ecartee : series OCDE erratiques (ex. categorie "_O" : 16,9 Mt en 2010,
  # 104,8 Mt en 2011, 18,3 Mt en 2012). Ses valeurs sont imputees par similarite.
  oecd_data <- load_oecd_was_source(years$year, use_temp_data, verbose) %>%
    filter(country != "RU")

  # -------------------------------------------------------------------
  # Building WAS impact vector


  if (verbose) cat("Building FIGARO accounts...\n")

  if (verbose) print("Build accounts data")

  # -------------------------
  # Accounts data based on Eurostat data

  # use VA to split impacts between FIGARO industries
  va_distribution_eurostat_nace_r2 <- eurostat_correspondence_table_nace_r2 %>%
    merge(main_aggregates_data) %>%
    group_by(country, nace_r2) %>%
    mutate(split_base = get_split_base(NVA, GVA, PRD)) %>% # NVA, sinon GVA, sinon PRD
    group_by(year, country, nace_r2) %>%
    mutate(share_nace_r2 = split_base / sum(split_base, na.rm = TRUE)) %>%
    ungroup() %>%
    select(year, country, industry, nace_r2, share_nace_r2)

  eurostat_was_accounts <- eurostat_data %>%
    merge(va_distribution_eurostat_nace_r2) %>%
    mutate(
      eurostat_value = waste_generation * share_nace_r2,
      eurostat_flag = ""
    ) %>%
    filter(eurostat_value >= 0) %>%
    select(year, country, industry, eurostat_value, eurostat_flag)

  # -------------------------
  # Accounts data based on OECD data

  # use VA to split impacts between FIGARO industries
  va_distribution_oecd_activities <- table_passage_ocde_data %>%
    merge(main_aggregates_data) %>%
    group_by(country, oecd_activity, oecd_activity_level) %>%
    mutate(split_base = get_split_base(NVA, GVA, PRD)) %>% # NVA, sinon GVA, sinon PRD
    group_by(year, country, oecd_activity, oecd_activity_level) %>%
    mutate(share_oecd_activity = split_base / sum(split_base, na.rm = TRUE)) %>%
    ungroup() %>%
    select(year, country, industry, oecd_activity, oecd_activity_level, share_oecd_activity)

  oecd_was_accounts <- oecd_data %>%
    merge(va_distribution_oecd_activities) %>%
    mutate(
      oecd_value = waste_generation * share_oecd_activity,
      oecd_flag = ""
    ) %>%
    group_by(year, country, industry) %>%
    slice_min(oecd_activity_level, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    filter(oecd_value >= 0) %>%
    select(year, country, industry, oecd_value, oecd_flag)

  # -------------------------
  # Accounts data

  # Une source par serie (pays x branche) : Eurostat si la serie a au moins une
  # valeur Eurostat, sinon OCDE. Les annees manquantes (Eurostat est biennal)
  # sont completees dans la serie par complete_series(), pas par l'autre source.
  figaro_was_accounts_raw <- figaro_industries %>%
    merge(figaro_countries) %>%
    crossing(years) %>%
    left_join(
      eurostat_was_accounts,
      by = c("year", "country", "industry")
    ) %>%
    left_join(
      oecd_was_accounts,
      by = c("year", "country", "industry")
    ) %>%
    group_by(country, industry) %>%
    mutate(use_eurostat = any(!is.na(eurostat_value))) %>%
    ungroup() %>%
    mutate(
      value = if_else(use_eurostat, eurostat_value, oecd_value),
      flag = if_else(use_eurostat, eurostat_flag, oecd_flag),
    ) %>%
    select(year, country, industry, value, flag)

  # -------------------------
  # Industries extractives (B) : dechets estimes a partir de l'extraction
  #
  # Pour les pays sans donnee de dechets pour B, les dechets sont estimes par
  # type de matiere extraite (UNEP) : dechets_B = somme(coef_k x extraction_k),
  # k = combustibles fossiles, minerais metalliques, mineraux non metalliques.
  # Les coefficients (positifs ou nuls, sans constante) sont estimes sur les
  # pays-annees observes. Une imputation par similarite fondee sur la VA ou la
  # production ne distingue pas mines metalliques et hydrocarbures.

  if (verbose) cat("Estimating mining waste from extraction...\n")

  unep_extraction_data <- load_unep_extraction_was_source(years$year, use_temp_data, verbose)

  extraction_categories <- c("fossil_fuels", "metal_ores", "non_metallic_minerals")

  mining_waste_observations <- figaro_was_accounts_raw %>%
    filter(industry == "B", !is.na(value)) %>%
    inner_join(unep_extraction_data, by = c("year", "country")) %>%
    filter(if_all(all_of(extraction_categories), ~ !is.na(.x)))

  # Moindres carres sous contrainte de positivite : meilleur ajustement parmi
  # les sous-ensembles de categories dont tous les coefficients sont >= 0.
  mining_waste_coefs <- setNames(rep(0, length(extraction_categories)), extraction_categories)
  best_sse <- sum(mining_waste_observations$value^2)
  for (n_categories in seq_along(extraction_categories)) {
    for (categories in combn(extraction_categories, n_categories, simplify = FALSE)) {
      x <- as.matrix(mining_waste_observations[, categories])
      coefs <- qr.solve(x, mining_waste_observations$value)
      sse <- sum((mining_waste_observations$value - x %*% coefs)^2)
      if (all(coefs >= 0) && sse < best_sse) {
        best_sse <- sse
        mining_waste_coefs[] <- 0
        mining_waste_coefs[categories] <- coefs
      }
    }
  }

  if (verbose) {
    cat("Mining waste coefficients (t waste / t extracted):\n")
    print(round(mining_waste_coefs, 3))
  }

  mining_waste_estimates <- unep_extraction_data %>%
    mutate(
      industry = "B",
      mining_waste_value = as.numeric(
        as.matrix(across(all_of(extraction_categories), ~ coalesce(.x, 0))) %*% mining_waste_coefs
      )
    ) %>%
    select(year, country, industry, mining_waste_value)

  # Complete with similarity
  # 1. series partiellement observees : interpolation / extrapolation (flag "r")
  # 2. B sans donnee : estimation par l'extraction (flag "e")
  # 3. autres valeurs manquantes : proxy par similarite (flag "e")
  figaro_was_accounts <- figaro_was_accounts_raw %>%
    complete_series(min_value = 0) %>%
    left_join(mining_waste_estimates, by = c("year", "country", "industry")) %>%
    mutate(
      use_extraction = is.na(value) & !is.na(mining_waste_value),
      value = if_else(use_extraction, mining_waste_value, value),
      flag = if_else(use_extraction, "e", flag)
    ) %>%
    select(year, country, industry, value, flag) %>%
    proxy_missing_value_by_similarity(., "WAS", min_value = 0, default_value = 0) %>%
    select(year, country, industry, value, flag)

  # Check
  size <- nrow(years)*nrow(figaro_industries)*nrow(figaro_countries)
  if (nrow(figaro_was_accounts) != size) {
    error_data <<- figaro_was_accounts
    stop("ERROR - Wrong size for obs accounts (WAS)")
  } else if (any(is.na(figaro_was_accounts$value))) {
    error_data <<- figaro_was_accounts
    stop("ERROR - NA values in obs accounts (WAS)")
  }

  if (verbose) message("Accounts ready !")

  # -------------------------------------------------------------------
  # Formatting data

  formatted_data <- figaro_was_accounts %>%
    mutate(
      serie_id    = "was_obs",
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
    accounts_data_path  <- file.path(output_dir, "accounts_obs_was.csv")
    write.csv(formatted_data, accounts_data_path, row.names = FALSE)
  }

  # Return
  return(formatted_data)
}
