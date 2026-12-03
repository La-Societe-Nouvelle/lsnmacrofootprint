# La Societe Nouvelle

check_nrg_obs_accounts_output_data <- function(
  years = 2010:2025,
  use_temp_data = TRUE,
  verbose = FALSE,
  refresh_sources = FALSE
) {
  if (verbose) message("Check output data for NRG accounts (observed data)")
  # -------------------------------------------------------------------
  # Utils

  format_percent <- function(x) round(100 * x, digits = 1)

  section_title <- function(title) {
    cat("\n", strrep("-", 80), "\n", title, "\n", strrep("-", 80), "\n", sep = "")
  }
  empty_check <- function(years) {
    tibble(
      year = as.character(years),
      status = "NOK",
      available_data_fr = 0,
      available_data_row = 0,
      available_data_countries = 0
    )
  }

  check_country_industry <- function(data) {
    n_industries <- nrow(figaro_industries)
    n_countries <- nrow(figaro_countries)
    n_row_countries <- n_countries - 1

    map_dfr(years, function(y) {
      year_data <- data %>%
        filter(year == y) %>%
        filter(
          country %in% figaro_countries$country,
          industry %in% figaro_industries$industry
        ) %>%
        distinct(country, industry)

      if (nrow(year_data) == 0) return(empty_check(y))

      tibble(
        year = y,
        status = "OK",
        available_data_fr = format_percent(
          nrow(year_data %>% filter(country == "FR") %>% distinct(industry)) / n_industries
        ),
        available_data_row = format_percent(
          nrow(year_data %>% filter(country != "FR")) / (n_row_countries * n_industries)
        ),
        available_data_countries = format_percent(
          nrow(year_data %>% distinct(country)) / n_countries
        )
      )
    })
  }

  years <- as.character(years)
  source("utils/utils_accounts_sources.R", encoding = "UTF-8-BOM")
  source("obs_accounts/nrg/nrg_accounts_sources.R", encoding = "UTF-8-BOM")
  # use_temp_data = FALSE remains an explicit refresh request for existing callers.
  refresh_sources <- isTRUE(refresh_sources) || !isTRUE(use_temp_data)
  load_source <- function(loader) {
    load_accounts_source_for_check(loader, years, refresh_sources, verbose)
  }

  # -------------------------------------------------------------------
  # Metadata

  if (verbose) cat("Loading metadata...\n")

  figaro_industries <- read_delim(
      "metadata/metadata_figaro_industries.csv",
      delim = ";",
      show_col_types = FALSE
    ) %>%
    filter(code != "TOTAL") %>%
    rename(industry = code) %>%
    select(industry)

  figaro_countries <- read_delim(
      "metadata/metadata_figaro_countries.csv",
      delim = ";",
      show_col_types = FALSE
    ) %>%
    rename(country = code) %>%
    select(country)

  # -------------------------------------------------------------------
  # Coverage of the exact Eurostat source used by the builder, before imputation.

  # Memes series ecartees que le builder (estimees par similarite).
  eurostat_data <- load_source(load_eurostat_nrg_source)
  if (nrow(eurostat_data) > 0L) {
    eurostat_data <- eurostat_data %>%
      anti_join(nrg_excluded_eurostat_series(), by = c("country", "industry"))
  }
  eurostat_check <- check_country_industry(eurostat_data)

  # JRC (2015) : charge par le builder, qui s'arrete si la source est illisible.
  jrc_data <- load_source(load_jrc_nrg_source)
  jrc_check <- paste0(
    "JRC FIGARO-E3 2015 : ",
    if (nrow(jrc_data) > 0L) paste0(n_distinct(jrc_data$country), " pays") else "indisponible"
  )

  # Agregats FIGARO : intensites et imputation par similarite.
  figaro <- check_figaro_accounts_sources(years, refresh_sources, verbose)
  synthesis <- eurostat_check %>%
    require_accounts_source_loaded(jrc_data) %>%
    require_accounts_sources(figaro$reports$figaro_main_aggregates)

  section_title("Eurostat env_ac_pefasu")
  print(eurostat_check)
  section_title("JRC")
  cat(jrc_check, "\n")
  section_title("FIGARO main aggregates")
  print(figaro$reports$figaro_main_aggregates)
  section_title("Synthese")
  print(synthesis)
  invisible(list(
    eurostat = eurostat_check,
    jrc = jrc_check,
    figaro_main_aggregates = figaro$reports$figaro_main_aggregates,
    synthesis = synthesis,
    source_errors = c(
      Filter(Negate(is.null), list(
        eurostat = attr(eurostat_data, "source_error"),
        jrc = attr(jrc_data, "source_error")
      )),
      figaro$source_errors
    )
  ))
}
