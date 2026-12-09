# La Societe Nouvelle

# Controle des donnees partagees avec le producteur, avant imputation.
# Les caches sont consultes localement ; refresh_sources autorise leur acquisition.
check_geq_obs_accounts_output_data <- function(
  years = 2010:2025,
  use_temp_data = TRUE,
  verbose = FALSE,
  refresh_sources = FALSE
) {

  # --- Sources et perimetre --------------------------------------------------

  source("utils/utils_accounts_sources.R", encoding = "UTF-8-BOM")
  source("obs_accounts/geq/geq_accounts_sources.R", encoding = "UTF-8-BOM")

  years <- as.character(years)
  refresh_sources <- isTRUE(refresh_sources) || !isTRUE(use_temp_data)
  source_errors <- list()

  industries <- read_delim(
    "metadata/metadata_figaro_industries.csv",
    delim = ";",
    show_col_types = FALSE
  ) %>% filter(code != "TOTAL")

  countries <- read_delim(
    "metadata/metadata_figaro_countries.csv",
    delim = ";",
    show_col_types = FALSE
  )$code

  load_source <- function(
    name,
    loader,
    source_years = years
  ) {
    data <- load_accounts_source_for_check(loader, source_years, refresh_sources, verbose)
    error <- attr(data, "source_error")
    if (!is.null(error)) source_errors[[name]] <<- error
    data
  }

  coverage <- function(
    data,
    scope = "industry",
    units = industries$code,
    structural_zero_row = FALSE
  ) {
    accounts_source_coverage(data, years, units, countries, scope, structural_zero_row)
  }

  # --- Disponibilite des sources effectivement utilisees ----------------------

  data <- load_source("ilostat", load_ilostat_geq_source)

  if (nrow(data) > 0L) {
    # Les trois valeurs (hommes, femmes, ensemble) sont requises par secteur.
    data <- data %>%
      filter(!is.na(hourly_rate)) %>%
      distinct(year, country, sector, sex) %>%
      count(year, country, sector) %>%
      filter(n == 3) %>%
      transmute(year, country, industry = sector)
  }

  ilostat <- coverage(data, units = unique(industries$sector))

  # Agregats FIGARO : repartition par branche et imputation par similarite.
  figaro <- check_figaro_accounts_sources(years, refresh_sources, verbose)
  source_errors <- c(source_errors, figaro$source_errors)
  synthesis <- require_accounts_sources(ilostat, figaro$reports$figaro_main_aggregates)

  reports <- c(list(ilostat = ilostat), figaro$reports, list(synthesis = synthesis))

  # --- Rapports et erreurs de chargement --------------------------------------

  print_accounts_source_checks(reports)
  reports$source_errors <- source_errors
  invisible(reports)
}
