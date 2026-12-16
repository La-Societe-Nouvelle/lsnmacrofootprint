# La Societe Nouvelle

# Controle des donnees partagees avec le producteur, avant imputation.
# Les caches sont consultes localement ; refresh_sources autorise leur acquisition.
check_haz_obs_accounts_output_data <- function(
  years = 2010:2025,
  use_temp_data = TRUE,
  verbose = FALSE,
  refresh_sources = FALSE
) {

  # --- Sources et perimetre --------------------------------------------------

  source("utils/utils_accounts_sources.R", encoding = "UTF-8-BOM")
  source("obs_accounts/haz/haz_accounts_sources.R", encoding = "UTF-8-BOM")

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

  # PRODCOM publie les pays declarants ; env_chmhaz ne couvre que le total UE27
  # et FAOSTAT est suivi sur le total mondial. Seul PRODCOM est indispensable
  # chaque annee : le recalage est neutre sans env_chmhaz, et FAOSTAT est
  # prolonge a partir de l'annee la plus proche.
  data <- load_source("prodcom", load_prodcom_haz_source)
  if ("total" %in% names(data)) data <- data %>% filter(!is.na(total))
  prodcom <- coverage(data, scope = "country")

  yearly_status <- function(
    data
  ) {
    tibble(year = years, status = if_else(years %in% data$year, "OK", "NOK"))
  }
  chmhaz <- yearly_status(load_source("chmhaz", load_chmhaz_source))
  fertilizers <- load_source("faostat", load_faostat_haz_source)
  faostat <- yearly_status(fertilizers)

  # FIGARO : agregats et consommations intermediaires (achats de C20).
  figaro <- check_figaro_accounts_sources(
    years, refresh_sources, verbose,
    tables = c("main_aggregates", "intermediate_inputs")
  )
  source_errors <- c(source_errors, figaro$source_errors)
  synthesis <- require_accounts_sources(
    prodcom,
    figaro$reports$figaro_main_aggregates,
    figaro$reports$figaro_intermediate_inputs
  )
  synthesis <- require_accounts_source_loaded(synthesis, fertilizers)

  reports <- c(list(prodcom = prodcom, chmhaz = chmhaz, faostat = faostat), figaro$reports, list(synthesis = synthesis))

  # --- Rapports et erreurs de chargement --------------------------------------

  print_accounts_source_checks(reports)
  reports$source_errors <- source_errors
  invisible(reports)
}
