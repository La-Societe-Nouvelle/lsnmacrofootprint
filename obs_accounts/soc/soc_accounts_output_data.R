# La Societe Nouvelle

# Controle des donnees partagees avec le producteur, avant imputation.
# Les caches sont consultes localement ; refresh_sources autorise leur acquisition.
check_soc_obs_accounts_output_data <- function(
  years = 2010:2025,
  use_temp_data = TRUE,
  verbose = FALSE,
  refresh_sources = FALSE
) {

  # --- Sources et perimetre --------------------------------------------------

  source("utils/utils_accounts_sources.R", encoding = "UTF-8-BOM")
  source("obs_accounts/soc/soc_accounts_sources.R", encoding = "UTF-8-BOM")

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

  data <- load_source("urssaf", load_urssaf_soc_source)

  if (nrow(data) > 0L) {
    bridge <- read_delim(
      "obs_accounts/soc/table_passage_urssaf.csv",
      delim = ";",
      show_col_types = FALSE
    ) %>% transmute(industry = figaro_industry, secteur_na88)

    data <- data %>%
      filter(!is.na(masse_salariale)) %>%
      inner_join(bridge, by = "secteur_na88", relationship = "many-to-many") %>%
      mutate(year = as.character(annee), country = "FR")
  }

  urssaf <- coverage(data, scope = "fr_industry", structural_zero_row = TRUE)

  # Eurostat : part non marchande ; SIRENE : effectifs par famille (sans annee,
  # situation a la date du stock, appliquee a toutes les annees).
  nonmarket <- coverage(load_source("eurostat_nonmarket", load_eurostat_soc_nonmarket_source), scope = "fr_industry")
  sirene_data <- load_source("sirene", load_sirene_soc_source)
  if (nrow(sirene_data) > 0L) sirene_data <- crossing(sirene_data, year = years)
  sirene <- coverage(sirene_data, scope = "fr_industry")

  # Agregats FIGARO : NVA francaise a laquelle s'applique la part ESS.
  figaro <- check_figaro_accounts_sources(years, refresh_sources, verbose)
  source_errors <- c(source_errors, figaro$source_errors)

  # Le builder s'arrete si une branche francaise a NVA positive n'a pas de
  # masse salariale URSSAF : la couverture doit etre complete sur ces branches.
  # Lecture des fichiers FIGARO deja controles (et rafraichis) ci-dessus.
  fr_required <- map_dfr(years, function(
    year_i
  ) {
    nva <- load_accounts_source_for_check(load_figaro_eco_source, year_i, FALSE, FALSE)
    if (nrow(nva) == 0L) return(tibble(year = character(), industry = character()))
    nva %>%
      filter(country == "FR", aggregate == "NVA", value > 0) %>%
      transmute(year = as.character(year), industry)
  })

  urssaf_cells <- if (nrow(data) > 0L) distinct(data, year, industry) else tibble(year = character(), industry = character())
  missing_fr <- anti_join(fr_required, urssaf_cells, by = c("year", "industry"))

  complete_fr <- tibble(
    year = years,
    status = if_else(years %in% missing_fr$year, "NOK", "OK"),
    missing_industries = vapply(years, function(year_i) {
      paste(sort(missing_fr$industry[missing_fr$year == year_i]), collapse = ", ")
    }, character(1), USE.NAMES = FALSE)
  )

  synthesis <- require_accounts_sources(urssaf, nonmarket, sirene, complete_fr, figaro$reports$figaro_main_aggregates)

  reports <- c(
    list(urssaf = urssaf, eurostat_nonmarket = nonmarket, sirene = sirene, urssaf_fr_complete = complete_fr),
    figaro$reports,
    list(synthesis = synthesis)
  )

  # --- Rapports et erreurs de chargement --------------------------------------

  print_accounts_source_checks(reports)
  reports$source_errors <- source_errors
  invisible(reports)
}
