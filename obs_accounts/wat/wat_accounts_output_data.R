# La Societe Nouvelle

# Controle des donnees partagees avec le producteur, avant imputation.
# Les caches sont consultes localement ; refresh_sources autorise leur acquisition.
check_wat_obs_accounts_output_data <- function(
  years = 2010:2025,
  use_temp_data = TRUE,
  verbose = FALSE,
  refresh_sources = FALSE
) {

  # --- Sources et perimetre --------------------------------------------------

  source("utils/utils_accounts_sources.R", encoding = "UTF-8-BOM")
  source("obs_accounts/wat/wat_accounts_sources.R", encoding = "UTF-8-BOM")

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

  bridge <- read_delim(
    "obs_accounts/wat/table_passage_ocde.csv",
    delim = ";",
    show_col_types = FALSE
  ) %>% transmute(industry = figaro_industry, oecd_industry)

  no_cells <- tibble(year = character(), country = character(), industry = character())

  # OCDE : prelevements propres par section, et section E (reseau).
  oecd_data <- load_source("oecd", load_oecd_wat_source)
  if (nrow(oecd_data) > 0L) {
    oecd_data <- oecd_data %>%
      filter(year %in% years, !is.na(water_withdrawal)) %>%
      mutate(year = as.character(year))
  }
  oecd_own <- if (nrow(oecd_data) > 0L) {
    oecd_data %>%
      filter(oecd_industry != "E") %>%
      inner_join(bridge, by = "oecd_industry", relationship = "many-to-many") %>%
      distinct(year, country, industry)
  } else no_cells
  oecd <- coverage(oecd_own)

  # AQUASTAT : pays absents de l'OCDE sur toute la periode controlee.
  aquastat_data <- load_source("aquastat", load_aquastat_wat_source)
  if (nrow(aquastat_data) > 0L) {
    aquastat_data <- aquastat_data %>%
      mutate(year = as.character(year)) %>%
      anti_join(distinct(oecd_data, country), by = "country")
  }
  aquastat <- coverage(aquastat_data, scope = "country")

  # Ember : production thermique, pour D35 des pays AQUASTAT.
  thermal_data <- load_source("ember", load_ember_thermal_wat_source)
  if (nrow(thermal_data) > 0L) {
    thermal_data <- thermal_data %>%
      filter(!is.na(thermal_twh)) %>%
      mutate(year = as.character(year))
  }
  ember <- coverage(thermal_data, scope = "country")

  # Prelevements propres AQUASTAT : agriculture -> A, industrie -> B, C, F,
  # D35 par la production thermique, services (GTU) a zero.
  aquastat_own <- if (nrow(aquastat_data) > 0L) {
    bind_rows(
      aquastat_data %>% filter(!is.na(agriculture)) %>% distinct(year, country) %>%
        crossing(bridge %>% filter(oecd_industry == "A") %>% select(industry)),
      aquastat_data %>% filter(!is.na(.data$industry)) %>% distinct(year, country) %>%
        crossing(bridge %>% filter(oecd_industry %in% c("B", "C", "F")) %>% select(industry)),
      aquastat_data %>% distinct(year, country) %>%
        inner_join(distinct(thermal_data, year, country), by = c("year", "country")) %>%
        mutate(industry = "D35"),
      aquastat_data %>% distinct(year, country) %>%
        crossing(bridge %>% filter(oecd_industry == "GTU") %>% select(industry))
    )
  } else no_cells

  # Reseau de distribution : section E OCDE ou usages municipaux AQUASTAT.
  # Sans reseau, le builder laisse toutes les branches du pays-annee a NA.
  network_data <- bind_rows(
    tibble(year = character(), country = character()),
    if (nrow(oecd_data) > 0L) oecd_data %>% filter(oecd_industry == "E") %>% distinct(year, country),
    if (nrow(aquastat_data) > 0L) aquastat_data %>% filter(!is.na(municipal)) %>% distinct(year, country)
  )
  network <- coverage(network_data, scope = "country")

  # Cellule exploitable : reseau present, et prelevements propres disponibles
  # ou nuls par construction (branche hors table ou rattachee a E).
  zero_own_industries <- industries %>%
    transmute(industry = code) %>%
    left_join(bridge, by = "industry") %>%
    filter(is.na(oecd_industry) | oecd_industry == "E") %>%
    select(industry)

  cells <- if (nrow(network_data) > 0L) {
    bind_rows(
      bind_rows(oecd_own, aquastat_own) %>% distinct(year, country, industry),
      distinct(network_data, year, country) %>% crossing(zero_own_industries)
    ) %>%
      semi_join(distinct(network_data, year, country), by = c("year", "country")) %>%
      distinct(year, country, industry)
  } else no_cells
  selected <- coverage(cells)

  # FIGARO : agregats (repartition, imputation) et consommations
  # intermediaires (achats de E36 pour le reseau).
  figaro <- check_figaro_accounts_sources(
    years, refresh_sources, verbose,
    tables = c("main_aggregates", "intermediate_inputs")
  )
  source_errors <- c(source_errors, figaro$source_errors)
  synthesis <- require_accounts_sources(
    selected,
    figaro$reports$figaro_main_aggregates,
    figaro$reports$figaro_intermediate_inputs
  )

  reports <- c(
    list(oecd = oecd, aquastat = aquastat, ember = ember, network = network, selected_sources = selected),
    figaro$reports,
    list(synthesis = synthesis)
  )

  # --- Rapports et erreurs de chargement --------------------------------------

  print_accounts_source_checks(reports)
  reports$source_errors <- source_errors
  invisible(reports)
}
