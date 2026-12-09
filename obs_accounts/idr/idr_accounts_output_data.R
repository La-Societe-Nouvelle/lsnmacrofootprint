# La Societe Nouvelle

# Controle des donnees partagees avec le producteur, avant imputation.
# Les caches sont consultes localement ; refresh_sources autorise leur acquisition.
check_idr_obs_accounts_output_data <- function(
  years = 2010:2025,
  use_temp_data = TRUE,
  verbose = FALSE,
  refresh_sources = FALSE
) {

  # --- Sources et perimetre --------------------------------------------------

  source("utils/utils_accounts_sources.R", encoding = "UTF-8-BOM")
  source("obs_accounts/idr/idr_accounts_sources.R", encoding = "UTF-8-BOM")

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

  bts_data <- map_dfr(years, function(year_i) {
    load_source(paste0("bts_", year_i), load_bts_idr_source, year_i)
  })

  if (nrow(bts_data) > 0L) {
    # Meme filtre que le builder : un taux horaire infini (0 heure) est ecarte.
    bts_data <- bts_data %>%
      filter(!is.na(working_hours), !is.na(net_pay), is.finite(net_pay / working_hours)) %>%
      transmute(year, country, industry = branch)
  }

  bts <- coverage(bts_data, scope = "fr_industry", units = unique(industries$branch))
  ilostat_data <- load_source("ilostat", load_ilostat_idr_source)
  ilostat_years <- character()

  if (nrow(ilostat_data) > 0L) {
    ilostat_years <- unique(as.character(ilostat_data$year))

    # Indice du builder : (D9 + D10) / (D1 + D2), fini et strictement positif.
    ilostat_data <- ilostat_data %>%
      filter(!is.na(value)) %>%
      distinct(year, country, decile, .keep_all = TRUE) %>%
      select(year, country, decile, value) %>%
      pivot_wider(names_from = decile, values_from = value) %>%
      # Un decile absent de toute la source reste NA (indice invalide).
      bind_rows(tibble(
        DCL_DECILE_01 = double(), DCL_DECILE_02 = double(),
        DCL_DECILE_09 = double(), DCL_DECILE_10 = double()
      )) %>%
      mutate(
        pay_gap_index = (DCL_DECILE_09 + DCL_DECILE_10) / (DCL_DECILE_01 + DCL_DECILE_02)
      ) %>%
      filter(is.finite(pay_gap_index), pay_gap_index > 0) %>%
      select(year, country)
  }

  # Le builder normalise chaque pays par l'indice francais de l'annee :
  # sans indice FR valide, la source n'est pas exploitable.
  ilostat <- coverage(ilostat_data, scope = "country") %>%
    mutate(status = if_else(status == "OK" & available_data_fr == 100, "OK", "NOK"))

  # Une annee ILOSTAT publiee sans indice FR valide arrete le builder pour
  # toute la plage demandee, pas seulement pour cette annee.
  blocking_years <- intersect(ilostat_years, ilostat$year[ilostat$status != "OK"])

  synthesis <- bts %>%
    select(year, status_bts = status, available_data_fr) %>%
    left_join(select(ilostat, year, status_ilostat = status, available_data_row, available_data_countries), by = "year") %>%
    transmute(
      year,
      status = if_else(status_bts == "OK" & status_ilostat == "OK", "OK", "NOK"),
      available_data_fr, available_data_row, available_data_countries
    )

  # Agregats FIGARO : repartition par branche et imputation par similarite.
  figaro <- check_figaro_accounts_sources(years, refresh_sources, verbose)
  source_errors <- c(source_errors, figaro$source_errors)
  synthesis <- require_accounts_sources(synthesis, figaro$reports$figaro_main_aggregates)

  reports <- c(list(bts = bts, ilostat = ilostat), figaro$reports, list(synthesis = synthesis))

  if (length(blocking_years) > 0L) {
    reports$blocking <- paste0(
      "ILOSTAT publie sans indice FR valide pour : ",
      paste(sort(blocking_years), collapse = ", "),
      ". Le builder s'arrete si l'une de ces annees est demandee."
    )
  }

  # --- Rapports et erreurs de chargement --------------------------------------

  print_accounts_source_checks(reports)
  reports$source_errors <- source_errors
  invisible(reports)
}
