# La Societe Nouvelle

# Controle des donnees partagees avec le producteur, avant imputation.
# Les caches sont consultes localement ; refresh_sources autorise leur acquisition.
check_knw_obs_accounts_output_data <- function(
  years = 2010:2025,
  use_temp_data = TRUE,
  verbose = FALSE,
  refresh_sources = FALSE
) {

  # --- Sources et perimetre --------------------------------------------------

  source("utils/utils_accounts_sources.R", encoding = "UTF-8-BOM")
  source("obs_accounts/knw/knw_accounts_sources.R", encoding = "UTF-8-BOM")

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

  anberd_data <- load_source("anberd", load_anberd_knw_source)
  training_data <- load_source("trng_cvt", load_training_knw_source)
  stan_data <- load_source("stan", load_stan_knw_source)

  # Zones monetaires ANBERD des pays FIGARO, avant correspondance des activites.
  anberd_areas <- if (nrow(anberd_data) > 0L) {
    sort(unique(anberd_data$REF_AREA[anberd_data$country %in% countries]))
  } else {
    character()
  }

  if (nrow(anberd_data) > 0L) {
    bridge <- read_delim(
      "obs_accounts/knw/anberd_correspondence_table_activity.csv",
      delim = ";", show_col_types = FALSE
    ) %>% transmute(industry = figaro_industry, anberd_activity)

    anberd_data <- anberd_data %>% filter(!is.na(value)) %>%
      inner_join(bridge, by = "anberd_activity", relationship = "many-to-many")
  }

  if (nrow(training_data) > 0L) {
    bridge <- read_delim(
      "obs_accounts/knw/eurostat_correspondence_table_nace_r2.csv",
      delim = ";", show_col_types = FALSE
    ) %>% transmute(industry = figaro_industry, nace_r2)

    training_data <- training_data %>% filter(!is.na(trng_cvt)) %>%
      inner_join(bridge, by = "nace_r2", relationship = "many-to-many")
  }

  if (nrow(stan_data) > 0L) {
    stan_data <- stan_data %>% filter(!is.na(value)) %>%
      distinct(year, country, industry, aggregate) %>%
      count(year, country, industry) %>% filter(n == 2)
  }

  anberd <- coverage(anberd_data)
  training <- coverage(training_data)
  stan <- coverage(stan_data)

  # --- Parts des frais de personnel dans la R&D (Eurostat BERD) ---------------
  # Le builder interpole entre les annees publiees et se replie sur la mediane
  # annuelle : la source doit etre lisible, sans couverture annuelle exigee.

  berd_data <- load_source("berd_labour_cost", load_berd_labour_cost_knw_source)
  if (nrow(berd_data) > 0L) {
    berd_data <- berd_data %>% filter(!is.na(labour_cost_share))
  }
  berd <- coverage(
    if (nrow(berd_data) > 0L) filter(berd_data, nace_r2 == "TOTAL") else berd_data,
    scope = "country"
  )

  # --- Taux de change ANBERD (monnaie nationale -> EUR) -----------------------
  # Le builder s'arrete si un taux manque pour une zone ANBERD et une annee.

  # Sans donnee ANBERD, aucun taux n'est requis (ANBERD est signale a part).
  exchange_rates <- tibble(year = years, status = "OK", missing_areas = "")
  if (length(anberd_areas) > 0L) {
    areas <- anberd_areas
    rates <- tryCatch(
      bind_rows(
        load_oecd_exchange_rates_source("OECD_ANBERD_CURRENCIES", areas, !refresh_sources, refresh_sources, verbose),
        load_oecd_exchange_rates_source("OECD_DOLLAR", "EU27_2020", !refresh_sources, refresh_sources, verbose)
      ),
      error = function(error) {
        source_errors[["exchange_rates"]] <<- conditionMessage(error)
        NULL
      }
    )
    if (!is.null(rates)) {
      exchange_rates <- map_dfr(years, function(year_i) {
        missing_areas <- areas[!vapply(areas, function(area_i) {
          tryCatch({
            oecd_rate_to_euro(rates, year_i, area_i, "OECD_ANBERD_CURRENCIES")
            TRUE
          }, error = function(error) FALSE)
        }, logical(1))]
        tibble(
          year = year_i,
          status = if (length(missing_areas) == 0L) "OK" else "NOK",
          missing_areas = paste(missing_areas, collapse = ", ")
        )
      })
    }
  }

  # --- Disponibilite conjointe, comme les jointures du builder ----------------
  # Recherche : ANBERD x parts BERD ; formation : CVT x STAN sur les memes cles.

  research <- coverage(if (nrow(berd_data) > 0L) anberd_data else anberd_data[0, ])
  training_stan <- coverage(
    if (nrow(training_data) > 0L && nrow(stan_data) > 0L) {
      inner_join(
        distinct(training_data, year = as.character(year), country, industry),
        distinct(stan_data, year = as.character(year), country, industry),
        by = c("year", "country", "industry")
      )
    } else {
      tibble(year = character(), country = character(), industry = character())
    }
  )

  synthesis <- map_dfr(years, function(year_i) {
    rows <- bind_rows(research, training_stan) %>% filter(year == year_i)
    tibble(
      year = year_i,
      status = if (all(rows$status == "OK")) "OK" else "NOK",
      available_data_fr = min(rows$available_data_fr),
      available_data_row = min(rows$available_data_row),
      available_data_countries = min(rows$available_data_countries)
    )
  })

  # Agregats FIGARO : repartition par branche et imputation par similarite.
  figaro <- check_figaro_accounts_sources(years, refresh_sources, verbose)
  source_errors <- c(source_errors, figaro$source_errors)
  synthesis <- synthesis %>%
    require_accounts_source_loaded(berd_data) %>%
    require_accounts_sources(exchange_rates, figaro$reports$figaro_main_aggregates)

  reports <- c(
    list(
      anberd = anberd, trng_cvt = training, stan = stan,
      berd_labour_cost = berd, exchange_rates = exchange_rates,
      research = research, training_stan = training_stan
    ),
    figaro$reports,
    list(synthesis = synthesis)
  )

  # --- Rapports et erreurs de chargement --------------------------------------

  print_accounts_source_checks(reports)
  reports$source_errors <- source_errors
  invisible(reports)
}
