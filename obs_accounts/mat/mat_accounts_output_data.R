# La Societe Nouvelle

# Controle des donnees partagees avec le producteur, avant imputation.
# Les caches sont consultes localement ; refresh_sources autorise leur acquisition.
check_mat_obs_accounts_output_data <- function(
  years = 2010:2025,
  use_temp_data = TRUE,
  verbose = FALSE,
  refresh_sources = FALSE
) {

  # --- Sources et perimetre --------------------------------------------------

  source("utils/utils_accounts_sources.R", encoding = "UTF-8-BOM")
  source("obs_accounts/mat/mat_accounts_sources.R", encoding = "UTF-8-BOM")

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

  unep_data <- load_source("unep", load_unep_mat_source)
  eurostat_data <- load_source("eurostat", load_eurostat_mat_source)
  if (nrow(unep_data) > 0L) unep_data <- unep_data %>% filter(!is.na(value))
  if (nrow(eurostat_data) > 0L) eurostat_data <- eurostat_data %>% filter(!is.na(value))

  unep <- coverage(unep_data, scope = "country")
  eurostat <- coverage(eurostat_data, scope = "country")

  # Meme regle que le builder : une source par serie (pays x categorie),
  # Eurostat si la serie y a au moins une valeur, sinon UNEP. Categories
  # affectees aux branches A01, A02, A03 et B.
  category_industries <- tribble(
    ~category,               ~industry,
    "Biomass A01",           "A01",
    "Biomass A02",           "A02",
    "Biomass A03",           "A03",
    "Fossil fuels",          "B",
    "Metal ores",            "B",
    "Non-metallic minerals", "B"
  )

  select_cells <- function(data) {
    if (nrow(data) == 0L) return(tibble(year = character(), country = character(), category = character()))
    data %>% transmute(year = as.character(year), country, category)
  }

  eurostat_cells <- select_cells(eurostat_data)
  selected_data <- bind_rows(
    eurostat_cells,
    select_cells(unep_data) %>%
      anti_join(distinct(eurostat_cells, country, category), by = c("country", "category"))
  ) %>%
    inner_join(category_industries, by = "category")

  selected <- coverage(selected_data, units = unique(category_industries$industry))

  # Agregats FIGARO : imputation par similarite.
  figaro <- check_figaro_accounts_sources(years, refresh_sources, verbose)
  source_errors <- c(source_errors, figaro$source_errors)
  synthesis <- require_accounts_sources(selected, figaro$reports$figaro_main_aggregates)

  reports <- c(
    list(eurostat = eurostat, unep = unep, selected_sources = selected),
    figaro$reports,
    list(synthesis = synthesis)
  )

  # --- Rapports et erreurs de chargement --------------------------------------

  print_accounts_source_checks(reports)
  reports$source_errors <- source_errors
  invisible(reports)
}
