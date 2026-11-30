# La Societe Nouvelle

# Sources partagees par le producteur et le controle.
# Les valeurs, filtres et annees de reference conservent la methode existante.

# =============================================================================
# 1. UNEP : extraction domestique de matieres
# =============================================================================
# Export detaille (13 categories) regroupe en categories MAT : biomasse par
# branche (A01 : cultures, residus de recolte, fourrages et biomasse paturee ;
# A02 : bois ; A03 : prelevements sauvages - peche, chasse et cueillette),
# combustibles fossiles, minerais metalliques, mineraux non metalliques.

load_unep_mat_source <- function(
  years,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  years <- tibble(year = as.character(years))

  # --- Lecture du cache ou acquisition explicite -----------------------------

  raw_data <- read_accounts_source_cache(
    file.path(download_dir, "mfa13.csv"),
    function() {
      read.csv("https://unep-irp-resourcepanel.resource-use.global/mfa13/export?flowTypes[0]=DE")
    },
    c("Country", "Flow.code", "Flow.unit", "Category"),
    use_temp_data,
    allow_download,
    read_cache = read.csv,
    numeric_columns = character()
  )

  # --- Filtres et preparation utilises par le producteur et le controle --------

  unep_data <- raw_data %>%
    pivot_longer(
      6:ncol(.),
      names_to = "year",
      values_to = "value"
    ) %>%
    mutate(
      category = case_when(
        Category %in% c("Crops", "Crop Residues", "Grazed biomass and fodder crops") ~ "Biomass A01",
        Category == "Wood" ~ "Biomass A02",
        Category == "Wild catch and harvest" ~ "Biomass A03",
        Category %in% c("Coal", "Natural Gas", "Petroleum", "Oil shale and tar sands") ~ "Fossil fuels",
        Category %in% c("Ferrous ores", "Non-ferrous ores") ~ "Metal ores",
        startsWith(Category, "Non-metallic minerals") ~ "Non-metallic minerals"
      )
    ) %>%
    filter(
      Flow.code == "DE",
      Flow.unit == "t",
      !is.na(category)
    ) %>%
    mutate(
      year = sub("^X", "", year),
      country = countrycode(Country, 'country.name', 'iso2c', nomatch = NULL),
      flow = Flow.code,
      unit = "T"
    ) %>%
    filter(year %in% years$year) %>%
    mutate(value = as.numeric(value)) %>%
    # Entites historiques ramenees au meme code (USSR/RU, Sudan (Former)/SD...) :
    # valeurs nulles ou absentes sur la periode, agregees par code pays.
    group_by(year, country, flow, category, unit) %>%
    summarise(
      value = if (all(is.na(value))) NA_real_ else sum(value, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    select(year, country, flow, category, value, unit)

  # --- Reste du monde FIGARO (FIGW1) : total mondial - pays FIGARO ------------
  # Calcule en residu plutot qu'impute par similarite : le total mondial UNEP
  # est ainsi respecte.

  figaro_countries <- read_delim(
    "metadata/metadata_figaro_countries.csv",
    delim = ";",
    show_col_types = FALSE
  )$code

  figaro_countries_data <- unep_data %>%
    filter(country %in% figaro_countries, country != "FIGW1") %>%
    group_by(year, flow, category, unit) %>%
    summarise(figaro_value = sum(value, na.rm = TRUE), .groups = "drop")

  rest_of_world_data <- unep_data %>%
    filter(country == "World") %>%
    left_join(figaro_countries_data, by = c("year", "flow", "category", "unit")) %>%
    mutate(
      country = "FIGW1",
      value = pmax(value - coalesce(figaro_value, 0), 0)
    ) %>%
    select(year, country, flow, category, value, unit)

  unep_data %>%
    filter(country != "FIGW1") %>%
    bind_rows(rest_of_world_data)
}

# =============================================================================
# 2. Eurostat : extraction domestique (env_ac_mfa), pays europeens
# =============================================================================
# Sortie : year, country, category (categories MAT, voir UNEP), value (tonnes).
# Biomasse : MF11, MF12 et MF143 (chasse et cueillette) -> A01 ; MF13 -> A02 ;
# MF141 et MF142 (peche, autres animaux et plantes aquatiques) -> A03.

load_eurostat_mat_source <- function(
  years,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  years <- as.character(years)

  # --- Lecture du cache ou acquisition explicite -----------------------------

  raw_data <- read_accounts_source_cache(
    file.path(download_dir, "env_ac_mfa_de.csv"),
    function() get_eurostat(
      "env_ac_mfa",
      filters = list(indic_env = "DE", unit = "THS_T"),
      cache = FALSE
    ),
    c("indic_env", "material", "unit", "geo", "TIME_PERIOD", "OBS_VALUE"),
    use_temp_data,
    allow_download,
    normalize_eurostat_accounts_source
  )

  geo <- read_delim(
    "obs_accounts/mat/eurostat_correspondence_table_geo.csv",
    delim = ";",
    show_col_types = FALSE
  ) %>%
    transmute(country = figaro_country, geo)

  # --- Sous-categories de biomasse et categories MF2 a MF4, en tonnes ----------

  raw_data %>%
    mutate(
      category = case_when(
        material %in% c("MF11", "MF12", "MF143") ~ "Biomass A01",
        material == "MF13" ~ "Biomass A02",
        material %in% c("MF141", "MF142") ~ "Biomass A03",
        material == "MF2" ~ "Metal ores",
        material == "MF3" ~ "Non-metallic minerals",
        material == "MF4" ~ "Fossil fuels"
      )
    ) %>%
    filter(
      indic_env == "DE",
      unit == "THS_T",
      !is.na(category),
      TIME_PERIOD %in% years,
      !is.na(OBS_VALUE)
    ) %>%
    inner_join(geo, by = "geo") %>%
    group_by(year = as.character(TIME_PERIOD), country, category) %>%
    summarise(value = sum(as.numeric(OBS_VALUE)) * 1e3, .groups = "drop")
}
