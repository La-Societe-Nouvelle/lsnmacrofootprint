# La Societe Nouvelle

# Source partagee par le producteur et le controle NRG.
# Sortie : year, country, industry, nrg_use, unit (GJ).
# use_temp_data reutilise le cache ; allow_download autorise un telechargement.

# =============================================================================
# 0. Series Eurostat ecartees (pays x branche), partagees builder / controle
# =============================================================================

# Donnees Eurostat ecartees, valeurs estimees par similarite.
# - MK H51 : aberrant (R30 x120 entre 2018 et 2022, ~500 000 GJ/MEUR en 2022
#   contre 10 000 a 15 000 ailleurs) ; en tant que donneur, MK gonflait les
#   estimations de H51 hors Europe (CN, ID, IN, MX, BR...).
nrg_excluded_eurostat_series <- function() {
  tribble(
    ~country, ~industry,
    "MK",     "H51"
  )
}

# =============================================================================
# 1. Eurostat : comptes physiques de flux d'energie (env_ac_pefasu)
# =============================================================================

load_eurostat_nrg_source <- function(
  years,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  # --- Requete : flux annuels de fourniture, exprimes en terajoules ------------

  years <- as.character(years)

  url <- paste0(
    "https://ec.europa.eu/eurostat/api/dissemination/sdmx/3.0/data/dataflow/ESTAT/env_ac_pefasu/1.0/*.*.*.*.*.*?",
    "c[freq]=A&c[stk_flow]=SUP&c[unit]=TJ&c[TIME_PERIOD]=",
    paste(years, collapse = ","),
    "&compress=false&format=csvdata"
  )

  # --- Lecture du cache ou telechargement autorise ----------------------------
  # Le helper harmonise les anciens noms time/values et verifie les colonnes.

  data <- read_accounts_source_cache(
    file.path(download_dir, "env_ac_pefasu.csv"),
    function() read.csv(
      url,
      colClasses = "character"
    ),
    c(
      "freq", "stk_flow", "prod_nrg", "unit",
      "geo", "nace_r2", "TIME_PERIOD", "OBS_VALUE"
    ),
    use_temp_data,
    allow_download,
    normalize_eurostat_accounts_source
  )

  # --- Correspondances entre les codes Eurostat et FIGARO ---------------------

  geo <- read_delim(
    "obs_accounts/nrg/eurostat_correspondence_table_geo.csv",
    delim = ";",
    show_col_types = FALSE
  ) %>%
    transmute(country = figaro_country, geo)

  nace <- read_delim(
    "obs_accounts/nrg/eurostat_correspondence_table_nace_r2.csv",
    delim = ";",
    show_col_types = FALSE
  ) %>%
    transmute(industry = figaro_industry, nace_r2)

  # --- Selection des donnees et conversion TJ -> GJ ---------------------------
  # Retenir le produit R30 et les valeurs disponibles, positives ou nulles.

  data %>%
    filter(
      freq == "A",
      stk_flow == "SUP",
      prod_nrg == "R30",
      unit == "TJ",
      TIME_PERIOD %in% years
    ) %>%
    inner_join(geo, by = "geo") %>%
    inner_join(nace, by = "nace_r2") %>%
    transmute(
      year = as.character(TIME_PERIOD),
      country,
      industry,
      nrg_use = round(as.numeric(OBS_VALUE) * 1e3),
      unit = "GJ"
    ) %>%
    filter(!is.na(nrg_use), nrg_use >= 0)
}

# =============================================================================
# 2. JRC : energie nette de reference (2015)
# =============================================================================

# Niveau 2015 des pays sans compte officiel. L'energie utilisee comme matiere
# premiere (NENE) est retiree de l'energie nette (NEU), car R30 l'exclut. D35 fait
# exception : NENE y contient la chaleur nucleaire, comprise dans R30.
load_jrc_nrg_source <- function(
  years,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  jrc_correspondence_table_industry <- read_delim(
      "obs_accounts/nrg/jrc_correspondence_table_industry.csv",
      delim = ";",
      show_col_types = FALSE
    ) %>%
    rename(industry = figaro_industry) %>%
    select(industry, jrc_industry)

  raw_data <- read_accounts_source_cache(
    file.path(download_dir, "FIGARO-e_ENE_TJ_2015.csv"),
    function() read.csv("https://jeodpp.jrc.ec.europa.eu/ftp/jrc-opendata/FIGARO-E3/Energy%20and%20emissions/flatfile_FIGARO-e_ENE_TJ_2015.csv"),
    c(
      "category",
      "codeIndicator",
      "codeEproduct",
      "timePeriod",
      "unit",
      "refArea",
      "colPi",
      "obsValue"
    ),
    use_temp_data,
    allow_download,
    read_cache = read.csv,
    numeric_columns = character()
  )

  jrc_data <- raw_data %>%
    filter(
      category == "Energy",
      codeIndicator %in% c("NEU", "NENE"), # Net energy use, non-energy use
      codeEproduct == "Total",
      timePeriod == "2015",
      unit == "TJ"
    ) %>%
    mutate(
      year = as.character(timePeriod),
      country = refArea,
      jrc_industry = colPi,
      value = round(obsValue * 1e3, digits = 0),
      unit = "GJ"
    ) %>%
    merge(jrc_correspondence_table_industry) %>%
    group_by(year, country, industry, unit) %>%
    summarise(
      neu = sum(value[codeIndicator == "NEU"], na.rm = TRUE),
      nene = sum(value[codeIndicator == "NENE"], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(value = if_else(industry == "D35", neu, pmax(neu - nene, 0))) %>%
    select(year, country, industry, value, unit)

  jrc_data
}

# =============================================================================
# 3. ONS : comptes physiques de flux d'energie du Royaume-Uni (PEFA)
# =============================================================================

# Meme cadre, meme nomenclature et meme indicateur (R30) qu'Eurostat. Un classeur
# par annee depuis 2018 ; leurs adresses changent a chaque edition et sont donc
# lues sur la page du jeu de donnees. Le cache garde toutes les annees publiees.
load_ons_nrg_source <- function(
  years,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  base_url <- "https://www.ons.gov.uk"
  dataset <- "/economy/environmentalaccounts/datasets/physicalenergyflowaccountspefa"

  read_workbook <- function(
    url
  ) {
    path <- tempfile(fileext = ".xlsx")
    on.exit(unlink(path), add = TRUE)
    # L'ONS refuse les telechargements rapproches (erreur 429).
    Sys.sleep(15)
    utils::download.file(url, path, mode = "wb", quiet = !verbose)
    sheet <- suppressMessages(as.data.frame(
      readxl::read_excel(path, sheet = "Table A", col_names = FALSE, col_types = "text", .name_repair = "minimal")
    ))
    cells <- unname(as.matrix(sheet))

    header_row <- which(apply(cells == "A_U", 1, any, na.rm = TRUE))[1]
    value_row <- which(apply(cells == "R30", 1, any, na.rm = TRUE))[1]
    year_i <- regmatches(cells[1:5, ], regexpr("20[0-9]{2}", cells[1:5, ]))
    if (is.na(header_row) || is.na(value_row) || length(unique(year_i)) != 1L) {
      stop("Unexpected ONS PEFA workbook: ", url)
    }

    tibble(
      year = unique(year_i),
      ons_industry = cells[header_row, ],
      value = suppressWarnings(as.numeric(cells[value_row, ]))
    ) %>%
      filter(!is.na(ons_industry), !is.na(value))
  }

  data <- read_accounts_source_cache(
    file.path(download_dir, "ons_pefa_r30.csv"),
    function() {
      page <- paste(readLines(paste0(base_url, dataset), warn = FALSE), collapse = "\n")
      links <- unique(regmatches(page, gregexpr(paste0("/file\\?uri=", dataset, "/[^\"]+\\.xlsx"), page))[[1]])
      # "current" duplique la derniere annee.
      links <- links[!grepl("/current/", links) | !any(grepl("revised/", links))]
      if (length(links) == 0L) stop("No ONS PEFA workbook found on: ", base_url, dataset)
      map_dfr(paste0(base_url, links), read_workbook) %>% distinct(year, ons_industry, .keep_all = TRUE)
    },
    c("year", "ons_industry", "value"),
    use_temp_data,
    allow_download
  )

  industries <- read_delim(
    "obs_accounts/nrg/ons_correspondence_table_nace_r2.csv",
    delim = ";",
    show_col_types = FALSE
  ) %>%
    transmute(industry = figaro_industry, ons_industry)

  data %>%
    filter(year %in% as.character(years)) %>%
    inner_join(industries, by = "ons_industry") %>%
    transmute(year = as.character(year), country = "GB", industry, nrg_use = round(value * 1e3), unit = "GJ") %>%
    filter(!is.na(nrg_use), nrg_use >= 0)
}

# =============================================================================
# 4. Statistique Canada : utilisation d'energie par secteur (38-10-0096)
# =============================================================================

# Sortie par secteur canadien ; un secteur peut couvrir plusieurs branches FIGARO
# (repartition dans allocate_statcan_nrg()).
# - Production d'electricite (BS22110) ecartee : la source compte les combustibles
#   brules en plus de l'electricite livree aux utilisateurs, alors que R30 ne
#   retient pour D35 que les pertes.
# - Chimie (BS32510, BS325C0) masquee pour confidentialite : retrouvee par
#   difference avec le total des industries, et affectee a C20.
load_statcan_nrg_source <- function(
  years,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  data <- read_accounts_source_cache(
    file.path(download_dir, "statcan_38100096.csv"),
    function() {
      path <- tempfile(fileext = ".zip")
      on.exit(unlink(path), add = TRUE)
      utils::download.file(
        "https://www150.statcan.gc.ca/n1/tbl/csv/38100096-eng.zip",
        path,
        mode = "wb",
        quiet = !verbose
      )
      data <- read.csv(unz(path, "38100096.csv"), colClasses = "character", check.names = FALSE, fileEncoding = "UTF-8-BOM")
      data[c("REF_DATE", "GEO", "Sector", "UOM", "VALUE", "STATUS")]
    },
    c("REF_DATE", "GEO", "Sector", "UOM", "VALUE", "STATUS"),
    use_temp_data,
    allow_download,
    numeric_columns = "VALUE"
  ) %>%
    filter(REF_DATE %in% as.character(years), UOM == "Terajoules", !is.na(VALUE)) %>%
    mutate(statcan_sector = if_else(grepl("\\[.*\\]$", Sector), sub(".*\\[(.*)\\]$", "\\1", Sector), ""))

  correspondence <- read_delim(
    "obs_accounts/nrg/statcan_correspondence_table_industry.csv",
    delim = ";",
    show_col_types = FALSE
  )
  sectors <- data %>% filter(statcan_sector != "")
  unknown <- setdiff(sectors$statcan_sector, correspondence$statcan_sector)
  if (length(unknown) > 0L) stop("Unmapped Statistics Canada sectors: ", paste(unknown, collapse = ", "))

  hidden <- data %>%
    filter(Sector == "Total, industries") %>%
    select(REF_DATE, total = VALUE) %>%
    inner_join(sectors %>% group_by(REF_DATE) %>% summarise(known = sum(VALUE), .groups = "drop"), by = "REF_DATE") %>%
    transmute(REF_DATE, statcan_sector = "BS32510", VALUE = pmax(total - known, 0))

  bind_rows(sectors %>% filter(statcan_sector != "BS32510"), hidden) %>%
    filter(statcan_sector != "BS22110") %>%
    transmute(year = REF_DATE, country = "CA", statcan_sector, nrg_use = round(VALUE * 1e3), unit = "GJ")
}

# =============================================================================
# 5. Comptes GES : evolution annuelle des branches
# =============================================================================

# Comptes observes produits par build_ghg_obs_accounts(), a lancer avant NRG.
# Aucun telechargement : use_temp_data et allow_download sont sans effet.
load_ghg_nrg_source <- function(
  years,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  path <- file.path(output_dir, "accounts_obs_ghg.csv")
  if (!file.exists(path)) stop("Missing ", path, ": run build_ghg_obs_accounts() before NRG.")

  read.csv(path, colClasses = "character") %>%
    filter(year %in% as.character(years)) %>%
    transmute(year, country, industry, value = as.numeric(value))
}

# =============================================================================
# 6. Ember : pertes de production electrique, evolution annuelle de D35
# =============================================================================

# R30 retient pour D35 les pertes de transformation et de reseau. Elles suivent le
# mix electrique, pas les emissions : le nucleaire en produit sans emettre.
# Rendements types retenus (hypotheses ; 33 % pour le nucleaire est la convention
# des bilans energetiques) ; aucune perte de transformation pour l'hydraulique,
# l'eolien et le solaire. Seule l'evolution est utilisee, pas le niveau.
nrg_power_efficiency <- c(
  "Coal" = 0.38, "Other fossil" = 0.38, "Gas" = 0.50, "Nuclear" = 0.33, "Bioenergy" = 0.30,
  "Hydro" = 1, "Wind" = 1, "Solar" = 1, "Other renewables" = 1
)
# Pertes de reseau et usages propres, en part de la production.
nrg_grid_losses <- 0.07

# FIGW1 = monde - pays FIGARO.
load_ember_nrg_source <- function(
  years,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  figaro_countries <- read_delim(
    "metadata/metadata_figaro_countries.csv",
    delim = ";",
    show_col_types = FALSE
  )$code

  losses <- load_ember_generation_source(use_temp_data, allow_download) %>%
    mutate(year = as.character(year)) %>%
    filter(
      year %in% as.character(years),
      source %in% names(nrg_power_efficiency),
      area_type == "Country or economy" | area == "World"
    ) %>%
    mutate(
      country = if_else(
        area == "World",
        "World",
        countrycode(iso3, "iso3c", "iso2c", nomatch = NULL, warn = FALSE)
      ),
      losses_twh = generation_twh * (1 / nrg_power_efficiency[source] - 1 + nrg_grid_losses)
    ) %>%
    group_by(year, country) %>%
    summarise(value = sum(losses_twh, na.rm = TRUE), .groups = "drop")

  rest_of_world <- losses %>%
    group_by(year) %>%
    summarise(value = sum(value[country == "World"]) - sum(value[country %in% figaro_countries]), .groups = "drop") %>%
    mutate(country = "FIGW1")

  bind_rows(losses %>% filter(country %in% figaro_countries), rest_of_world) %>%
    transmute(year, country, industry = "D35", value)
}

# =============================================================================
# 7. Estimations hors Eurostat
# =============================================================================

# Annees de reference, chargees meme hors de la plage demandee : donnees JRC et
# premier compte ONS.
nrg_jrc_year <- "2015"
nrg_reference_years <- c(nrg_jrc_year, "2018")

# Transport maritime et aerien : le JRC attribue navires et avions autrement que les
# comptes de residence. Leur energie, presque entierement petroliere, est estimee a
# partir de nos comptes GES (meme principe de residence qu'Eurostat).
nrg_ghg_industries <- c("H50", "H51")

# Evolution GES d'une branche entre une annee de reference et chaque annee.
# Branche sans emission l'annee de reference : evolution du total du pays.
# Bornee entre 1/5 et 5 pour eviter les ruptures de petites series.
# D35 suit les pertes de production electrique (Ember) quand elles sont connues.
get_nrg_evolution <- function(
  ghg_data,
  ember_data,
  base_year
) {

  ember_evolution <- ember_data %>%
    group_by(country, industry) %>%
    mutate(base = value[year == base_year][1]) %>%
    ungroup() %>%
    filter(base > 0) %>%
    transmute(year, country, industry, ember_evolution = value / base)

  ghg_data %>%
    group_by(country, year) %>%
    mutate(total = sum(value)) %>%
    group_by(country, industry) %>%
    mutate(
      base = value[year == base_year][1],
      evolution = if_else(coalesce(base, 0) > 0, value / base, total / total[year == base_year][1]),
      evolution = pmin(pmax(evolution, 1 / 5), 5)
    ) %>%
    ungroup() %>%
    left_join(ember_evolution, by = c("year", "country", "industry")) %>%
    transmute(year, country, industry, evolution = coalesce(ember_evolution, evolution))
}

# Branches ou le JRC place, hors d'Europe, de l'energie industrielle sans branche
# connue (intensites 7 a 22 fois celles de l'Europe).
nrg_residual_industries <- c("C21", "C22", "C31_32", "C33")

# Estimer ces branches par leur intensite europeenne, ajustee du niveau general de
# l'industrie du pays, et repartir l'ecart entre les branches manufacturieres
# (hors raffinage C19) au prorata de leur energie. Total du pays inchange.
reallocate_nrg_residual_industries <- function(
  estimates, # country, industry, level (annee JRC)
  eurostat_data,
  production_data # country, industry, PRD (annee JRC)
) {

  intensities <- eurostat_data %>%
    filter(year == nrg_jrc_year) %>%
    inner_join(production_data, by = c("country", "industry")) %>%
    group_by(industry) %>%
    summarise(intensity = sum(nrg_use) / sum(PRD), .groups = "drop")

  estimates %>%
    left_join(production_data, by = c("country", "industry")) %>%
    left_join(intensities, by = "industry") %>%
    mutate(
      manufacturing = startsWith(industry, "C") & industry != "C19",
      residual = industry %in% nrg_residual_industries,
      expected = pmax(coalesce(PRD, 0), 0) * coalesce(intensity, 0)
    ) %>%
    group_by(country) %>%
    mutate(
      country_ratio = sum(level[manufacturing & !residual]) / sum(expected[manufacturing & !residual]),
      adjusted = if_else(residual & is.finite(country_ratio), expected * country_ratio, level),
      gap = sum(level - adjusted),
      base = if_else(manufacturing, adjusted, 0),
      level = if (sum(base) > 0) adjusted + gap * base / sum(base) else level
    ) %>%
    ungroup() %>%
    select(country, industry, level)
}

# Niveau 2015 x coefficient de la branche x evolution annuelle. Le niveau vient du
# JRC, ou des comptes GES pour nrg_ghg_industries.
# Coefficient : total Eurostat / total de cette source des pays presents dans les deux
# sources (1 si la branche y est nulle).
estimate_nrg_from_jrc <- function(
  jrc_data,
  eurostat_data,
  ghg_data,
  ember_data,
  production_data
) {

  reference <- jrc_data %>%
    select(country, industry, jrc = value) %>%
    left_join(
      ghg_data %>% filter(year == nrg_jrc_year) %>% select(country, industry, ghg = value),
      by = c("country", "industry")
    ) %>%
    transmute(country, industry, reference = if_else(industry %in% nrg_ghg_industries, coalesce(ghg, 0), jrc))

  coefficients <- reference %>%
    inner_join(eurostat_data %>% filter(year == nrg_jrc_year), by = c("country", "industry")) %>%
    group_by(industry) %>%
    summarise(coef = if (sum(reference) > 0 && sum(nrg_use) > 0) sum(nrg_use) / sum(reference) else 1, .groups = "drop")

  reference %>%
    left_join(coefficients, by = "industry") %>%
    transmute(country, industry, level = reference * coalesce(coef, 1)) %>%
    reallocate_nrg_residual_industries(eurostat_data, production_data) %>%
    inner_join(get_nrg_evolution(ghg_data, ember_data, nrg_jrc_year), by = c("country", "industry")) %>%
    transmute(year, country, industry, nrg_use = level * evolution)
}

# Annees non publiees d'un compte officiel : annee publiee la plus proche x
# evolution GES (Ember pour D35).
extend_nrg_accounts <- function(
  data,
  ghg_data,
  ember_data
) {

  published <- sort(unique(data$year))
  missing_years <- setdiff(unique(ghg_data$year), published)
  if (length(missing_years) == 0L) {
    return(tibble(year = character(), country = character(), industry = character(), nrg_use = double()))
  }

  map_dfr(missing_years, function(
    year_i
  ) {
    base_year <- published[which.min(abs(as.integer(published) - as.integer(year_i)))]
    data %>%
      filter(year == base_year) %>%
      select(country, industry, nrg_use) %>%
      inner_join(get_nrg_evolution(ghg_data, ember_data, base_year) %>% filter(year == year_i), by = c("country", "industry")) %>%
      transmute(year, country, industry, nrg_use = nrg_use * evolution)
  })
}

# Repartir un secteur canadien entre ses branches FIGARO au prorata de
# l'estimation JRC (parts egales si elle est nulle). shared = TRUE si une partie
# de la branche vient d'un secteur partage.
allocate_statcan_nrg <- function(
  statcan_data,
  jrc_estimates
) {

  correspondence <- read_delim(
    "obs_accounts/nrg/statcan_correspondence_table_industry.csv",
    delim = ";",
    show_col_types = FALSE
  ) %>%
    filter(!is.na(figaro_industry)) %>%
    rename(industry = figaro_industry)

  statcan_data %>%
    inner_join(correspondence, by = "statcan_sector", relationship = "many-to-many") %>%
    left_join(jrc_estimates %>% rename(key = nrg_use), by = c("year", "country", "industry")) %>%
    group_by(year, statcan_sector) %>%
    mutate(
      key = coalesce(key, 0),
      share = if (sum(key) > 0) key / sum(key) else 1 / n(),
      shared = n() > 1L
    ) %>%
    group_by(year, country, industry) %>%
    summarise(nrg_use = sum(nrg_use * share), shared = any(shared), .groups = "drop")
}
