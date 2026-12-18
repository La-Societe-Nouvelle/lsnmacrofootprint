# La Societe Nouvelle

# Sources partagees par le producteur et le controle.
#   1. URSSAF : part de l'ESS dans la masse salariale privee (regime general)
#   2. Eurostat : part de la production non marchande (administrations publiques
#      et ISBLSM) par branche
#   3. SIRENE : effectifs des unites legales de l'ESS absentes de la source URSSAF
#      (regime agricole, societes commerciales de l'ESS) et des societes a mission

# =============================================================================
# 1. URSSAF : masse salariale ESS par secteur NA88
# =============================================================================

load_urssaf_soc_source <- function(
  years,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  years <- tibble(year = as.character(years))

  # --- Lecture du cache ou acquisition explicite -----------------------------

  raw_data <- read_accounts_source_cache(
    file.path(download_dir, "nombre-etab-effectifs-salaries-et-masse-salariale-ess-france-x-na88.csv"),
    function() {
      read.csv(
        "https://open.urssaf.fr/api/explore/v2.1/catalog/datasets/nombre-etab-effectifs-salaries-et-masse-salariale-ess-france-x-na88/exports/csv?lang=fr&timezone=Europe%2FBerlin&use_labels=true&delimiter=%3B",
        sep = ";",
        check.names = TRUE
      )
    },
    c(
      "X.Champ.ESS..",
      "Famille.ESS",
      "Grand.secteur.d.activité",
      "Secteur.NA88",
      "Année",
      "Nombre.d.établissements",
      "Effectifs.salariés.moyens",
      "Masse.salariale..brute."
    ),
    use_temp_data,
    allow_download,
    read_cache = read.csv,
    numeric_columns = character()
  )

  # --- Filtres et preparation utilises par le producteur et le controle --------

  urssaf_raw_data <- raw_data %>%
    rename(
      champ_ess = X.Champ.ESS..,
      famille_ess = Famille.ESS,
      grand_secteur_activite = Grand.secteur.d.activité,
      secteur_na88 = Secteur.NA88,
      annee = Année,
      nombre_etablissements = Nombre.d.établissements,
      effectifs_salaries_moyens = Effectifs.salariés.moyens,
      masse_salariale_brute = Masse.salariale..brute.
    ) %>%
    mutate(
      secteur_na88 = sub(" .*", "", secteur_na88),
      champ_ess = champ_ess == "OUI"
    ) %>%
    select(annee, secteur_na88, champ_ess, masse_salariale_brute)

  urssaf_data <- urssaf_raw_data %>%
    filter(annee %in% years$year) %>%
    group_by(annee, secteur_na88) %>%
    summarise(
      masse_salariale = sum(masse_salariale_brute, na.rm = TRUE),
      masse_salariale_ess = sum(if_else(champ_ess, masse_salariale_brute, 0), na.rm = TRUE),
      .groups = "drop"
    )

  urssaf_data
}

# =============================================================================
# 2. Eurostat : part de la production non marchande par branche (France)
# =============================================================================
# Tableau des ressources naio_10_cp15 : production marchande (P11), pour emploi
# final propre (P12) et non marchande (P13). Les annees posterieures a la derniere
# publiee reprennent la derniere part connue (colonne estimated).

load_eurostat_soc_nonmarket_source <- function(
  years,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  years <- as.character(years)

  data <- read_accounts_source_cache(
    file.path(download_dir, "naio_10_cp15_fr_output.csv"),
    function() read.csv(
      "https://ec.europa.eu/eurostat/api/dissemination/sdmx/2.1/data/naio_10_cp15/A.MIO_EUR.TOTAL..P11+P12+P13.FR?format=SDMX-CSV&startPeriod=2010",
      colClasses = "character"
    ),
    c("ind_impv", "prd_amo", "geo", "TIME_PERIOD", "OBS_VALUE"),
    use_temp_data,
    allow_download,
    normalize_eurostat_accounts_source
  )

  correspondence <- read_delim(
    "obs_accounts/soc/eurostat_correspondence_table_ind_impv.csv",
    delim = ";",
    show_col_types = FALSE
  ) %>%
    transmute(industry = figaro_industry, ind_impv)

  # Part non marchande par branche FIGARO (L = L68A + L68B)
  shares <- data %>%
    filter(geo == "FR", !is.na(OBS_VALUE)) %>%
    inner_join(correspondence, by = "ind_impv") %>%
    group_by(year = TIME_PERIOD, industry) %>%
    summarise(
      output = sum(OBS_VALUE),
      nonmarket_output = sum(OBS_VALUE[prd_amo == "P13"]),
      .groups = "drop"
    ) %>%
    filter(output > 0) %>%
    mutate(nonmarket_rate = nonmarket_output / output)

  # Annees sans donnee : derniere part connue
  shares %>%
    select(year, industry, nonmarket_rate) %>%
    complete(industry, year = union(year, years)) %>%
    arrange(industry, year) %>%
    group_by(industry) %>%
    mutate(estimated = cumsum(!is.na(nonmarket_rate)) > 0 & is.na(nonmarket_rate)) %>%
    fill(nonmarket_rate, .direction = "down") %>%
    ungroup() %>%
    filter(year %in% years, !is.na(nonmarket_rate)) %>%
    mutate(country = "FR") %>%
    select(year, country, industry, nonmarket_rate, estimated)
}

# =============================================================================
# 3. SIRENE : effectifs des unites legales par famille et branche (France)
# =============================================================================
# Unites legales actives, a la date du stock. Effectif = centre de la tranche
# d'effectifs (10 000 pour la tranche "10 000 et plus", 0 si non renseignee).
# Familles, selon la categorie juridique Insee (niveau III) :
#   - ess_agricultural : ESS au regime agricole (cooperatives agricoles, CUMA,
#     Credit Agricole, assurance mutuelle agricole...), absente de l'URSSAF ;
#   - ess_traditional : autres associations, cooperatives, mutuelles, fondations ;
#   - ess_commercial : societes commerciales de l'ESS (hors familles ci-dessus) ;
#   - mission : societes a mission hors ESS ;
#   - other : autres unites legales.

load_sirene_soc_source <- function(
  years = NULL,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  # --- Categories juridiques Insee ---------------------------------------------

  legal_categories <- read_accounts_file_source(
    file.path(download_dir, "insee_categories_juridiques.xls"),
    fetch = function(
      destination
    ) {
      curl_download(
        "https://www.insee.fr/fr/statistiques/fichier/2028129/cj_septembre_2022.xls",
        destination,
        quiet = !verbose
      )
    },
    read_file = function(
      path
    ) {
      data <- readxl::read_excel(path, sheet = "Niveau III", skip = 3, col_names = c("code", "label"))
      data[!is.na(data$code) & grepl("^[0-9]{4}$", data$code), ]
    },
    columns = c("code", "label"),
    use_temp_data = use_temp_data,
    allow_download = allow_download
  )

  agricultural_codes <- as.integer(legal_categories$code[grepl("agricole", legal_categories$label, ignore.case = TRUE)])
  traditional_codes <- as.integer(legal_categories$code[
    grepl("coop|mutu|associat|fondation|syndicat|groupement d'employeurs", legal_categories$label, ignore.case = TRUE) |
      substr(legal_categories$code, 1, 1) %in% c("8", "9")
  ])

  # --- Stock des unites legales ------------------------------------------------

  stock_unites_legales <- read_accounts_file_source(
    file.path(download_dir, "StockUniteLegale.parquet"),
    fetch = function(
      destination
    ) {
      curl_download(
        "https://www.data.gouv.fr/api/1/datasets/r/350182c9-148a-46e0-8389-76c2ec1374a3",
        destination,
        quiet = !verbose
      )
    },
    read_file = function(
      path
    ) open_dataset(path, format = "parquet"),
    columns = c(
      "etatAdministratifUniteLegale",
      "nomenclatureActivitePrincipaleUniteLegale",
      "activitePrincipaleUniteLegale",
      "categorieJuridiqueUniteLegale",
      "trancheEffectifsUniteLegale",
      "economieSocialeSolidaireUniteLegale",
      "societeMissionUniteLegale"
    ),
    use_temp_data = use_temp_data,
    allow_download = allow_download
  )

  # --- Effectifs par code APE, tranche et famille -------------------------------

  counts <- stock_unites_legales %>%
    filter(
      etatAdministratifUniteLegale == "A",
      nomenclatureActivitePrincipaleUniteLegale == "NAFRev2"
    ) %>%
    mutate(
      ess = coalesce(economieSocialeSolidaireUniteLegale == "O", FALSE),
      mission = coalesce(societeMissionUniteLegale == "O", FALSE),
      family = case_when(
        ess & categorieJuridiqueUniteLegale %in% !!agricultural_codes ~ "ess_agricultural",
        ess & categorieJuridiqueUniteLegale %in% !!traditional_codes ~ "ess_traditional",
        ess ~ "ess_commercial",
        mission ~ "mission",
        TRUE ~ "other"
      )
    ) %>%
    count(activitePrincipaleUniteLegale, trancheEffectifsUniteLegale, family) %>%
    collect()

  headcount_midpoints <- c(
    "00" = 0, "01" = 1.5, "02" = 4, "03" = 7.5, "11" = 14.5, "12" = 34.5,
    "21" = 74.5, "22" = 149.5, "31" = 224.5, "32" = 374.5, "41" = 749.5,
    "42" = 1499.5, "51" = 3499.5, "52" = 7499.5, "53" = 10000
  )

  nace <- read_delim(
    "metadata/metadata_nace_niv5.csv",
    delim = ";",
    show_col_types = FALSE
  ) %>%
    filter(industry != "TOTAL") %>%
    select(activitePrincipaleUniteLegale = code, industry)

  counts %>%
    inner_join(nace, by = "activitePrincipaleUniteLegale") %>%
    mutate(headcount = n * coalesce(unname(headcount_midpoints[trancheEffectifsUniteLegale]), 0)) %>%
    group_by(industry, family) %>%
    summarise(headcount = sum(headcount), .groups = "drop") %>%
    complete(industry, family, fill = list(headcount = 0)) %>%
    mutate(country = "FR") %>%
    select(country, industry, family, headcount)
}
