# La Societe Nouvelle

# Sources partagees : les conversions et repartitions finales restent au builder.

# =============================================================================
# 1. ILOSTAT : parts de remuneration par decile (repli hors OCDE)
# =============================================================================

load_ilostat_idr_source <- function(
  years,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  years <- tibble(year = as.character(years))

  # --- Lecture et validation du cache partage --------------------------------

  raw_data <- read_accounts_source_cache(
    file.path(download_dir, "LAP_2LID_QTL_RT_A.csv"),
    function() {
      get_ilostat("LAP_2LID_QTL_RT_A", quiet = TRUE)
    },
    c("classif1", "time", "ref_area", "obs_value"),
    use_temp_data,
    allow_download,
    read_cache = read.csv,
    numeric_columns = character()
  )

  # --- Preparation commune au producteur et au controle -----------------------

  ilostat_data <- raw_data %>%
    filter(
      classif1 %in% c("DCL_DECILE_01", "DCL_DECILE_02", "DCL_DECILE_09", "DCL_DECILE_10")
    ) %>%
    # Annees observees uniquement : les annees manquantes d'un pays sont
    # completees ensuite par complete_series() dans le builder.
    mutate(year = as.character(time)) %>%
    filter(year %in% years$year) %>%
    mutate(
      country = countrycode(ref_area, "iso3c", "iso2c", nomatch = NULL),
      decile = classif1,
      value = obs_value
    ) %>%
    select(year, country, decile, value)

  ilostat_data
}

# =============================================================================
# 2. Insee BTS : remunerations et heures salariees en France
# =============================================================================

load_bts_idr_source <- function(
  years,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  files <- read_delim(
    "obs_accounts/idr/bts_files_ids.csv",
    delim = ";",
    show_col_types = FALSE
  )

  metadata_trnneto <- read_delim(
    "obs_accounts/idr/metadata_trnneto.csv",
    delim = ";",
    show_col_types = FALSE
  )

  figaro_industries <- read_delim(
    "metadata/metadata_figaro_industries.csv",
    delim = ";",
    show_col_types = FALSE
  ) %>% filter(code != "TOTAL")

  # --- Charger chaque annee avec le meme lecteur et le meme schema ------------

  bts_raw_data <- map_dfr(as.character(years), function(
    year_i
  ) {
    reference <- files %>% filter(as.character(year) == year_i)
    if (nrow(reference) != 1L) stop("No unique BTS file reference for ", year_i)
    path <- file.path(download_dir, reference$file_name)

    data <- read_accounts_file_source(
      path,
      fetch = function(
        destination
      ) {
        archive <- tempfile(".bts-", tmpdir = dirname(path), fileext = ".zip")
        on.exit(unlink(archive), add = TRUE)
        curl_download(
          paste0("https://www.insee.fr/fr/statistiques/fichier/", reference$file_id, "/", reference$zip_name),
          archive,
          quiet = !verbose
        )
        members <- unzip(archive, list = TRUE)$Name
        member <- members[tolower(basename(members)) == tolower(reference$file_name)]
        if (length(member) != 1L) stop("Expected BTS file not found in archive")
        # Copier uniquement le fichier declare vers le cache temporaire.
        # La copie par blocs evite de charger tout le fichier BTS en memoire.
        connection <- unz(
          archive,
          member,
          open = "rb"
        )
        on.exit(close(connection), add = TRUE, after = FALSE)

        output <- file(destination, open = "wb")
        on.exit(close(output), add = TRUE, after = FALSE)

        repeat {
          buffer <- readBin(connection, what = "raw", n = 1024L * 1024L)
          if (length(buffer) == 0L) break
          writeBin(buffer, output)
        }
      },
      read_file = function(
        path
      ) read.csv(path, sep = ";"),
      columns = c("A38", "NBHEUR_TOT", "TRNNETO"),
      use_temp_data = use_temp_data,
      allow_download = allow_download
    )

    mutate(data, year = year_i)
  })

  # --- Preparation statistique conservee du producteur ------------------------

  # Tranche ouverte (50 000 EUR et plus) : moyenne d'une loi de Pareto ajustee
  # sur la queue de chaque branche A38 et annee, N(>= 40 000) / N(>= 50 000) :
  #   alpha = ln(N40 / N50) / ln(50 000 / 40 000) ; moyenne = 50 000 x alpha / (alpha - 1)
  # Coefficient national si la queue compte moins de 30 salaries ou si alpha <= 1,2.
  pareto_tail <- function(
    data
  ) {
    data %>%
      summarise(
        n_40k = sum(TRNNETO >= 22),
        n_50k = sum(TRNNETO == 23),
        .groups = "drop"
      ) %>%
      mutate(alpha = log(n_40k / n_50k) / log(50000 / 40000))
  }

  national_tail <- bts_raw_data %>%
    group_by(year) %>%
    pareto_tail() %>%
    select(year, alpha_national = alpha)

  open_bracket <- bts_raw_data %>%
    group_by(year, A38) %>%
    pareto_tail() %>%
    left_join(national_tail, by = "year") %>%
    mutate(
      alpha = if_else(is.finite(alpha) & alpha > 1.2 & n_50k >= 30, alpha, alpha_national),
      top_net_pay = 50000 * alpha / (alpha - 1)
    ) %>%
    select(year, A38, top_net_pay)

  bts_data <- bts_raw_data %>%
    merge(metadata_trnneto) %>%
    left_join(open_bracket, by = c("year", "A38")) %>%
    mutate(NETO = if_else(TRNNETO == 23, top_net_pay, NETO)) %>%
    # Format
    mutate(
      country = "FR",
      branch = A38,
      working_hours = NBHEUR_TOT,
      net_pay = NETO # Milieu de la tranche de rémunération nette (Pareto pour la tranche ouverte)
    ) %>%
    filter(
      branch %in% figaro_industries$branch
    ) %>%
    select(year, country, branch, working_hours, net_pay)

  bts_data
}

# =============================================================================
# 3. OCDE : rapport interdecile D9/D1 des salaires bruts (temps plein)
# =============================================================================
# Valeurs nationales observees, toutes annees (l'interpolation reste au builder).

load_oecd_idr_source <- function(
  years = NULL,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  raw_data <- read_accounts_source_cache(
    file.path(download_dir, "oecd_earnings_decile_ratios.csv"),
    function() read.csv(
      "https://sdmx.oecd.org/public/rest/data/OECD.ELS.SAE,DSD_EARNINGS@DEC_I,1.0/all?format=csvfile",
      colClasses = "character"
    ),
    c("REF_AREA", "AGGREGATION_OPERATION", "SEX", "TIME_PERIOD", "OBS_VALUE"),
    use_temp_data,
    allow_download
  )

  raw_data %>%
    filter(
      AGGREGATION_OPERATION == "D9_1",
      SEX == "_T",
      is.finite(OBS_VALUE),
      OBS_VALUE >= 1
    ) %>%
    mutate(
      year = substr(TIME_PERIOD, 1, 4),
      country = countrycode(REF_AREA, "iso3c", "iso2c", warn = FALSE)
    ) %>%
    filter(!is.na(country)) %>%
    group_by(year, country) %>%
    summarise(value = mean(OBS_VALUE), .groups = "drop") %>%
    select(year, country, value)
}
