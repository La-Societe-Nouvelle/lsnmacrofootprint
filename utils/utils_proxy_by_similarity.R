# La Societe Nouvelle

# ----------------------------------------------------------------------------------------------------
# proxy_missing_value_by_similarity
#
# Estimates missing values in a raw vector using a similarity index approach.
#
# Methods:
#   - VAFC : Value-Added
#   - PROD : Production
#   - EMPE : Employees
#
# @param raw_vector A data frame containing country, industry, value, and flag columns.
# @param basis An integer defining the reference year (default: 2018).
# @param parallelize A logical value indicating whether to parallelize computation (default: TRUE).
# @param proxy A character string specifying the proxy key ('VAFC', 'PROD', 'EMPE').
# Return A modified version of `raw_vector` with missing values estimated.
# @param n_workers Nombre de processus en mode parallele (par defaut, option
#   similarity_proxy_workers, sinon nombre de coeurs - 1).
# @param default_value Valeur par defaut d'une cellule dont la base (production
#   ou NVA) est nulle, ou sans pays donneur (0 pour les intensites).
#   min_value et max_value restent des bornes.
# Used get_proxy_values_by_similarity

proxy_missing_value_by_similarity = function(
  raw_vector,
  indic_i,
  year_basis = 2018,
  parallelize = TRUE,
  proxy = "VAFC",
  min_value = -Inf,
  max_value = Inf,
  default_value = 0,
  verbose = TRUE,
  n_workers = getOption("similarity_proxy_workers", max(1, detectCores() - 1))
) {
  # --------------------------------------------------
  # Utils

  # ...

  # -------------------------
  # Similarity mode

  if(!proxy %in% c("VAFC", "PROD", "EMPE")) {
    stop("Please pick one of the following proxy key : VAFC (value-added), PROD (production), EMPE (Employees)")
  }

  # -------------------------
  # Data type (intensity / rate / index)

  type <- case_when(
    indic_i %in% c("GHG","HAZ","MAT","NRG","WAS","WAT") ~ "intensity",
    TRUE ~ "other"
  )

  # --------------------------------------------------
  # Missing data

  missing_values_indexes <- which(is.na(raw_vector$value))
  # missing_values_indexes <- c(1052) # debug

  if (length(missing_values_indexes) == 0) {
    if (verbose) print("No missing value")
    return(raw_vector)
  }

  if (verbose) cat(paste0("Missing value(s) : ", length(missing_values_indexes)),"\n")

  # --------------------------------------------------
  # Metadata

  years <- unique(raw_vector$year)

  figaro_countries <- read_delim(
      "metadata/metadata_figaro_countries.csv",
      delim = ";",
      show_col_types = FALSE
    ) %>%
    rename(
      country = code,
    ) %>%
    select(country)

  insee_nace_niv5 <- read_delim(
      "metadata/metadata_nace_niv5.csv",
      delim = ";",
      show_col_types = FALSE
    ) %>%
    rename(
      nace_niv5 = code,
      nace_niv4 = classe,
      nace_niv3 = groupe,
      nace_niv2 = division
    ) %>%
    mutate(across(everything(), ~ gsub("\\.", "", .x))) %>%
    select(nace_niv5,nace_niv4,nace_niv3,nace_niv2,industry)

  nace_lookup <- insee_nace_niv5 %>%
    pivot_longer(
      cols = c(nace_niv5, nace_niv4, nace_niv3, nace_niv2),
      names_to = "nace_level",
      values_to = "nace_code"
    ) %>%
    select(nace_code, nace_level, industry) %>%
    distinct()

  # --------------------------------------------------
  # OECD SBS Data

  # -------------------------
  # Fetching data (or using cache)

  file <- list.files(dirname(tempdir()), recursive = T, full.names = T) %>% subset(grepl(paste0("SBSDATA",proxy),.))

  if (length(file) == 1) {
    sbs_raw_data <- readRDS(file)
  } else {
    # URL SBS data (OECD)
    base_url_oecd_sbs_data <- paste0(
      "https://sdmx.oecd.org/public/rest/data/OECD.SDD.TPS,DSD_SdbSBSC_ISIC4@DF_SdbS_ISIC4,1.0/",
      "A..",proxy,".._T.","?",
      "startPeriod=","2010",
      "&dimensionAtObservation=AllDimensions",
      "&format=csvfilewithlabels"
    )
    # Fetching data
    sbs_raw_data <- read.csv(
      base_url_oecd_sbs_data,
      check.names = F
    )
    # Save RDS
    saveRDS(sbs_raw_data, tempfile(pattern = paste0("SBSDATA",proxy), fileext = ".rds"))
    if (verbose) print(paste0("SBS data cached for proxy : ",proxy))
  }

  # -------------------------
  # clean data

  sbs_data <- sbs_raw_data %>%
    mutate(
      year = TIME_PERIOD,
      country = countrycode(REF_AREA,"iso3c","iso2c",warn = F,nomatch = NULL),
      activity = ACTIVITY,
      nace_code = substring(ACTIVITY,2),
      value = OBS_VALUE
    ) %>%
    select(year, country, activity, nace_code, value)

  # -------------------------
  # build dataframe with activity share by industry

  base_grid <- crossing(
      year = year_basis,
      country = figaro_countries$country
    ) %>%
    merge(nace_lookup)

  oecd_sbs_data <- base_grid %>%
    left_join(sbs_data, by = c("year", "country", "nace_code")) %>%
    # remove division matching FIGARO industry (false similarity)
    filter(nace_code != substring(industry,2)) %>%
    # remove incomplete industry at each level
    group_by(year, country, industry, nace_level) %>%
    filter(!any(is.na(value))) %>%
    # compute activity distribution (by industry, at each level)
    group_by(year, country, industry, nace_level) %>%
    filter(sum(value) != 0) %>%
    mutate(
      share = value / sum(value)
    ) %>%
    ungroup() %>%
    select(year, country, industry, nace_level, nace_code, share) %>%
    arrange(country, industry, nace_level, nace_code)

  # --------------------------------------------------
  # FIGARO Main aggregates data

  main_aggregates_data_raw <- map_dfr(
    years,
    load_local_figaro_main_aggregates
  )

  figaro_main_aggregates_data <- main_aggregates_data_raw %>%
    filter(industry != "TOTAL") %>%
    pivot_wider(names_from = aggregate, values_from = value) %>%
    select(country, industry, year, NVA, PRD)

  # --------------------------------------------------
  # Development level (World Bank, GDP per capita PPP) for the fallback similarity

  gdp_per_capita_data <- load_worldbank_gdp_per_capita_ppp()

  # --------------------------------------------------
  # Economic structure distances for the fallback similarity
  # Distance entre deux pays = moitie de la somme des ecarts de parts de
  # production par branche (0 : structures identiques, 1 : disjointes),
  # moyenne sur les annees.

  production_shares <- figaro_main_aggregates_data %>%
    mutate(PRD = pmax(coalesce(PRD, 0), 0)) %>%
    group_by(year, country) %>%
    mutate(production_share = if (sum(PRD) > 0) PRD / sum(PRD) else 0) %>%
    ungroup() %>%
    select(year, country, industry, production_share)

  structure_distance_data <- production_shares %>%
    inner_join(
      production_shares %>%
        rename(country_candidate = country, production_share_candidate = production_share),
      by = c("year", "industry"),
      relationship = "many-to-many"
    ) %>%
    group_by(year, country, country_candidate) %>%
    summarise(
      structure_distance = sum(abs(production_share - production_share_candidate)) / 2,
      .groups = "drop"
    ) %>%
    group_by(country, country_candidate) %>%
    summarise(structure_distance = mean(structure_distance), .groups = "drop")

  # --------------------------------------------------
  # Computations

  if (verbose) cat("Building missing data...\n")

  # Cellules manquantes regroupees par serie (pays x branche) : le panel de pays
  # similaires est calcule une seule fois par serie.
  missing_keys <- split(
    missing_values_indexes,
    paste(raw_vector$country[missing_values_indexes], raw_vector$industry[missing_values_indexes])
  )

  compute_series <- function(key_indexes) {
    get_proxy_values_by_similarity(
      raw_vector = raw_vector,
      type = type,
      indexes = key_indexes,
      oecd_sbs_data = oecd_sbs_data,
      gdp_per_capita_data = gdp_per_capita_data,
      structure_distance_data = structure_distance_data,
      figaro_main_aggregates_data = figaro_main_aggregates_data,
      min_value = min_value,
      max_value = max_value,
      default_value = default_value
    )
  }

  old_progressr_enable <- getOption("progressr.enable")
  on.exit(options(progressr.enable = old_progressr_enable), add = TRUE)
  options(progressr.enable = TRUE)
  handlers("txtprogressbar")

  # -------------------------
  # Parallel mode

  if (parallelize)
  {
    old_plan <- plan()
    on.exit(plan(old_plan), add = TRUE)

    suppressPackageStartupMessages(
      suppressMessages(
        registerDoFuture()
      )
    )
    plan(multisession, workers = n_workers)

    results <- with_progress({
      # Progress bar
      p <- progressor(along = missing_keys)
      # Computations
      foreach(
        key_indexes = missing_keys,
        .combine = rbind,
        .options.future = list(
          packages = c("dplyr", "progressr"),
          conditions = structure("condition", exclude = "message")
        )
      ) %dofuture% {
        proxy_data <- compute_series(key_indexes)
        p(sprintf("%s %s", raw_vector$country[key_indexes[1]], raw_vector$industry[key_indexes[1]]))
        proxy_data
      }
    }, enable = TRUE)
  }

  # -------------------------
  # Sequential mode

  else
  {
    results <- with_progress({
      p <- progressor(along = missing_keys)

      foreach(
        key_indexes = missing_keys,
        .combine = rbind
      ) %do% {
        proxy_data <- compute_series(key_indexes)
        p(sprintf("%s %s", raw_vector$country[key_indexes[1]], raw_vector$industry[key_indexes[1]]))
        proxy_data
      }
    }, enable = TRUE)
  }

  # check if error
  failed <- results$index[is.na(results$value)]
  if (length(failed) > 0) {
    i <- failed[1]
    stop(paste0("ERROR PROXY ", i, " - ", raw_vector$country[i], " ", raw_vector$industry[i]))
  }

  # cells without donor: default value, reported
  no_donor <- results$index[results$no_donor]
  if (length(no_donor) > 0) {
    warning(
      indic_i, " - no donor country, default value (", default_value, ") for ",
      length(no_donor), " cell(s): ",
      paste(unique(paste(raw_vector$country[no_donor], raw_vector$industry[no_donor])), collapse = ", "),
      call. = FALSE
    )
  }

  # assign results to complete dataframe
  raw_vector$value[results$index] <- results$value
  raw_vector$flag[results$index]  <- "e"

  # --------------------------------------------------

  # format data
  vector <- raw_vector

  return(vector)
}


# get_proxy_values_by_similarity() --------------------------------------------
# Estime les cellules manquantes (indexes) d'une serie pays x branche.
#   - Panel de pays similaires calcule une fois pour la serie : similarite SBS,
#     sinon methode de repli FIGARO (trois criteres).
#   - Pays donneurs : series completes sur la periode (complete_series() est
#     appele avant, toute serie avec au moins une valeur est donc complete).
#   - Valeur de chaque annee : moyenne ponderee des valeurs (ou intensites) des
#     pays du panel la meme annee.
#   - Intensites rapportees a la production (PRD), taux et indices tels quels.
#   - Base nulle : default_value. Sans donneur : default_value, signale (no_donor).
# Retourne un data.frame index, value, no_donor.

get_proxy_values_by_similarity = function(
  raw_vector,
  type, # extension type (intensity/index/rate)
  indexes,
  oecd_sbs_data,
  figaro_main_aggregates_data,
  gdp_per_capita_data = NULL,
  structure_distance_data = NULL,
  num_proxy = 5,
  min_value = -Inf,
  max_value = Inf,
  default_value = 0
) {
  # --------------------------------------------------

  country_i <- raw_vector$country[indexes[1]]
  industry_i <- raw_vector$industry[indexes[1]]

  # Denominateur : production pour les intensites (plus stable que la VA, jamais
  # negative, plus proche des volumes physiques), VA pour les taux et indices.
  base_aggregate <- if (type == "intensity") "PRD" else "NVA"

  # --------------------------------------------------
  # Impacts data for industry (other countries)

  # Donneurs : pays dont la serie de la branche est complete sur la periode
  period_sectoral_vector <- raw_vector %>%
    filter(
      industry == industry_i,
      country != country_i
    ) %>%
    group_by(country) %>%
    filter(all(!is.na(value))) %>%
    ungroup() %>%
    select(year,country,industry,value)

  countries_with_data_over_period <- unique(period_sectoral_vector$country)

  # Valeurs des donneurs (intensites par unite de production si type intensity)
  donor_values <- period_sectoral_vector
  if (type == "intensity") {
    donor_values <- donor_values %>%
      merge(figaro_main_aggregates_data) %>% # by year, country, industry
      mutate(value = value / PRD) # intensite par unite de production
  }
  donor_values <- donor_values %>%
    filter(is.finite(value)) %>%
    select(year, country, value)

  # Base of the series, by year
  series_base <- figaro_main_aggregates_data %>%
    filter(country == country_i, industry == industry_i)
  series_base <- setNames(series_base[[base_aggregate]], series_base$year)

  # --------------------------------------------------
  # Weighted mean of donors' values

  weighted_mean <- function(values, similar_countries) {
    proxy_value <- values %>%
      merge(similar_countries) %>%
      filter(is.finite(similarity_score)) %>%
      summarise(
        value = sum(value * similarity_score) / sum(similarity_score),
        .groups = "drop"
      ) %>%
      pull(value)

    if (length(proxy_value) == 0 || !is.finite(proxy_value)) NA_real_ else proxy_value
  }

  # --------------------------------------------------
  # Panel of similar countries (once for the series)

  get_panel <- function() {
    sbs_subset <- oecd_sbs_data %>%
      filter(industry == industry_i, country == country_i)

    sbs_subset_candidates <- oecd_sbs_data %>%
      filter(industry == industry_i, country %in% countries_with_data_over_period)

    use_sbs_data <-
      nrow(sbs_subset) > 0 &&
      !all(is.na(sbs_subset$share)) &&
      nrow(sbs_subset_candidates) > 0 &&
      !all(is.na(sbs_subset_candidates$share))

    get_figaro_panel <- function() {
      get_similar_countries_figaro(
        country_i = country_i,
        industry_i = industry_i,
        candidate_countries = countries_with_data_over_period,
        figaro_main_aggregates_data = figaro_main_aggregates_data,
        gdp_per_capita_data = gdp_per_capita_data,
        structure_distance_data = structure_distance_data
      ) %>%
        filter(country %in% countries_with_data_over_period) %>%
        head(num_proxy)
    }

    # SBS similarity, else FIGARO fallback (three criteria)
    panel <- if (use_sbs_data) {
      get_similar_countries_sbs(
        country_i = country_i,
        industry_i = industry_i,
        candidate_countries = countries_with_data_over_period,
        oecd_sbs_data = oecd_sbs_data
      ) %>%
        filter(country %in% countries_with_data_over_period) %>%
        head(num_proxy)
    } else {
      get_figaro_panel()
    }

    if (nrow(panel) == 0 && use_sbs_data) panel <- get_figaro_panel()

    panel
  }

  similar_countries <- NULL
  no_donor <- rep(FALSE, length(indexes))

  # --------------------------------------------------
  # Values by missing cell (year)

  values <- vapply(seq_along(indexes), function(k) {
    index <- indexes[k]
    year_i <- raw_vector$year[index]
    base_value <- unname(series_base[as.character(year_i)])

    if (length(base_value) != 1 || is.na(base_value)) return(NA_real_)

    # No production (intensities) or no value added (rates, indexes)
    if (base_value == 0) return(default_value)

    if (is.null(similar_countries)) similar_countries <<- get_panel()

    # Sans panel de similarite : tous les donneurs, a poids egaux
    panel <- if (nrow(similar_countries) > 0) {
      similar_countries
    } else {
      data.frame(country = countries_with_data_over_period, similarity_score = rep(1, length(countries_with_data_over_period)))
    }

    proxy_value <- weighted_mean(donor_values %>% filter(year == year_i), panel)

    # Intensites : un donneur sans production une annee n'a pas d'intensite
    # cette annee-la. Si aucun donneur n'en a, moyenne sur la periode.
    if (is.na(proxy_value)) proxy_value <- weighted_mean(donor_values, panel)

    if (is.na(proxy_value)) {
      no_donor[k] <<- TRUE
      proxy_value <- default_value
    }

    value <- if (type == "intensity") proxy_value * base_value else proxy_value
    pmin(pmax(value, min_value), max_value)
  }, numeric(1))

  data.frame(
    index = indexes,
    value = values,
    no_donor = no_donor
  )
}

get_similar_countries_sbs <- function(
  country_i,
  industry_i,
  candidate_countries,
  oecd_sbs_data
) {
  ref_sbs_shares <- oecd_sbs_data %>%
    filter(
      industry == industry_i,
      country == country_i
    ) %>%
    transmute(nace_level, nace_code, target_share = share)

  oecd_sbs_data %>%
    filter(
      industry == industry_i,
      country %in% candidate_countries
    ) %>%
    select(country, nace_level, nace_code, share) %>%
    merge(ref_sbs_shares) %>%
    mutate(
      distance = abs(coalesce(share, 0) - coalesce(target_share, 0))
    ) %>%
    group_by(country, nace_level) %>%
    summarise(
      distance = sum(distance),
      .groups = "drop"
    ) %>%
    group_by(country) %>%
    summarise(
      level_rank = case_when(
        any(nace_level == "nace_niv5") ~ "nace_niv5",
        any(nace_level == "nace_niv4") ~ "nace_niv4",
        any(nace_level == "nace_niv3") ~ "nace_niv3",
        any(nace_level == "nace_niv2") ~ "nace_niv2"
      ),
      distance = distance[nace_level == level_rank][1],
      .groups = "drop"
    ) %>%
    # Score adouci : la mediane des 5 plus petites distances est ajoutee au
    # denominateur, pour ne pas donner presque tout le poids au pays le plus proche.
    mutate(
      softening = median(head(sort(distance), 5)),
      softening = if_else(is.finite(softening) & softening > 0, softening, 1e-6),
      similarity_score = 1 / (distance + softening)
    ) %>%
    arrange(desc(similarity_score)) %>%
    select(country, similarity_score)
}

# Methode de repli : pays donneurs les plus proches selon trois criteres
#   - share       : part de la branche dans le PIB (FIGARO) ;
#   - structure   : structure globale de l'economie, distance entre les parts de
#                   production de l'ensemble des branches (0 a 1) ;
#   - development : niveau de developpement (log du PIB par habitant en PPA,
#                   Banque mondiale).
# Chaque distance est rapportee a sa mediane parmi les pays candidats, puis les
# distances sont ponderees (weights). Un critere indisponible est ignore et les
# poids restants sont renormalises (ex. part dans le PIB non calculable lorsque
# la VA nette de la branche du pays est negative ou nulle sur toute la periode).
get_similar_countries_figaro <- function(
  country_i,
  industry_i,
  candidate_countries,
  figaro_main_aggregates_data,
  gdp_per_capita_data = NULL,
  structure_distance_data = NULL,
  weights = c(share = 1/3, structure = 1/3, development = 1/3)
) {
  figaro_gdp_shares <- figaro_main_aggregates_data %>%
    group_by(year, country) %>%
    mutate(
      gdp_total = sum(NVA, na.rm = TRUE),
      gdp_share = if_else(gdp_total != 0, NVA / gdp_total, NA_real_)
    ) %>%
    ungroup() %>%
    filter(
      industry == industry_i,
      country %in% c(country_i, candidate_countries)
    ) %>%
    # Part non positive : critere indisponible pour l'annee
    mutate(gdp_share = if_else(gdp_share > 0, gdp_share, NA_real_)) %>%
    select(year, country, gdp_share)

  # Niveau de developpement par pays et annee (derniere valeur connue reconduite)
  if (!is.null(gdp_per_capita_data)) {
    figaro_gdp_shares <- figaro_gdp_shares %>%
      left_join(gdp_per_capita_data, by = c("year", "country")) %>%
      group_by(country) %>%
      arrange(year, .by_group = TRUE) %>%
      fill(log_gdp_per_capita, .direction = "downup") %>%
      ungroup()
  } else {
    figaro_gdp_shares <- figaro_gdp_shares %>%
      mutate(log_gdp_per_capita = NA_real_)
  }

  ref_industry_gdp_share <- figaro_gdp_shares %>%
    filter(country == country_i) %>%
    select(year, target_gdp_share = gdp_share, target_log_gdp_per_capita = log_gdp_per_capita)

  distances <- figaro_gdp_shares %>%
    filter(country %in% candidate_countries) %>%
    merge(ref_industry_gdp_share, by = "year") %>%
    mutate(
      share_distance = abs(gdp_share - target_gdp_share),
      development_distance = abs(log_gdp_per_capita - target_log_gdp_per_capita)
    ) %>%
    group_by(country) %>%
    summarise(
      share_distance = mean(share_distance, na.rm = TRUE),
      development_distance = mean(development_distance, na.rm = TRUE),
      .groups = "drop"
    )

  # Structure globale de l'economie (distances precalculees entre pays)
  if (!is.null(structure_distance_data)) {
    distances <- distances %>%
      left_join(
        structure_distance_data %>%
          filter(country == country_i) %>%
          select(country = country_candidate, structure_distance),
        by = "country"
      )
  } else {
    distances <- distances %>% mutate(structure_distance = NA_real_)
  }

  # Normalisation par la mediane des candidats
  normalize <- function(x) {
    scale <- median(x, na.rm = TRUE)
    x / if (isTRUE(scale > 0)) scale else 1
  }

  distances %>%
    # Au moins un critere disponible
    filter(is.finite(share_distance) | is.finite(structure_distance) | is.finite(development_distance)) %>%
    mutate(
      share_distance = normalize(share_distance),
      structure_distance = normalize(structure_distance),
      development_distance = normalize(development_distance),
      # Moyenne ponderee des criteres disponibles
      weighted_sum = weights[["share"]] * coalesce(share_distance, 0) +
        weights[["structure"]] * coalesce(structure_distance, 0) +
        weights[["development"]] * coalesce(development_distance, 0),
      weight_total = weights[["share"]] * is.finite(share_distance) +
        weights[["structure"]] * is.finite(structure_distance) +
        weights[["development"]] * is.finite(development_distance),
      distance = weighted_sum / weight_total,
      # Score adouci (voir get_similar_countries_sbs)
      softening = median(head(sort(distance), 5)),
      softening = if_else(is.finite(softening) & softening > 0, softening, 1e-6),
      similarity_score = 1 / (distance + softening)
    ) %>%
    arrange(desc(similarity_score)) %>%
    select(country, similarity_score)
}

# PIB par habitant en PPA (dollars internationaux constants), Banque mondiale,
# indicateur NY.GDP.PCAP.PP.KD. Le reste du monde FIGARO (FIGW1) prend la valeur
# de l'agregat "pays a revenu faible et intermediaire" (LMY).
# Retourne year, country (ISO2 FIGARO), log_gdp_per_capita.
load_worldbank_gdp_per_capita_ppp <- function(
  use_temp_data = TRUE,
  allow_download = TRUE
) {
  raw_dir <- if (exists("download_dir", inherits = TRUE)) download_dir else "data_raw"

  raw_data <- read_accounts_source_cache(
    file.path(raw_dir, "WB_NY.GDP.PCAP.PP.KD.csv"),
    function() {
      json <- jsonlite::fromJSON(paste0(
        "https://api.worldbank.org/v2/country/all/indicator/NY.GDP.PCAP.PP.KD",
        "?format=json&per_page=20000&date=2000:2030"
      ))
      data <- json[[2]]
      data.frame(
        country = data$country$id,
        iso3 = data$countryiso3code,
        year = data$date,
        value = data$value
      )
    },
    c("country", "iso3", "year", "value"),
    use_temp_data,
    allow_download
  )

  raw_data %>%
    filter(!is.na(value), value > 0) %>%
    mutate(
      country = if_else(iso3 == "LMY", "FIGW1", country),
      year = as.character(year),
      log_gdp_per_capita = log(value)
    ) %>%
    select(year, country, log_gdp_per_capita)
}
