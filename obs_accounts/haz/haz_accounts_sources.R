# La Societe Nouvelle

# Sources partagees par le producteur et le controle.

# =============================================================================
# 1. Produits dangereux : classe de danger sante ou environnement non nulle
# =============================================================================
# Les codes de classe "0" (aucun danger retenu) sont exclus. Les groupes de
# produits determinent la variable d'estimation hors PRODCOM :
#   - ammonia    : ammoniac, exprime en azote ;
#   - nitrates   : acide nitrique, ammonitrates et autres produits en azote ;
#   - phosphates : produits exprimes en P2O5 ;
#   - other      : autres produits (tous en masse de substance).

load_haz_products <- function() {
  products <- read.csv(
    "obs_accounts/haz/reference-substances.txt",
    sep = "\t",
    check.names = FALSE,
    colClasses = "character"
  )

  products %>%
    transmute(
      product = trimws(`PRODCOM Code`),
      label = `PRODCOM Label`,
      class_env = trimws(`Class ENV`),
      class_hh = trimws(`Class HH`)
    ) %>%
    filter(class_env %in% LETTERS[1:5] | class_hh %in% LETTERS[1:5]) %>%
    distinct(product, .keep_all = TRUE)
}

haz_product_group <- function(
  label,
  unit
) {
  case_when(
    unit == "KG_N" & grepl("ammonia$|^Ammonia in aqueous", label) ~ "ammonia",
    unit == "KG_N" ~ "nitrates",
    unit == "KG_P2O5" ~ "phosphates",
    TRUE ~ "other"
  )
}

# =============================================================================
# 2. Eurostat PRODCOM : production totale et production vendue
# =============================================================================
# ds-059359 : production totale (y compris usage captif), base de l'indicateur
#             officiel env_chmhaz. Seuls les produits chimiques (code 20) sont
#             conserves dans le cache.
# ds-059358 : production vendue, pour separer usage captif et ventes.
# Les quantites restent dans l'unite PRODCOM (KG, KG_N, KG_P2O5...), sans
# conversion en masse de produit, comme dans l'indicateur officiel.
# total est NA quand la valeur est confidentielle ou non disponible ; aucun
# zero n'est substitue.

load_prodcom_haz_source <- function(
  years,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  years <- as.character(years)
  products <- load_haz_products()

  # Fichiers volumineux : le delai R par defaut (60 s) est trop court.
  previous_options <- options(timeout = max(1800, getOption("timeout")))
  on.exit(options(previous_options), add = TRUE)

  # --- Lecture d'un cache ou acquisition explicite ----------------------------

  load_dataset <- function(
    dataset,
    indicators,
    product_prefix = ""
  ) {
    read_accounts_source_cache(
      file.path(download_dir, paste0(dataset, ".csv")),
      function() {
        map_dfr(years, function(
          year_i
        ) {
          url <- paste0(
            "https://ec.europa.eu/eurostat/api/comext/dissemination/sdmx/3.0/data/dataflow/ESTAT/", dataset, "/1.0?",
            "format=csvdata&c[freq]=A&c[TIME_PERIOD]=", year_i,
            "&c[indicators]=", indicators, "&compressed=true"
          )
          data <- as.data.frame(fread(url, colClasses = "character", sep = ",", showProgress = verbose))
          data[startsWith(data$product, product_prefix), ]
        })
      },
      c("indicators", "OBS_VALUE", "TIME_PERIOD", "freq", "reporter", "product"),
      use_temp_data,
      allow_download,
      read_cache = function(
        path
      ) as.data.frame(fread(path, colClasses = "character", showProgress = FALSE)),
      numeric_columns = character()
    ) %>%
      filter(
        TIME_PERIOD %in% years,
        freq == "A",
        product %in% products$product
      ) %>%
      select(year = TIME_PERIOD, country = reporter, product, indicators, OBS_VALUE) %>%
      pivot_wider(names_from = indicators, values_from = OBS_VALUE)
  }

  total <- load_dataset("ds-059359", "APRODQNT,QNTUNIT,APQNTFLAG", product_prefix = "20") %>%
    transmute(
      year, country, product,
      unit = QNTUNIT,
      total = suppressWarnings(as.numeric(APRODQNT)) / 1e3
    )

  sold <- load_dataset("ds-059358", "PRODQNT,QNTUNIT") %>%
    transmute(
      year, country, product,
      sold = suppressWarnings(as.numeric(PRODQNT)) / 1e3
    )

  # L'unite est celle du produit, parfois absente d'une ligne confidentielle.
  units <- total %>%
    filter(startsWith(coalesce(unit, ""), "KG")) %>%
    count(product, unit) %>%
    group_by(product) %>%
    slice_max(n, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(product, unit)

  total %>%
    select(-unit) %>%
    left_join(sold, by = c("year", "country", "product")) %>%
    inner_join(units, by = "product") %>%
    left_join(products %>% select(product, label), by = "product") %>%
    mutate(
      group = haz_product_group(label, unit),
      country = if_else(country == "XS", "RS", country)
    ) %>%
    select(year, country, product, group, total, sold)
}

# =============================================================================
# 3. Eurostat env_chmhaz : production officielle de l'UE27
# =============================================================================
# Indicateur "Production of chemicals by hazard class", total des substances
# dangereuses pour la sante ou l'environnement (tonnes).

load_chmhaz_source <- function(
  years,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  read_accounts_source_cache(
    file.path(download_dir, "env_chmhaz.csv"),
    function() {
      as.data.frame(fread(
        "https://ec.europa.eu/eurostat/api/dissemination/sdmx/2.1/data/env_chmhaz?format=SDMX-CSV",
        colClasses = "character", sep = ",", showProgress = verbose
      ))
    },
    c("indic_env", "hazard", "unit", "geo", "TIME_PERIOD", "OBS_VALUE"),
    use_temp_data,
    allow_download
  ) %>%
    filter(
      indic_env == "PRD",
      hazard == "HAZ",
      unit == "MIO_T",
      geo == "EU27_2020",
      TIME_PERIOD %in% as.character(years),
      !is.na(OBS_VALUE)
    ) %>%
    transmute(year = TIME_PERIOD, country = geo, value = OBS_VALUE * 1e6)
}

# =============================================================================
# 4. FAOSTAT : production d'engrais par pays
# =============================================================================
# Azote (N) et phosphate (P2O5) totaux, et uree : variables d'estimation des
# produits azotes et phosphates hors PRODCOM. Tonnes d'elements nutritifs, sauf
# l'uree (tonnes de produit). country est le code pays M49.

load_faostat_haz_source <- function(
  years,
  use_temp_data = TRUE,
  verbose = FALSE,
  allow_download = TRUE
) {

  # Fichiers volumineux : le delai R par defaut (60 s) est trop court.
  previous_options <- options(timeout = max(1800, getOption("timeout")))
  on.exit(options(previous_options), add = TRUE)

  items <- c(
    "Nutrient nitrogen N (total)" = "nitrogen",
    "Nutrient phosphate P2O5 (total)" = "phosphate",
    "Urea" = "urea"
  )

  fetch_domain <- function(
    domain
  ) {
    directory <- tempfile("faostat-")
    dir.create(directory)
    on.exit(unlink(directory, recursive = TRUE), add = TRUE)
    archive <- file.path(directory, "data.zip")
    file <- paste0("Inputs_", domain, "_E_All_Data_(Normalized)")
    download.file(
      paste0("https://bulks-faostat.fao.org/production/", file, ".zip"),
      archive, mode = "wb", quiet = !verbose
    )
    unzip(archive, files = paste0(file, ".csv"), exdir = directory)
    fread(file.path(directory, paste0(file, ".csv")), colClasses = "character", encoding = "Latin-1") %>%
      as.data.frame() %>%
      filter(Element == "Production", Item %in% names(items), as.integer(Year) >= 2010) %>%
      transmute(m49 = sub("'", "", `Area Code (M49)`), area = Area, item = Item, year = Year, value = Value)
  }

  read_accounts_source_cache(
    file.path(download_dir, "faostat_fertilizers_production.csv"),
    function() map_dfr(c("FertilizersNutrient", "FertilizersProduct"), fetch_domain),
    c("m49", "item", "year", "value"),
    use_temp_data,
    allow_download
  ) %>%
    filter(year %in% as.character(years), !is.na(value)) %>%
    transmute(year, country = as.integer(m49), item = unname(items[item]), value)
}
