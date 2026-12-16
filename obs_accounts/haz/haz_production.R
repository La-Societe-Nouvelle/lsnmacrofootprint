# La Societe Nouvelle

# Production de produits dangereux par pays FIGARO, en tonnes.
#
#   1. UE27         : valeurs nationales PRODCOM ; les valeurs confidentielles
#                     sont estimees par repartition de l'ecart entre le total UE
#                     et la somme des valeurs publiees, produit par produit ;
#   2. Royaume-Uni  : ecart UE28 - UE27 tant qu'il est publie (2019) ;
#   3. Hors PRODCOM : modele (engrais FAOSTAT et production C20 de FIGARO) aux
#                     intensites observees dans l'UE27.
#
# Le resultat distingue l'usage captif (consomme par le producteur) des ventes.

UREA_NITROGEN_CONTENT <- 0.46

# Valeur publiee la plus proche dans la serie (interpolee entre deux annees).
nearest_published_value <- function(
  year,
  value
) {
  known <- !is.na(value)
  if (!any(known)) return(rep(NA_real_, length(value)))
  if (sum(known) == 1L) return(rep(value[known], length(value)))
  approx(as.integer(year)[known], value[known], as.integer(year), rule = 2)$y
}

# Moyenne mobile centree sur cinq ans (fenetre reduite aux bords).
centered_mean <- function(
  year,
  value
) {
  year <- as.integer(year)
  map_dbl(year, ~ mean(value[abs(year - .x) <= 2L]))
}

# =============================================================================
# 1. UE27 : repartition des valeurs confidentielles
# =============================================================================
# prd_c20 : production de la branche C20 (year, country, prd).

estimate_eu_haz_production <- function(
  prodcom,
  prd_c20,
  eu_countries
) {

  eu_products <- prodcom %>%
    filter(country == "EU27_2020") %>%
    select(year, product, eu_total = total, eu_sold = sold)

  eu_prd_shares <- prd_c20 %>%
    filter(country %in% eu_countries) %>%
    group_by(year) %>%
    mutate(prd_share = prd / sum(prd)) %>%
    ungroup() %>%
    select(year, country, prd_share)

  prodcom %>%
    filter(country %in% eu_countries) %>%
    inner_join(eu_products, by = c("year", "product")) %>%
    left_join(eu_prd_shares, by = c("year", "country")) %>%
    # A priori d'une valeur confidentielle : niveau publie le plus proche du pays
    # (au moins ses ventes publiees), sinon sa part dans la production C20.
    group_by(country, product) %>%
    mutate(nearest = nearest_published_value(year, total)) %>%
    ungroup() %>%
    mutate(
      default = prd_share * coalesce(eu_total, 0),
      prior = coalesce(pmax(nearest, sold, na.rm = TRUE), default),
      prior = if_else(is.na(total), pmax(prior, 0.01 * default), 0)
    ) %>%
    group_by(year, product) %>%
    mutate(
      residual = pmax(eu_total - sum(total, na.rm = TRUE), 0),
      estimated = case_when(
        !is.na(total) ~ 0,
        is.na(residual) ~ prior,              # total UE non publie
        sum(prior) > 0 ~ residual * prior / sum(prior),
        TRUE ~ 0
      )
    ) %>%
    ungroup() %>%
    mutate(
      production = coalesce(total, 0) + estimated,
      # Part captive : celle du pays si elle est publiee, sinon celle de l'UE.
      captive_share = coalesce(
        if_else(total > 0, 1 - sold / total, NA_real_),
        if_else(eu_total > 0, 1 - eu_sold / eu_total, NA_real_)
      ),
      captive_share = pmin(pmax(captive_share, 0), 1)
    ) %>%
    group_by(year) %>%
    mutate(
      captive_share = coalesce(
        captive_share,
        weighted.mean(captive_share, production, na.rm = TRUE)
      )
    ) %>%
    group_by(year, country, group) %>%
    summarise(
      captive = sum(production * captive_share),
      sold = sum(production * (1 - captive_share)),
      estimated = sum(estimated),
      .groups = "drop"
    )
}

# =============================================================================
# 2. Variables d'estimation par groupe de produits
# =============================================================================
# ammonia : azote total ; nitrates : azote hors uree (l'uree n'est pas classee
# dangereuse) ; phosphates : P2O5 ; other : production de la branche C20.
# FIGW1 correspond au monde moins les autres pays FIGARO.

build_haz_drivers <- function(
  fertilizers,
  prd_c20,
  countries
) {

  world_m49 <- 1L
  years <- sort(unique(prd_c20$year))

  complete_item <- function(
    data,
    item_i
  ) {
    data %>%
      filter(item == item_i) %>%
      select(year, m49 = country, value) %>%
      complete(year = years, m49) %>%
      group_by(m49) %>%
      mutate(value = nearest_published_value(year, value)) %>%
      ungroup()
  }

  nitrogen <- complete_item(fertilizers, "nitrogen") %>% rename(nitrogen = value)
  phosphate <- complete_item(fertilizers, "phosphate") %>% rename(phosphate = value)

  # L'uree est declaree irregulierement : part moyenne dans l'azote du pays,
  # ou moyenne des pays declarants a defaut.
  urea_shares <- fertilizers %>%
    filter(item %in% c("nitrogen", "urea"), country != world_m49) %>%
    pivot_wider(names_from = item, values_from = value) %>%
    filter(!is.na(urea), nitrogen > 0)

  # Declarants individuels : pays FIGARO (les zones FAOSTAT feraient doublon).
  world_urea_share <- urea_shares %>%
    filter(country %in% countries$m49) %>%
    summarise(share = min(sum(urea) * UREA_NITROGEN_CONTENT / sum(nitrogen), 1)) %>%
    pull(share)

  urea_shares <- urea_shares %>%
    group_by(m49 = country) %>%
    summarise(
      urea_share = min(sum(urea) * UREA_NITROGEN_CONTENT / sum(nitrogen), 1),
      .groups = "drop"
    )

  nutrients <- nitrogen %>%
    full_join(phosphate, by = c("year", "m49")) %>%
    left_join(urea_shares, by = "m49") %>%
    mutate(
      across(c(nitrogen, phosphate), ~ coalesce(.x, 0)),
      ammonia = nitrogen,
      nitrates = nitrogen * (1 - coalesce(urea_share, world_urea_share)),
      phosphates = phosphate
    ) %>%
    select(year, m49, ammonia, nitrates, phosphates)

  by_country <- prd_c20 %>%
    left_join(countries %>% select(country, m49), by = "country") %>%
    left_join(nutrients, by = c("year", "m49")) %>%
    mutate(across(c(ammonia, nitrates, phosphates), ~ coalesce(.x, 0)))

  # Reste du monde : l'uree y est inconnue en detail, part moyenne appliquee.
  rest_of_world <- nitrogen %>%
    filter(m49 == world_m49) %>%
    inner_join(phosphate %>% filter(m49 == world_m49), by = c("year", "m49")) %>%
    inner_join(
      by_country %>%
        filter(country != "FIGW1") %>%
        group_by(year) %>%
        summarise(across(c(ammonia, phosphates), sum), .groups = "drop"),
      by = "year"
    ) %>%
    transmute(
      year,
      country = "FIGW1",
      ammonia = pmax(nitrogen - ammonia, 0),
      nitrates = ammonia * (1 - world_urea_share),
      phosphates = pmax(phosphate - phosphates, 0)
    )

  by_country %>%
    select(year, country, ammonia, nitrates, phosphates, other = prd) %>%
    rows_update(rest_of_world, by = c("year", "country"), unmatched = "ignore") %>%
    pivot_longer(c(ammonia, nitrates, phosphates, other), names_to = "group", values_to = "driver")
}

# =============================================================================
# 3. Production de tous les pays FIGARO
# =============================================================================
# Retour : year, country, captive, sold, estimated_share. Les annees absentes de
# PRODCOM ne sont pas produites.

build_haz_production <- function(
  prodcom,
  chmhaz,
  fertilizers,
  prd_c20,
  countries
) {

  eu_countries <- countries$country[countries$method == "eu27"]
  prodcom_years <- unique(prodcom$year[prodcom$country == "EU27_2020" & !is.na(prodcom$total)])
  prodcom <- prodcom %>% filter(year %in% prodcom_years)

  # --- UE27, recalee sur l'indicateur officiel annuel -------------------------

  eu_production <- estimate_eu_haz_production(prodcom, prd_c20, eu_countries)

  calibration <- eu_production %>%
    group_by(year) %>%
    summarise(production = sum(captive + sold), .groups = "drop") %>%
    left_join(chmhaz %>% select(year, official = value), by = "year") %>%
    transmute(year, factor = coalesce(official / production, 1))

  eu_production <- eu_production %>%
    left_join(calibration, by = "year") %>%
    mutate(across(c(captive, sold, estimated), ~ .x * factor)) %>%
    select(-factor)

  # --- Modele : intensites de l'UE27 par groupe de produits -------------------
  # Le rapport aux engrais est technique : il est calcule sur l'ensemble des
  # annees. Le rapport a la production C20, en valeur, suit les prix : annuel.
  # L'estimation qui en decoule est lissee sur cinq ans : les taux de change et
  # les chocs propres a l'UE ne sont pas des variations de tonnage ailleurs.

  drivers <- build_haz_drivers(fertilizers, prd_c20, countries) %>%
    filter(year %in% prodcom_years)

  intensities <- eu_production %>%
    full_join(drivers %>% filter(country %in% eu_countries), by = c("year", "country", "group")) %>%
    group_by(year, group) %>%
    summarise(across(c(captive, sold, driver), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
    group_by(group) %>%
    mutate(across(c(captive, sold, driver), ~ if (first(group) == "other") .x else sum(.x))) %>%
    ungroup() %>%
    transmute(year, group, captive_rate = captive / driver, sold_rate = sold / driver)

  model <- drivers %>%
    inner_join(intensities, by = c("year", "group")) %>%
    mutate(captive = driver * captive_rate, sold = driver * sold_rate) %>%
    group_by(country, group) %>%
    mutate(across(
      c(captive, sold),
      ~ if (first(group) == "other") centered_mean(year, .x) else .x
    )) %>%
    group_by(year, country) %>%
    summarise(across(c(captive, sold), sum), .groups = "drop")

  # --- Royaume-Uni : UE28 - UE27, puis modele cale sur les dernieres annees ---

  gb_observed <- prodcom %>%
    filter(country %in% c("EU28", "EU27_2020")) %>%
    select(year, country, product, total) %>%
    pivot_wider(names_from = country, values_from = total)
  if (!"EU28" %in% names(gb_observed)) gb_observed$EU28 <- NA_real_

  gb_observed <- gb_observed %>%
    filter(!is.na(EU28), !is.na(EU27_2020)) %>%
    group_by(year) %>%
    summarise(observed = sum(pmax(EU28 - EU27_2020, 0)), .groups = "drop") %>%
    left_join(calibration, by = "year") %>%
    transmute(year, observed = observed * factor)

  gb_production <- model %>%
    filter(country == "GB") %>%
    left_join(gb_observed, by = "year") %>%
    mutate(ratio = observed / (captive + sold))

  gb_ratio <- gb_production %>%
    filter(!is.na(ratio)) %>%
    slice_max(year, n = 3) %>%
    summarise(ratio = mean(ratio)) %>%
    pull(ratio)

  gb_production <- gb_production %>%
    mutate(
      estimated_share = if_else(is.na(observed), 1, 0),
      ratio = coalesce(ratio, gb_ratio, 1),
      captive = captive * ratio,
      sold = sold * ratio
    ) %>%
    select(year, country, captive, sold, estimated_share)

  # --- Petits declarants : valeurs nationales publiees (production negligeable)

  national_countries <- countries$country[countries$method == "national"]
  national_production <- model %>%
    filter(country %in% national_countries) %>%
    select(year, country) %>%
    left_join(
      prodcom %>%
        filter(country %in% national_countries) %>%
        group_by(year, country) %>%
        summarise(sold = sum(total, na.rm = TRUE), .groups = "drop"),
      by = c("year", "country")
    ) %>%
    mutate(captive = 0, sold = coalesce(sold, 0), estimated_share = 0)

  # --- Assemblage -------------------------------------------------------------

  bind_rows(
    eu_production %>%
      group_by(year, country) %>%
      summarise(across(c(captive, sold, estimated), sum), .groups = "drop") %>%
      mutate(estimated_share = if_else(captive + sold > 0, estimated / (captive + sold), 0)) %>%
      select(-estimated),
    gb_production,
    national_production,
    model %>%
      filter(country %in% countries$country[countries$method == "model"]) %>%
      mutate(estimated_share = 1)
  ) %>%
    select(year, country, captive, sold, estimated_share) %>%
    arrange(year, country)
}
