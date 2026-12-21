#!/usr/bin/env Rscript
# Historique d'enneigement de toutes les stations de montagne Météo-France, à partir
# des données quotidiennes (data.gouv.fr, « Données climatologiques de base -
# quotidiennes », fichiers « autres paramètres » : NEIGETOT06 / NEIGETOTX en cm).
#
# Produit (lus par code/meteo.R) :
#  - data/meteo/neige_normales.parquet : normales 1991-2020 jour par jour de saison
#    (1er novembre = jour 0), quantiles 10/50/90 lissés sur 7 jours, pour chaque
#    poste ayant au moins 15 hivers mesurés sur la période ;
#  - data/meteo/neige_saisons.parquet : un résumé par poste et par hiver terminé
#    (hauteur max, jours avec ≥ 1 cm et ≥ 50 cm, moyenne décembre-mars).
#
# À relancer une fois par an, après l'hiver (~200 Mo téléchargés) :
#   cd ~/github/website && Rscript data/meteo/_neige_normales.R

source(here::here("code", "meteo.R"))

id <- "6569b51ae64326786e4e8e1a"   # Données climatologiques de base - quotidiennes
res <- jsonlite::fromJSON(paste0("https://www.data.gouv.fr/api/1/datasets/", id, "/"))$resources
urls <- res$url[grepl("autres-parametres", res$url) &
                  grepl(paste0("/Q_(", paste(meteo_snow_massifs$dept, collapse = "|"),
                               ")_(previous-1950|latest)"), res$url)]

lire <- function(u) {
  message("⬇️  ", basename(u))
  tmp <- tempfile(fileext = ".csv.gz"); on.exit(unlink(tmp))
  curl::curl_download(u, tmp, quiet = TRUE)
  x <- data.table::fread(tmp, select = c("NUM_POSTE", "NOM_USUEL", "LAT", "LON", "ALTI",
                                         "AAAAMMJJ", "NEIGETOT06", "NEIGETOTX"),
                         colClasses = list(character = c("NUM_POSTE", "AAAAMMJJ")))
  x[!is.na(NEIGETOT06) | !is.na(NEIGETOTX)]
}

q <- data.table::rbindlist(lapply(urls, lire)) |>
  tibble::as_tibble() |>
  dplyr::filter(!grepl("-S-$|^OCCAS ", NOM_USUEL)) |>
  dplyr::transmute(poste = NUM_POSTE, nom = meteo_snow_name(NOM_USUEL),
                   dept = ifelse(substr(poste, 1, 2) == "20", "20", substr(poste, 1, 2)),
                   lat = LAT, lon = LON, alti = ALTI,
                   date = as.Date(AAAAMMJJ, "%Y%m%d"),
                   neige = dplyr::coalesce(NEIGETOT06, NEIGETOTX)) |>
  dplyr::distinct(poste, date, .keep_all = TRUE) |>
  dplyr::mutate(saison = lubridate::year(date) - (lubridate::month(date) < 8),
                jour = as.integer(date - as.Date(paste0(saison, "-11-01"))))

# Métadonnées : dernière position / altitude connue de chaque poste
meta <- q |> dplyr::group_by(poste) |> dplyr::slice_max(date, n = 1, with_ties = FALSE) |>
  dplyr::ungroup() |> dplyr::select(poste, nom, dept, lat, lon, alti)

# --- normales 1991-2020 ------------------------------------------------------------
normales <- q |>
  dplyr::filter(saison >= 1991, saison <= 2020, jour >= 0, jour <= 211) |>
  dplyr::group_by(poste) |>
  dplyr::filter(dplyr::n_distinct(saison) >= 15) |>
  dplyr::group_by(poste, jour) |>
  dplyr::summarise(q10 = stats::quantile(neige, 0.1), q50 = stats::median(neige),
                   q90 = stats::quantile(neige, 0.9), n = dplyr::n(), .groups = "drop") |>
  dplyr::group_by(poste) |>
  tidyr::complete(jour = 0:211) |>
  dplyr::arrange(jour, .by_group = TRUE) |>
  dplyr::mutate(dplyr::across(c(q10, q50, q90), \(v) round(as.numeric(
    stats::filter(v, rep(1 / 7, 7), sides = 2))))) |>
  dplyr::ungroup() |>
  dplyr::filter(!is.na(n)) |>
  dplyr::left_join(dplyr::select(meta, poste, nom), by = "poste") |>
  dplyr::relocate(nom, .after = poste)

# --- résumé par hiver (hivers terminés seulement) ------------------------------
en_cours <- meteo_snow_season_start()
saisons <- q |>
  dplyr::filter(jour >= 0, jour <= 211, as.Date(paste0(saison, "-11-01")) < en_cours) |>
  dplyr::group_by(poste, saison) |>
  dplyr::summarise(
    n_obs = dplyr::n(),
    n_hiver = sum(jour >= 30 & jour <= 150),          # 1er décembre -> 31 mars (121 jours)
    max = max(neige), date_max = date[which.max(neige)],
    jours_1cm = sum(neige >= 1 & jour >= 30 & jour <= 150),
    jours_50cm = sum(neige >= 50 & jour >= 30 & jour <= 150),
    moy_hiver = round(mean(neige[jour >= 30 & jour <= 150])),
    .groups = "drop") |>
  # hiver « complet » : au moins 100 des 121 jours de décembre à mars mesurés
  dplyr::mutate(complet = n_hiver >= 100) |>
  dplyr::left_join(meta, by = "poste") |>
  dplyr::relocate(nom, dept, alti, lat, lon, .after = poste)

# Montagne seulement (≥ 600 m), et normales des postes réellement enneigés
garder <- meta$poste[meta$alti >= 600]
normales <- normales |> dplyr::filter(poste %in% garder) |>
  dplyr::group_by(poste) |> dplyr::filter(max(q90, na.rm = TRUE) > 0) |> dplyr::ungroup()
saisons <- dplyr::filter(saisons, poste %in% garder)

arrow::write_parquet(normales, here::here("data", "meteo", "neige_normales.parquet"), compression = "zstd")
arrow::write_parquet(saisons, here::here("data", "meteo", "neige_saisons.parquet"), compression = "zstd")
message("✅ ", dplyr::n_distinct(normales$poste), " postes avec normales, ",
        dplyr::n_distinct(saisons$poste), " postes / ", nrow(saisons), " hivers")
