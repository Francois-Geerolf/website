#!/usr/bin/env Rscript
# Normales d'enneigement (1991-2020) d'une station, jour par jour de la saison
# (1er novembre -> 31 mai), à partir des données quotidiennes Météo-France
# (data.gouv.fr, « Données climatologiques de base - quotidiennes »).
# À relancer rarement (les normales ne bougent pas) :
#   cd ~/github/website && Rscript data/meteo/_neige_normales.R
# -> data/meteo/neige_normales.csv, lu par meteo_snow_normals() (code/meteo.R)

postes <- c("74014400" = "Flaine")   # poste nivologique, 1620 m, mesuré depuis 1973
url <- "https://meteofrance.s3.sbg.io.cloud.ovh.net/data/synchro_ftp/BASE/QUOT/Q_74_previous-1950-2024_autres-parametres.csv.gz"

tmp <- tempfile(fileext = ".csv.gz")
curl::curl_download(url, tmp)
x <- data.table::fread(tmp, select = c("NUM_POSTE", "AAAAMMJJ", "NEIGETOT06", "NEIGETOTX"),
                       colClasses = list(character = c("NUM_POSTE", "AAAAMMJJ")))

normales <- tibble::as_tibble(x) |>
  dplyr::filter(NUM_POSTE %in% names(postes)) |>
  dplyr::transmute(poste = NUM_POSTE, date = as.Date(AAAAMMJJ, "%Y%m%d"),
                   neige = dplyr::coalesce(NEIGETOT06, NEIGETOTX)) |>
  dplyr::mutate(saison = lubridate::year(date) - (lubridate::month(date) < 8),
                jour = as.integer(date - as.Date(paste0(saison, "-11-01")))) |>
  dplyr::filter(saison >= 1991, saison <= 2020, jour >= 0, jour <= 211, !is.na(neige)) |>
  dplyr::group_by(poste, jour) |>
  dplyr::summarise(q10 = stats::quantile(neige, 0.1), q50 = stats::median(neige),
                   q90 = stats::quantile(neige, 0.9), n = dplyr::n(), .groups = "drop") |>
  dplyr::group_by(poste) |>
  dplyr::mutate(dplyr::across(c(q10, q50, q90),
                              \(v) round(as.numeric(stats::filter(v, rep(1 / 7, 7), sides = 2))))) |>
  dplyr::ungroup() |>
  dplyr::mutate(nom = postes[poste], .after = poste)

readr::write_csv(normales, here::here("data", "meteo", "neige_normales.csv"))
print(dplyr::filter(normales, jour %% 30 == 0))
