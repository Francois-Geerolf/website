# Publications de l'Insee, d'après l'historique data/insee/calendrier_historique.csv
# (complété à chaque build par data/insee/calendrier.qmd), au format de code/calendar_widget.R.
# Utilisé par data/calendrier.qmd (calendrier global) et data/insee/index.qmd (aperçu).
# Passé : tout ce qui a été relevé ; à venir : la date du relevé le plus récent de chaque titre.
# prefixe : chemin des liens vers les pages Insee depuis la page appelante ("insee/" depuis data/).
insee_evenements <- function(aujourd_hui, prefixe = "insee/") {
  heure <- function(hh, mm) ifelse(is.na(hh) | is.na(mm), NA_character_,
                                   paste0(as.integer(hh), "h", ifelse(mm == "00", "", mm)))
  norm <- function(t) tolower(t) |> gsub("[’`]", "'", x = _) |> gsub("[–—]", "-", x = _) |> stringr::str_squish()
  h <- readr::read_csv(here::here("data", "insee", "calendrier_historique.csv"),
                       col_types = readr::cols(.default = "c"), na = character()) |>
    dplyr::filter(!grepl("^Semaine du", `Données`), grepl("^\\d{4}-\\d{2}-\\d{2}", `Date/heure`)) |>
    dplyr::mutate(titre = stringr::str_squish(`Données`), d = as.Date(substr(`Date/heure`, 1, 10)),
                  h = heure(substr(`Date/heure`, 12, 13), substr(`Date/heure`, 15, 16)))
  passe <- h |> dplyr::filter(d < aujourd_hui) |> dplyr::distinct(titre, d, .keep_all = TRUE)
  avenir <- h |> dplyr::arrange(dplyr::desc(Horodatage)) |> dplyr::distinct(titre, .keep_all = TRUE) |>
    dplyr::filter(d >= aujourd_hui)
  coll_re <- "\\s+[–-]\\s+(Insee (Première|Focus|Analyses|Références|Résultats|Méthodes))$"
  series <- readr::read_csv(here::here("data", "insee", "_calendrier_series.csv"), col_types = "cccc", na = character())
  lien <- function(t) vapply(norm(t), function(x) {
    i <- which(vapply(series$motif, function(m) grepl(m, x, perl = TRUE), logical(1)))
    if (length(i)) paste0(prefixe, series$page[i[1]], ".html") else NA_character_
  }, character(1), USE.NAMES = FALSE)
  dplyr::bind_rows(passe, avenir) |>
    dplyr::transmute(d, h, c = stringr::str_match(titre, coll_re)[, 2],
                     t = stringr::str_remove(titre, coll_re), f = NA_character_, u = lien(titre))
}
