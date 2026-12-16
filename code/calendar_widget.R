# calendar_widget() : calendrier visuel des publications (cartes, mois, agenda, export .ics),
# sur le modèle de data/insee/calendrier.qmd. Le JavaScript et le CSS sont dans
# code/calendar_widget.inc ; à appeler dans un chunk R (sortie « asis ») :
#
#   source(here::here("code", "calendar_widget.R"))
#   calendar_widget(events, types = ..., lang = "en", phares = ..., src = list(label = ..., url = ...))
#
# events : data frame avec
#   d (Date, obligatoire), t (titre, obligatoire), k (type, l'un des types$k),
#   h (heure « 10:00 » ou « 8h45 », facultatif), c (étiquette grise, ex. période de référence),
#   f (info-bulle), u (lien vers une page du site).
# types  : data frame k, label (légende), short (pastille), color — dans l'ordre de la légende ;
#          la première couleur sert d'accent.
# phares : data frame l (libellé), m (motif regexp sur le titre, insensible à la casse), u (lien facultatif).
# ahead  : nombre maximal de mois affichés après le mois en cours ; agenda : jours de l'agenda
#          affichés d'emblée (le reste derrière un bouton). Utiles quand la source annonce un an ou plus.
calendar_widget <- function(events, types, lang = c("fr", "en"), phares = NULL, src = NULL,
                            maj = NULL, repli = FALSE, notes = NULL, undated = NULL, back = 3,
                            tz = "Europe/Paris", ics = list(name = "calendar", prefix = NULL, uid = "cal"),
                            noun = NULL, srcnote = NULL, ahead = NULL, agenda = NULL) {
  lang <- match.arg(lang)
  ev <- as.data.frame(events, stringsAsFactors = FALSE)
  ev$d <- format(as.Date(ev$d), "%Y-%m-%d")
  ev <- ev[!is.na(ev$d) & !is.na(ev$t) & nzchar(ev$t), intersect(c("d", "h", "t", "f", "c", "k", "u"), names(ev)), drop = FALSE]
  for (v in intersect(c("h", "f", "c", "u"), names(ev))) ev[[v]][is.na(ev[[v]]) | !nzchar(ev[[v]])] <- NA
  if (is.null(maj)) maj <- if (lang == "fr") {
    paste0(trimws(format(Sys.time(), "%e")), " ", c("janvier","février","mars","avril","mai","juin","juillet","août","septembre","octobre","novembre","décembre")[as.integer(format(Sys.time(), "%m"))],
           format(Sys.time(), " %Y à %Hh%M"))
  } else paste0(trimws(format(Sys.time(), "%e")), " ", month.name[as.integer(format(Sys.time(), "%m"))], format(Sys.time(), " %Y, %H:%M"))
  data <- list(lang = lang, maj = maj, repli = isTRUE(repli), tz = tz, back = back,
               types = types, phares = phares, events = ev, notes = notes, undated = undated,
               src = src, srcnote = srcnote, ics = ics, noun = noun, ahead = ahead, agenda = agenda)
  data <- data[!vapply(data, is.null, logical(1))]
  json <- jsonlite::toJSON(data, auto_unbox = TRUE, na = "null", dataframe = "rows", null = "null")
  json <- gsub("</", "<\\\\/", json, fixed = TRUE)
  widget <- paste(readLines(here::here("code", "calendar_widget.inc"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  knitr::asis_output(paste0("\n```{=html}\n<div id=\"fg-cal\" class=\"fg-cal\"></div>\n",
                            "<script type=\"application/json\" id=\"fg-cal-data\">", json, "</script>\n",
                            widget, "\n```\n"))
}
