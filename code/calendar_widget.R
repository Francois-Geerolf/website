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

# calendar_teaser() : aperçu court des prochaines publications, pour les pages d'index,
# avec un lien vers le calendrier complet. HTML statique (sans JavaScript).
#
#   calendar_teaser(events, types, lang = "fr", url = "calendrier.html")
#
# events : mêmes colonnes que calendar_widget() (d, t obligatoires ; h, c, k, u facultatifs).
# types  : facultatif, data frame k, short (ou label), color — couleur et texte des pastilles ;
#          colonne logo facultative (URL d'une petite image, p. ex. https://fgeerolf.com/data/logos/insee.png).
# days   : fenêtre affichée (jours) ; n : nombre maximal de lignes. Si la fenêtre contient
#          moins de 3 publications, l'aperçu montre les n suivantes, quelle que soit leur date.
# extra  : liens supplémentaires en pied d'encadré, vecteur nommé c(libellé = url) ;
#          extra_logos : URL d'un logo pour chacun (NA pour aucun).
calendar_teaser <- function(events, types = NULL, lang = c("fr", "en"), url, days = 14, n = 8,
                            title = NULL, extra = NULL, extra_logos = NULL, today = NULL) {
  lang <- match.arg(lang)
  fr <- lang == "fr"
  esc <- function(x) htmltools::htmlEscape(as.character(x))
  if (is.null(today)) today <- as.Date(format(Sys.time(), "%Y-%m-%d", tz = "Europe/Paris"))
  ev <- as.data.frame(events, stringsAsFactors = FALSE)
  ev$d <- as.Date(ev$d)
  for (v in c("h", "c", "k", "u")) if (is.null(ev[[v]])) ev[[v]] <- NA_character_
  ev <- ev[!is.na(ev$d) & ev$d >= today & !is.na(ev$t) & nzchar(ev$t), , drop = FALSE]
  hm <- function(h) { h <- dplyr::coalesce(as.character(h), ""); m <- regmatches(h, regexec("^(\\d{1,2})[:h](\\d{2})?", h))
    vapply(m, function(x) if (length(x)) as.numeric(x[2]) * 60 + dplyr::coalesce(as.numeric(x[3]), 0) else 9999, numeric(1)) }
  ev <- ev[order(ev$d, hm(ev$h), ev$t), , drop = FALSE]
  dans <- ev[ev$d < today + days, , drop = FALSE]
  montre <- if (nrow(dans) >= 3) utils::head(dans, n) else utils::head(ev, n)

  J <- if (fr) c("dim.", "lun.", "mar.", "mer.", "jeu.", "ven.", "sam.") else c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")
  M <- if (fr) c("janv.", "févr.", "mars", "avr.", "mai", "juin", "juil.", "août", "sept.", "oct.", "nov.", "déc.") else month.abb
  jour <- function(d) {
    w <- J[as.integer(format(d, "%w")) + 1]; j <- as.integer(format(d, "%d")); m <- M[as.integer(format(d, "%m"))]
    lab <- if (fr) paste(w, j, m) else paste0(w, " ", j, " ", m)
    if (d == today) lab <- if (fr) "Aujourd'hui" else "Today"
    if (d == today + 1) lab <- if (fr) "Demain" else "Tomorrow"
    lab
  }
  heure <- function(h) {
    h <- as.character(h); if (is.na(h) || !nzchar(h)) return("")
    x <- regmatches(h, regexec("^(\\d{1,2})[:h](\\d{2})?", h))[[1]]
    if (!length(x)) return(esc(h))
    mm <- if (is.na(x[3]) || !nzchar(x[3])) "00" else x[3]
    if (fr) paste0(as.integer(x[2]), "h", if (mm == "00") "" else mm) else paste0(sprintf("%02d", as.integer(x[2])), ":", mm)
  }
  tag <- function(k) {
    if (is.na(k) || !nzchar(k)) return("<span></span>")  # garde la grille alignée
    i <- if (!is.null(types)) match(k, types$k) else NA
    lab <- if (!is.na(i)) (if (!is.null(types$short)) types$short[i] else types$label[i]) else k
    col <- if (!is.na(i)) types$color[i] else "#8d99ae"
    lg <- if (!is.na(i) && !is.null(types$logo) && !is.na(types$logo[i])) sprintf('<img class="fgt-logo" src="%s" alt="">', esc(types$logo[i])) else ""
    sprintf('<span class="fgt-tag" style="--c:%s">%s%s</span>', esc(col), lg, esc(lab))
  }

  lignes <- character(0)
  der <- as.Date(NA)
  for (i in seq_len(nrow(montre))) {
    e <- montre[i, ]
    nouveau <- is.na(der) || e$d != der
    der <- e$d
    t <- if (nchar(e$t) > 110) paste0(sub("\\s+\\S*$", "", substr(e$t, 1, 105)), "…") else e$t
    titre <- if (!is.na(e$u) && nzchar(e$u)) sprintf('<a href="%s" title="%s">%s</a>', esc(e$u), esc(e$t), esc(t)) else
      sprintf('<span title="%s">%s</span>', esc(e$t), esc(t))
    per <- if (!is.na(e$c) && nzchar(e$c)) sprintf(' <span class="fgt-c">%s</span>', esc(e$c)) else ""
    lignes <- c(lignes, sprintf(
      '<li class="%s"><span class="fgt-d">%s</span><span class="fgt-h">%s</span>%s<span class="fgt-t">%s%s</span></li>',
      if (nouveau) "fgt-new" else "", if (nouveau) esc(jour(e$d)) else "", heure(e$h), tag(e$k), titre, per))
  }
  if (is.null(title)) title <- if (fr) "Prochaines publications" else "Upcoming releases"
  sous <- if (!nrow(montre)) "" else if (nrow(dans) >= 3) {
    if (fr) paste0(nrow(dans), " dans les ", days, " prochains jours") else paste0(nrow(dans), " in the next ", days, " days")
  } else ""
  reste <- nrow(ev) - nrow(montre)
  pied <- if (reste > 0) {
    if (fr) paste0("et ", reste, " autre", if (reste > 1) "s", " annoncée", if (reste > 1) "s", " jusqu'au ", trimws(format(max(ev$d), "%e")), " ", M[as.integer(format(max(ev$d), "%m"))], format(max(ev$d), " %Y"))
    else paste0("and ", reste, " more announced up to ", trimws(format(max(ev$d), "%e")), " ", month.name[as.integer(format(max(ev$d), "%m"))], format(max(ev$d), " %Y"))
  } else ""
  liens <- c(stats::setNames(url, if (fr) "Calendrier complet →" else "Full calendar →"), extra)
  logos <- c(NA, if (length(extra)) rep_len(if (is.null(extra_logos)) NA else extra_logos, length(extra)))
  logos <- ifelse(is.na(logos), "", sprintf('<img class="fgt-logo" src="%s" alt="">', esc(logos)))
  liens_html <- paste(sprintf('<a class="fgt-go" href="%s">%s%s</a>', esc(liens), logos, esc(names(liens))), collapse = "")
  corps <- if (length(lignes)) paste0('<ul class="fgt-list">', paste(lignes, collapse = ""), "</ul>") else
    sprintf('<p class="fgt-vide">%s</p>', if (fr) "Aucune publication annoncée pour le moment." else "No release announced at the moment.")
  css <- paste0(
    ".fg-teaser{border:1px solid #e3e6ec;border-left:4px solid #257de0;border-radius:10px;padding:.8rem 1rem .7rem;margin:1rem 0 1.4rem;background:#fbfcfe;font-size:.92rem}",
    ".fg-teaser .fgt-head{display:flex;flex-wrap:wrap;align-items:baseline;gap:.2rem .6rem;margin-bottom:.45rem}",
    ".fg-teaser .fgt-title{font-weight:700;font-size:1rem}.fg-teaser .fgt-sub{color:#6b7280;font-size:.85rem}",
    ".fg-teaser .fgt-list{list-style:none;margin:0;padding:0}",
    ".fg-teaser .fgt-list li{display:grid;grid-template-columns:7.2rem 3.2rem auto 1fr;gap:.55rem;align-items:baseline;padding:.18rem 0}",
    ".fg-teaser .fgt-list li.fgt-new{border-top:1px solid #eef0f4}.fg-teaser .fgt-list li:first-child{border-top:0}",
    ".fg-teaser .fgt-d{font-weight:600;white-space:nowrap}.fg-teaser .fgt-h{color:#6b7280;font-variant-numeric:tabular-nums}",
    ".fg-teaser .fgt-tag{font-size:.72rem;font-weight:600;color:var(--c);background:color-mix(in srgb,var(--c) 12%,transparent);border-radius:999px;padding:.05rem .5rem;white-space:nowrap}",
    ".fg-teaser .fgt-logo{height:1.05em;width:1.05em;object-fit:contain;vertical-align:-.2em;margin-right:.3em}",
    ".fg-teaser .fgt-t a{text-decoration:none}.fg-teaser .fgt-t a:hover{text-decoration:underline}",
    ".fg-teaser .fgt-c{color:#6b7280;font-size:.8rem;margin-left:.3rem}",
    ".fg-teaser .fgt-foot{display:flex;flex-wrap:wrap;justify-content:space-between;align-items:center;gap:.4rem .8rem;margin-top:.5rem;color:#6b7280;font-size:.85rem}",
    ".fg-teaser .fgt-links{display:flex;flex-wrap:wrap;gap:.4rem}",
    ".fg-teaser .fgt-go{font-weight:600;text-decoration:none;border:1px solid #cfd8e6;border-radius:6px;padding:.15rem .6rem;background:#fff}",
    ".fg-teaser .fgt-go:hover{background:#eef4fd}.fg-teaser .fgt-vide{margin:.2rem 0;color:#6b7280}",
    ".fg-teaser.fgt-noh .fgt-list li{grid-template-columns:7.2rem auto 1fr}.fg-teaser.fgt-noh .fgt-h{display:none}",
    "@media (max-width:640px){.fg-teaser .fgt-list li{grid-template-columns:6.4rem auto 1fr}.fg-teaser .fgt-h{display:none}}")
  html <- paste0('<style>', css, '</style><div class="fg-teaser', if (all(is.na(montre$h) | !nzchar(as.character(montre$h)))) ' fgt-noh', '"><div class="fgt-head"><span class="fgt-title">', esc(title),
                 '</span><span class="fgt-sub">', esc(sous), '</span></div>', corps,
                 '<div class="fgt-foot"><span>', esc(pied), '</span><span class="fgt-links">', liens_html, '</span></div></div>')
  knitr::asis_output(paste0("\n```{=html}\n", html, "\n```\n"))
}
