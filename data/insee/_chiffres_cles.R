# « Chiffres clés » de data/insee/index.qmd : un tableau par section (dernière
# valeur, valeur précédente, évolution sur un an et sur dix ans, mini-courbe), sur
# le modèle du tableau des barèmes de data/ipp/index.qmd.
#
# Une ligne de _chiffres_cles.csv = un indicateur ; ajouter une ligne suffit.
#   section, rang   sections et indicateurs dans l'ordre du fichier ; rang 1 : mis en
#                   avant ; 2 : ligne normale ; 3 : replié sous « Autres indicateurs »
#   cle             identifiant de data/_themes_cles.csv : la ligne est celle des pages
#                   thèmes, réel (IPCH) en gros et nominal dessous (code/theme_cles.R) ;
#                   les colonnes suivantes ne servent alors pas, sauf fichier (date)
#   fichier, serie  data/_series/<fichier>.csv et sa colonne (export local par
#                   data/_theme_series.R : la CI n'a pas les parquets)
#   freq            M mensuel, T trimestriel, A annuel
#   affiche         niveau : la série elle-même ; evol : évolution depuis la période
#                   précédente (%) ; ga : évolution sur un an (%) ; palier : niveau
#                   qui change par à-coups (Smic), « avant » = montant antérieur
#   ecart           évolutions affichées en % (niveaux), pt (taux) ou abs (même unité)
#   unite, dec      unité et nombre de décimales ; facteur : multiplicateur
#   reel            1 : évolution sur 10 ans donnée aussi hors inflation (IPCH) ;
#                   ipch : volume de l'Insee, évolution sur 10 ans refaite avec l'IPCH
#                   au lieu du déflateur de la consommation
#   page            page de données du site, sans .html
#
#   source(here::here("data", "insee", "_chiffres_cles.R"))
#   cc_sections()          # dans un chunk output: asis

cc_dir <- here::here("data", "insee")
# Pages thèmes citées sous le titre de chaque section.
cc_themes <- list(
  "Salaires"                    = c("Salaires" = "salaires", "Pouvoir d'achat du salaire" = "pouvoir-achat"),
  "Prix"                        = c("Inflation" = "inflation-france", "IPC ou IPCH ?" = "IPC-ou-IPCH"),
  "Pouvoir d'achat des ménages" = c("Pouvoir d'achat" = "pouvoir-achat", "Niveau de vie" = "niveau-de-vie", "Épargne" = "epargne"),
  "Pauvreté, inégalités, patrimoine" = c("Pauvreté" = "pauvrete", "Inégalités" = "inegalites", "Patrimoine" = "patrimoine"),
  "Emploi et chômage"           = c("Emploi" = "emploi", "Chômage" = "chomage"),
  "Logement"                    = c("Immobilier" = "immobilier", "Loyers" = "loyers"),
  "Croissance et activité"      = c("Conjoncture" = "conjoncture", "Macroéconomie" = "macro-france", "Industrie" = "industrie"),
  "Entreprises"                 = c("Industrie" = "industrie"),
  "Finances publiques"          = c("Finances publiques" = "finances-publiques", "Dette" = "dette-publique"),
  "Commerce extérieur"          = c("Macroéconomie" = "macro-france"),
  "Population"                  = c("Démographie" = "demographie"))
# Années prévues et non observées, laissées de côté (à mettre à jour avec la série).
cc_prevision <- list("pouvoir-achat-hors-propriete" = 2026)

# Formats ----------------------------------------------------------------------
cc_mois <- c("janv.", "févr.", "mars", "avr.", "mai", "juin", "juil.", "août", "sept.", "oct.", "nov.", "déc.")
cc_quand <- function(d, freq) switch(freq,
  M = paste(cc_mois[lubridate::month(d)], lubridate::year(d)),
  T = paste0("T", lubridate::quarter(d), "\u00a0", lubridate::year(d)),
  as.character(lubridate::year(d)))
cc_nb <- function(x, dec) paste0(if (round(x, dec) < 0) "\u2212" else "",
  formatC(abs(x), format = "f", digits = dec, big.mark = "\u202f", decimal.mark = ","))
cc_val <- function(x, dec, unite) {
  if (unite == "ans" && abs(round(x, dec)) < 2) unite <- "an"
  paste0(cc_nb(x, dec), if (nzchar(unite)) paste0(if (unite == "millions") " " else "\u00a0", unite))
}
# Évolution : flèche bleue (hausse), rouge (baisse), « = » si nulle à l'arrondi.
cc_fleche <- function(x, dec, unite) {
  if (is.na(x)) return("<span class='cc-nd'>–</span>")
  if (round(x, dec) == 0) return("<span class='cc-eg'>=</span>")
  sprintf("<span class='%s'><span class='cc-f' aria-hidden='true'>%s</span><span class='visually-hidden'>%s de</span> %s</span>",
          if (x > 0) "cc-h" else "cc-b", if (x > 0) "▲" else "▼", if (x > 0) "hausse" else "baisse",
          cc_val(abs(x), dec, unite))
}
cc_ech <- function(x) htmltools::htmlEscape(x, attribute = TRUE)

# Séries -----------------------------------------------------------------------
cc_lues <- new.env()
cc_lire <- function(f) { if (is.null(cc_lues[[f]])) cc_lues[[f]] <- theme_series(f); cc_lues[[f]] }
cc_serie <- function(f, col) {
  d <- cc_lire(f)
  if (is.null(d) || !col %in% names(d)) { warning("chiffres clés : ", f, "/", col, " absent"); return(NULL) }
  d <- tibble::tibble(date = d$date, v = d[[col]])
  d <- d[!is.na(d$v), ]
  if (nrow(d)) dplyr::arrange(d, date) else NULL
}
# Valeur exactement n années avant la date d (NA si la série ne remonte pas si loin).
cc_il_y_a <- function(s, d, n) s$v[match(lubridate::`%m-%`(d, lubridate::years(n)), s$date)]
# IPCH moyen sur la période (mois, trimestre, année) qui commence en d ; pour un
# mois pas encore publié, le dernier connu.
cc_ipch <- function(d, freq) {
  p <- cc_serie("insee-ipc", "ipch")
  fin <- lubridate::`%m+%`(d, months(c(M = 1, T = 3, A = 12)[[freq]]))
  x <- p$v[p$date >= d & p$date < fin]
  if (length(x)) mean(x) else if (d > max(p$date)) tail(p$v, 1) else NA_real_
}

# Mini-courbe depuis 2000 (SVG, ~1 Ko), avec minimum et maximum en infobulle.
cc_courbe <- function(s, freq, dec, unite, w = 120, h = 28, debut = as.Date("2000-01-01")) {
  s <- s[s$date >= debut, ]
  if (nrow(s) < 3) return("")
  r <- range(s$v); if (diff(r) == 0) r <- r + c(-1, 1)
  X <- 2 + as.numeric(s$date - debut) / as.numeric(Sys.Date() - debut) * (w - 6)
  ord <- function(v) h - 3 - (v - r[1]) / diff(r) * (h - 6)
  Y <- ord(s$v); n <- length(X)
  zero <- if (r[1] < 0 && r[2] > 0) sprintf("<path d='M0 %.1fH%d' stroke='#b8c0c8' stroke-width='1' stroke-dasharray='2 2'/>", ord(0), w) else ""
  i <- which.min(s$v); j <- which.max(s$v)
  bulle <- sprintf("Depuis %s : minimum %s (%s), maximum %s (%s)", lubridate::year(s$date[1]),
                   cc_val(s$v[i], dec, unite), cc_quand(s$date[i], freq), cc_val(s$v[j], dec, unite), cc_quand(s$date[j], freq))
  sprintf("<svg width='%d' height='%d' viewBox='0 0 %d %d' role='img'><title>%s</title>%s<path d='M%s' fill='none' stroke='#003399' stroke-width='1.4' stroke-linejoin='round'/><circle cx='%.1f' cy='%.1f' r='2.3' fill='#003399'/></svg>",
          w, h, w, h, cc_ech(bulle), zero, paste(sprintf("%.1f %.1f", X, Y), collapse = "L"), X[n], Y[n])
}

# Indicateurs --------------------------------------------------------------------
cc_calcul <- function(l) {
  s <- cc_serie(l$fichier, l$serie)
  if (is.null(s)) return(NULL)
  s <- s[!lubridate::year(s$date) %in% cc_prevision[[l$fichier]], ]
  s$v <- s$v * l$facteur
  pas <- c(M = 12, T = 4, A = 1)[[l$freq]]
  # a : série affichée (niveau, évolution sur une période ou sur un an)
  a <- switch(l$affiche,
    evol = dplyr::mutate(s, v = 100 * (v / dplyr::lag(v) - 1)),
    ga   = dplyr::mutate(s, v = 100 * (v / dplyr::lag(v, pas) - 1)), s)
  a <- a[!is.na(a$v), ]
  n <- nrow(a); d <- a$date[n]; x <- a$v[n]
  k <- if (l$affiche == "palier") tail(which(round(a$v, 2) != round(x, 2)), 1) else n - 1
  niv <- function(m) { v <- cc_il_y_a(s, d, m); s$v[nrow(s)] / v - 1 }
  # Sur un an : pour une série déjà en évolution sur un an, écart en points.
  an <- if (l$affiche == "ga") c(x - cc_il_y_a(a, d, 1), 2) else
        if (l$ecart == "%") c(100 * niv(1), 1) else c(x - cc_il_y_a(a, d, 1), if (l$ecart == "pt") 2 else 3)
  # Sur 10 ans : évolution cumulée pour les prix et les volumes.
  dix <- if (l$ecart == "%") c(100 * niv(10), 1) else c(x - cc_il_y_a(a, d, 10), if (l$ecart == "pt") 2 else 3)
  reel <- if (l$reel %in% 1) 100 * ((1 + niv(10)) * cc_ipch(lubridate::`%m-%`(d, lubridate::years(10)), l$freq) / cc_ipch(d, l$freq) - 1) else NA_real_
  # Prix du trimestre d'après les évolutions trimestrielles publiées du déflateur.
  if (l$reel %in% "ipch") {
    p <- cc_serie("pouvoir-achat", "prix"); d0 <- lubridate::`%m-%`(d, lubridate::years(10))
    reel <- 100 * ((1 + niv(10)) * prod(1 + p$v[p$date > d0 & p$date <= d] / 100) * cc_ipch(d0, "T") / cc_ipch(d, "T") - 1)
  }
  txt <- function(e) if (e[2] == 3) cc_fleche(e[1], l$dec, l$unite) else cc_fleche(e[1], 1, c("%", "pt")[e[2]])
  # Série sans nouvelle publication depuis longtemps : signalée dans le tableau.
  vieux <- as.numeric(Sys.Date() - d) > c(M = 190, T = 310, A = 1400)[[l$freq]]
  list(val = cc_val(x, l$dec, l$unite), quand = cc_quand(d, l$freq), vieux = vieux,
       avant = if (length(k) && k > 0) cc_val(a$v[k], l$dec, l$unite) else "–",
       avant_quand = if (length(k) && k > 0) paste0(if (l$affiche == "palier") "jusqu'en ", cc_quand(a$date[k], l$freq)) else "",
       an = txt(an),
       # Série de moins de dix ans : évolution depuis son début.
       dix = if (is.na(dix[1]) && l$ecart == "%") paste0(txt(c(100 * (s$v[nrow(s)] / s$v[1] - 1), 1)),
                "<span class='cc-s'>depuis ", lubridate::year(s$date[1]), "</span>") else txt(dix),
       reel = if (is.na(reel)) "" else sprintf("<span class='cc-s'>%s : %s%s</span>",
         if (l$reel == "ipch") "avec l'IPCH" else "hors inflation",
         if (round(reel, 1) > 0) "+" else "", cc_val(reel, 1, "%")),
       courbe = cc_courbe(if (l$affiche == "evol") s else a, l$freq,
                          if (l$affiche == "evol") 1 else l$dec, if (l$affiche == "evol") "" else l$unite))
}

cc_ligne <- function(l) {
  if (nzchar(l$cle)) {   # ligne des pages thèmes ; liens relatifs à data/
    r <- cc_tc$tc_ligne(l$cle, cc_tc$cat, "FR", NULL, reel = TRUE)
    return(if (is.null(r)) "" else gsub("href='", "href='../", r$html, fixed = TRUE))
  }
  r <- cc_calcul(l)
  if (is.null(r)) return("")
  sprintf(paste0("<tr><td class='cc-i' aria-hidden='true'>%s</td><th scope='row'><a href='%s.html'>%s</a><span class='cc-s'>%s</span></th>",
                 "<td class='cc-n'><b>%s</b>%s<span class='cc-s'>%s</span></td><td class='cc-n cc-av'>%s<span class='cc-s'>%s</span></td>",
                 "<td class='cc-c'>%s</td><td class='cc-c'>%s%s</td><td class='cc-g'>%s</td></tr>"),
          l$icone, l$page, cc_ech(l$nom), cc_ech(l$precision), r$val,
          if (r$vieux) "<sup title='Pas de nouvelle valeur depuis longtemps'>\u26a0\ufe0e</sup>" else "",
          r$quand, r$avant, r$avant_quand, r$an, r$dix, r$reel, r$courbe)
}

cc_style <- "<style>
.cc-l { font-size: .85rem; color: #5f6b76; margin: -.3rem 0 .4rem; }
.cc { width: 100%; table-layout: fixed; border-collapse: collapse; font-size: .9rem; margin: 0 0 1.6rem; font-variant-numeric: tabular-nums; }
.cc thead th { font-size: .8rem; font-weight: 600; color: #5f6b76; padding: .3rem; border-bottom: 2px solid #d5dbe1; vertical-align: bottom; }
.cc td, .cc tbody th { padding: .35rem .3rem; border-bottom: 1px solid #e9ecef; vertical-align: middle; line-height: 1.25; }
.cc tbody tr:hover { background: #f7f9fb; }
.cc tbody th { font-weight: 600; text-align: left; }
.cc tbody th a { color: inherit; text-decoration: none; }
.cc tbody th a:hover, .cc tbody th a:focus-visible { text-decoration: underline; }
.cc-i { width: 2.4rem; font-size: 1.3rem; text-align: center; }
.cc .cc-n { width: 15%; text-align: right; white-space: nowrap; } .cc .cc-c { width: 14%; text-align: center; }
.cc td.cc-n b { font-size: 1.08em; } .cc-av { color: #5f6b76; }
.cc .cc-g { width: 130px; text-align: center; } .cc-g svg { vertical-align: middle; max-width: 100%; }
.cc-s { display: block; font-size: .78rem; font-weight: 400; color: #6c757d; }
.cc-h, .cc-b { font-weight: 600; white-space: nowrap; } .cc-h { color: #003399; } .cc-b { color: #C0392B; }
.cc-f { font-size: .75em; } .cc-eg { color: #6c757d; } .cc-nd { color: #adb5bd; } .cc sup { color: #C77700; }
.cc-note { font-size: .8rem; color: #5f6b76; line-height: 1.45; }
/* Version compacte selon la largeur du tableau et non de l'écran : le sommaire
   latéral le rétrécit sur tablette. */
.cc-w { container-type: inline-size; }
@container (max-width: 750px) {
  .cc { font-size: .84rem; } .cc .cc-av, .cc .cc-i { display: none; } .cc thead th.cc-n, .cc thead th.cc-c { white-space: normal; }
  .cc .cc-n { width: 23%; } .cc .cc-c { width: 20%; } .cc .cc-g { width: 74px; }
}
/* Rang 1 : fond et filet ; rang 3 : replié. */
.cc tbody tr.cc-1 { background: #f1f5fc; } .cc tbody tr.cc-1:hover { background: #e8eefa; }
.cc tr.cc-1 > :first-child { box-shadow: inset 3px 0 #003399; }
.cc tr.cc-1 th a { font-size: 1.08em; font-weight: 700; } .cc tr.cc-1 td.cc-n b { font-size: 1.3em; }
.cc-d { margin: -1.1rem 0 1.6rem; } .cc-d summary { font-size: .85rem; color: #5f6b76; cursor: pointer; margin-bottom: .4rem; }
@container (min-width: 750.1px) { .cc .cc-n { width: 14%; } .cc .cc-c { width: 12%; } }
@container (max-width: 750px) { .cc tr.cc-1 th { box-shadow: inset 3px 0 #003399; padding-left: .6rem; } }
@container (max-width: 500px) { .cc .cc-g { display: none; } .cc .cc-n { width: 26%; } .cc .cc-c { width: 22%; } .cc td.cc-n b { white-space: normal; } .cc tbody th { hyphens: auto; } }
</style>"

# Une section « ### » par thème du CSV, dans l'ordre du fichier.
cc_tc <- new.env(parent = globalenv())   # fonctions de code/theme_cles.R, chargées au besoin
cc_tableau <- function(d) {
  lignes <- vapply(seq_len(nrow(d)), function(i) cc_ligne(as.list(d[i, ])), "")
  lignes <- ifelse(d$rang == 1, sub("<tr>", "<tr class='cc-1'>", lignes, fixed = TRUE), lignes)
  paste0("<div class='cc-w'><table class='cc cc-reel' data-quarto-disable-processing='true'><thead><tr><th class='cc-i'></th><th scope='col'>Indicateur</th><th class='cc-n' scope='col'>Dernier chiffre</th>",
         "<th class='cc-n cc-av' scope='col'>Avant</th><th class='cc-c' scope='col'>Sur un an</th><th class='cc-c' scope='col'>Sur 10 ans</th><th class='cc-g' scope='col'>Depuis 2000</th></tr></thead><tbody>\n",
         paste(lignes, collapse = "\n"), "\n</tbody></table></div>")
}
cc_sections <- function() {
  t <- readr::read_csv(file.path(cc_dir, "_chiffres_cles.csv"), show_col_types = FALSE, na = character(),
                       col_types = readr::cols(rang = "i", dec = "i", facteur = "d", .default = "c"))
  opt <- options(tc.lang = "fr"); on.exit(options(opt))
  sys.source(here::here("code", "theme_cles.R"), envir = cc_tc)
  cc_tc$cat <- readr::read_csv(here::here("data", "_themes_cles.csv"), show_col_types = FALSE, na = character(),
                               col_types = readr::cols(dec = "i", facteur = "d", .default = "c"))
  brut <- function(...) cat("```{=html}\n", ..., "\n```\n\n", sep = "")
  brut(cc_style, "\n", cc_tc$tc_style_reel)
  for (sec in unique(t$section)) {
    d <- t[t$section == sec, ]
    id <- gsub("[^a-z]+", "-", tolower(chartr("éèêàâôîûçÉ", "eeeaaoiucE", sec)))
    cat("### ", sec, " {#cles-", id, "}\n\n", sep = "")
    th <- cc_themes[[sec]]
    reste <- d[d$rang == 3, ]
    brut(if (length(th)) sprintf("<p class='cc-l'>En détail : %s</p>\n", paste(sprintf("<a href='../%s.html'>%s</a>", th, names(th)), collapse = " · ")),
         if (sum(nzchar(d$cle)) > 1) "<p class='cc-l'><b>En gros : évolution réelle</b>, corrigée des prix (IPCH). En dessous : évolution nominale.</p>\n",
         cc_tableau(d[d$rang < 3, ]),
         if (nrow(reste)) paste0("\n<details class='cc-d'><summary>Autres indicateurs : ", paste(cc_ech(reste$nom), collapse = ", "), "</summary>\n", cc_tableau(reste), "\n</details>"))
  }
  m <- utils::read.csv(here::here("data", "_series", "_meta.csv"), colClasses = "character")
  maj <- max(as.Date(m$updated[m$name %in% t$fichier]), na.rm = TRUE)
  brut("<p class='cc-note'>Cliquer sur un indicateur ouvre sa page de données. ",
       "<b>Sur un an</b> et <b>sur 10 ans</b> : évolution en % pour les montants, les volumes et les effectifs, en points (pt) pour les taux, dans l'unité de l'indicateur pour les indices de climat, les soldes et les durées. ",
       "Pour les indicateurs « sur un an » (prix, salaire par tête, loyers), la colonne « sur un an » compare le rythme actuel à celui d'il y a un an, et « sur 10 ans » donne la hausse cumulée. ",
       "La flèche indique le sens de l'évolution, pas si elle est favorable. ",
       "<b>Réel</b> : corrigé de l'indice harmonisé (IPCH) plutôt que de l'IPC ; pourquoi : <a href='../IPC-ou-IPCH.html'>IPC ou IPCH ?</a> ",
       "<b>Salaire à poste donné</b> : salaire net « à structure constante » ; l'Insee ne l'a pas publié pour le privé en 2022 et en 2024, ni pour l'État depuis 2021 ; les années manquantes sont estimées, et la dernière année montrée pour le privé est la dernière publiée. ",
       "<b>Pouvoir d'achat hors revenus du patrimoine</b> : hors intérêts, dividendes et assurance-vie, nets des intérêts versés ; calculs de l'auteur d'après les comptes nationaux. ",
       "<b>Avec l'IPCH</b> : même revenu, déflaté par l'IPCH au lieu du déflateur de la consommation. ",
       "Niveau de vie médian : série raccordée aux changements de méthode de l'Insee (2010, 2012, 2020), donc comparable dans le temps ; les montants d'avant 2020 diffèrent un peu de ceux publiés à l'époque. ",
       "Sources : Insee, DGAFP, Eurostat, calculs de l'auteur ; données mises à jour le ", format(maj, "%d/%m/%Y"), ".</p>")
}
