# Tableau « Chiffres clés » / « Key figures » d'une page thème (data/<thème>.qmd),
# sur le modèle de data/insee/index.qmd : dernière valeur, valeur précédente,
# évolution sur un an et sur dix ans (ou depuis 2017), mini-courbe depuis 2000.
#
#   source(here::here("code", "theme_cles.R"))
#   theme_cles("chomage")          # dans un chunk output: asis
#
# Langue : celle de la page (lang: fr / en). Trois fichiers :
#   data/_themes_cles.csv        une ligne par indicateur :
#     id, zones     identifiant, et pays disponibles (FR DE IT ES GR PL EA EU US GB JP CN CH OC MO)
#     fr, en        nom ; fr2, en2 : précision affichée dessous
#     src, def      où trouver la série (cf. data/_theme_cles_series.R)
#     freq          J quotidien ou hebdomadaire, M, T, S, A
#     affiche       niveau : la série elle-même ; evol : évolution depuis la période
#                   précédente (%) ; ga : évolution sur un an (%) ; palier : niveau qui
#                   change par à-coups (Smic, taux directeurs), « avant » = montant antérieur
#     ecart         évolutions en % (niveaux), pt (taux) ou abs (même unité)
#     unite, dec, facteur   unité, décimales, multiplicateur
#     reel          1 : évolution longue donnée aussi hors inflation (IPCH, France)
#     page          page de données, sans .html
#   data/_themes_cles_pages.csv  une ligne par thème : theme ; zone (pays de la page,
#     sous-entendu dans les intitulés) ; base (vide, ou date de départ des pages
#     « depuis 2017 ») ; cles : identifiants dans l'ordre, id@PAYS s'il y a plusieurs pays
#   data/_series/                séries, exportées en local par data/_theme_series.R
#
# Ajouter un indicateur : une ligne dans _themes_cles.csv, puis
#   cd ~/github/website/data; Rscript --vanilla _theme_series.R cles

tc_racine <- if (file.exists(here::here("data", "_themes_cles.csv"))) here::here() else path.expand("~/github/website")
tc_style <- (function() {   # même feuille de style que la page Insee
  e <- new.env(parent = globalenv())
  sys.source(file.path(tc_racine, "data", "insee", "_chiffres_cles.R"), envir = e)
  # Intitulés plus longs ici (pays, précisions) : colonnes de chiffres un peu plus étroites.
  paste0(e$cc_style, "\n<style>\n.cc .cc-n .cc-s { white-space: normal; }\n",
         "@container (min-width: 750.1px) { .cc .cc-n { width: 14%; } .cc .cc-c { width: 12%; } }\n",
         "@container (min-width: 500.1px) and (max-width: 750px) { .cc .cc-n { width: 20%; } .cc .cc-c { width: 16%; } }\n</style>")
})()
tc_zones <- list(
  FR = c("🇫🇷", "France", "France"), DE = c("🇩🇪", "Allemagne", "Germany"), IT = c("🇮🇹", "Italie", "Italy"),
  ES = c("🇪🇸", "Espagne", "Spain"), GR = c("🇬🇷", "Grèce", "Greece"), PL = c("🇵🇱", "Pologne", "Poland"),
  EA = c("🇪🇺", "zone euro", "euro area"), EU = c("🇪🇺", "Union européenne", "European Union"),
  US = c("🇺🇸", "États-Unis", "United States"), GB = c("🇬🇧", "Royaume-Uni", "United Kingdom"),
  JP = c("🇯🇵", "Japon", "Japan"), CN = c("🇨🇳", "Chine", "China"), CH = c("🇨🇭", "Suisse", "Switzerland"),
  OC = c("🌐", "OCDE", "OECD"))

# Langue = `lang:` de la page, lu comme dans ig_d() (_rinit.R) : rmarkdown::metadata$lang
# est toujours vide sous Quarto. Page sans `lang:` -> anglais. Option tc.lang : pour les essais.
tc_langue <- (function() {
  q <- Sys.getenv("QUARTO_EXECUTE_INFO")
  if (!nzchar(q) || !file.exists(q)) return(if (grepl("^fr", Sys.getlocale("LC_TIME"))) "fr" else "en")
  l <- tryCatch(jsonlite::fromJSON(q, simplifyVector = FALSE)$format$metadata$lang, error = function(e) NULL)
  if (length(l) == 1 && grepl("^fr", l)) "fr" else "en"
})()
tc_fr <- function() getOption("tc.lang", tc_langue) == "fr"
tc_tr <- function(fr, en) if (tc_fr()) fr else en
tc_ech <- function(x) htmltools::htmlEscape(x, attribute = TRUE)

# Formats ----------------------------------------------------------------------
tc_mois <- c("janv.", "févr.", "mars", "avr.", "mai", "juin", "juil.", "août", "sept.", "oct.", "nov.", "déc.")
tc_quand <- function(d, freq) {
  m <- tc_tr(tc_mois, month.abb)[lubridate::month(d)]; a <- lubridate::year(d); j <- lubridate::day(d)
  switch(freq, J = paste(if (tc_fr() && j == 1) "1er" else j, m, a), M = paste(m, a),
         T = paste0(tc_tr("T", "Q"), lubridate::quarter(d), "\u00a0", a),
         S = paste0(tc_tr("S", "H"), lubridate::semester(d), "\u00a0", a), as.character(a))
}
tc_nb <- function(x, dec) formatC(abs(x), format = "f", digits = dec, big.mark = tc_tr("\u202f", ","), decimal.mark = tc_tr(",", "."))
tc_val <- function(x, dec, unite) {
  n <- tc_nb(x, dec); s <- if (round(x, dec) < 0) "\u2212" else ""
  if (!nzchar(unite)) return(paste0(s, n))
  if (tc_fr()) {
    if (unite == "ans" && abs(round(x, dec)) < 2) unite <- "an"
    if (unite == "$tn") return(paste0(s, tc_nb(1000 * x, 0), "\u00a0Md$"))
    return(paste0(s, n, if (unite == "millions") " " else "\u00a0", unite))
  }
  paste0(s, switch(unite, "%" = paste0(n, "%"), "pt" = paste0(n, "\u00a0pp"), "pb" = paste0(n, "\u00a0bp"),
    "Md€" = paste0("€", n, "bn"), "$tn" = paste0("$", n, "tn"), "€" = , "$" = , "£" = , "¥" = paste0(unite, n),
    "ans" = paste0(n, "\u00a0", if (abs(round(x, dec)) == 1) "year" else "years"),
    "millions" = paste(n, "million"), paste0(n, "\u00a0", unite)))
}
# Évolution : flèche bleue (hausse), rouge (baisse), « = » si nulle à l'arrondi.
tc_fleche <- function(x, dec, unite) {
  if (is.na(x)) return("<span class='cc-nd'>–</span>")
  if (round(x, dec) == 0) return("<span class='cc-eg'>=</span>")
  if (unite == "%" && abs(x) >= 1000) dec <- 0
  sprintf("<span class='%s'><span class='cc-f' aria-hidden='true'>%s</span><span class='visually-hidden'>%s</span> %s</span>",
          if (x > 0) "cc-h" else "cc-b", if (x > 0) "▲" else "▼",
          if (x > 0) tc_tr("hausse de", "up") else tc_tr("baisse de", "down"), tc_val(abs(x), dec, unite))
}

# Séries -----------------------------------------------------------------------
# Lecture directe, sans theme_series() : celle-ci note les séries lues pour dater
# le graphique interactif suivant (hover_lines()).
tc_lues <- new.env()
tc_lire <- function(f) {
  if (is.null(tc_lues[[f]])) {
    p <- file.path(tc_racine, "data", "_series", paste0(f, ".csv"))
    if (!file.exists(p)) return(NULL)
    tc_lues[[f]] <- readr::read_csv(p, show_col_types = FALSE,
      col_types = readr::cols(date = readr::col_date(), .default = readr::col_double()))
  }
  tc_lues[[f]]
}
tc_serie <- function(f, col) {
  d <- tc_lire(f)
  if (is.null(d) || !col %in% names(d)) { warning("chiffres clés : ", f, "/", col, " absent"); return(NULL) }
  d <- tibble::tibble(date = d$date, v = d[[col]])
  d <- dplyr::arrange(d[!is.na(d$v), ], date)
  if (nrow(d) > 1) d else NULL
}
tc_moins <- function(d, n) lubridate::`%m-%`(d, lubridate::years(n))
# Valeur à la date d : exacte (mois, trimestre, année) ; dernier jour coté, à dix
# jours près ; taux en vigueur pour un palier. NA si la série ne remonte pas si loin.
tc_a <- function(s, d, freq, palier = FALSE) {
  if (freq != "J" && !palier) return(s$v[match(d, s$date)])
  i <- findInterval(as.numeric(d), as.numeric(s$date))
  if (i == 0) return(NA_real_)
  if (!palier && as.numeric(d - s$date[i]) > 10) NA_real_ else s$v[i]
}
# IPCH moyen sur la période commençant en d ; dernier connu pour un mois à venir.
tc_ipch <- function(d, freq) {
  p <- tc_serie("insee-ipc", "ipch")
  x <- p$v[p$date >= d & p$date < lubridate::`%m+%`(d, months(c(M = 1, T = 3, A = 12)[[freq]]))]
  if (length(x)) mean(x) else if (d > max(p$date)) tail(p$v, 1) else NA_real_
}

tc_courbe <- function(s, freq, dec, unite, bulle, palier, w = 120, h = 28, debut = as.Date("2000-01-01")) {
  if (palier) s <- dplyr::bind_rows(tibble::tibble(date = debut, v = tc_a(s, debut, freq, TRUE)),
                                    s[s$date > debut, ], tibble::tibble(date = Sys.Date(), v = tail(s$v, 1)))
  s <- s[s$date >= debut & !is.na(s$v), ]
  if (nrow(s) < 3) return("")
  i <- which.min(s$v); j <- which.max(s$v)
  titre <- if (bulle) sprintf(tc_tr("Depuis %s : minimum %s (%s), maximum %s (%s)", "Since %s: low %s (%s), high %s (%s)"),
      lubridate::year(s$date[1]), tc_val(s$v[i], dec, unite), tc_quand(s$date[i], freq), tc_val(s$v[j], dec, unite), tc_quand(s$date[j], freq)) else
    sprintf(tc_tr("Niveau depuis %s", "Level since %s"), lubridate::year(s$date[1]))
  r <- range(s$v); if (diff(r) == 0) r <- r + c(-1, 1)
  X <- 2 + as.numeric(s$date - debut) / as.numeric(Sys.Date() - debut) * (w - 6)
  ord <- function(v) h - 3 - (v - r[1]) / diff(r) * (h - 6)
  Y <- ord(s$v); n <- length(X)
  trace <- if (palier) paste0(sprintf("%.1f %.1f", X[1], Y[1]), paste(sprintf("H%.1fV%.1f", X[-1], Y[-1]), collapse = "")) else
    paste(sprintf("%.1f %.1f", X, Y), collapse = "L")
  zero <- if (r[1] < 0 && r[2] > 0) sprintf("<path d='M0 %.1fH%d' stroke='#b8c0c8' stroke-width='1' stroke-dasharray='2 2'/>", ord(0), w) else ""
  sprintf("<svg width='%d' height='%d' viewBox='0 0 %d %d' role='img'><title>%s</title>%s<path d='M%s' fill='none' stroke='#003399' stroke-width='1.4' stroke-linejoin='round'/><circle cx='%.1f' cy='%.1f' r='2.3' fill='#003399'/></svg>",
          w, h, w, h, tc_ech(titre), zero, trace, X[n], Y[n])
}

# Indicateurs --------------------------------------------------------------------
tc_calcul <- function(l, fichier, col, base) {
  s <- tc_serie(fichier, col)
  if (is.null(s)) return(NULL)
  s$v <- s$v * l$facteur
  f <- l$freq; palier <- l$affiche == "palier"
  # a : série affichée (niveau, évolution sur une période ou sur un an) ; par date et
  # non par rang, car il manque des mois (CPI américain d'octobre 2025).
  a <- s
  if (l$affiche %in% c("evol", "ga")) {
    d0 <- if (l$affiche == "ga") tc_moins(s$date, 1) else
      lubridate::`%m-%`(s$date, months(c(M = 1, T = 3, S = 6, A = 12)[[f]]))
    a$v <- 100 * (s$v / s$v[match(d0, s$date)] - 1)
    a <- a[!is.na(a$v), ]
  }
  n <- nrow(a); if (!n) return(NULL)
  d <- a$date[n]; x <- a$v[n]
  # Palier quotidien : la dernière date de la série est le dernier relevé, pas un changement.
  chg <- if (palier) which(round(a$v, 4) != round(x, 4)) else integer()
  k <- if (palier) tail(chg, 1) else if (f == "J") {
    i <- findInterval(as.numeric(lubridate::`%m-%`(d, months(1))), as.numeric(a$date)); if (i) i else integer()
  } else n - 1
  d1 <- tc_moins(d, 1)
  dl <- if (is.null(base)) tc_moins(d, 10) else switch(f, A = lubridate::floor_date(base, "year"), S = lubridate::floor_date(base, "halfyear"), base)
  if (dl >= d) dl <- as.Date(NA)
  va <- function(s, q) if (is.na(q)) NA_real_ else tc_a(s, q, f, palier)
  pc <- function(q) 100 * (s$v[nrow(s)] / va(s, q) - 1)
  dif <- function(q) x - va(a, q)
  dec_e <- if (l$ecart == "abs") l$dec else if (l$ecart == "pt" && l$dec == 2) 2 else 1
  u_e <- if (l$ecart == "abs") l$unite else l$ecart
  # Sur un an : pour une série déjà en évolution sur un an, écart en points.
  an <- if (l$affiche == "ga") tc_fleche(dif(d1), 1, "pt") else tc_fleche(if (l$ecart == "%") pc(d1) else dif(d1), dec_e, u_e)
  # Longue période : évolution cumulée pour les prix, les montants et les volumes.
  long <- tc_fleche(if (l$ecart == "%") pc(dl) else dif(dl), dec_e, u_e)
  reel <- if (l$reel == "1" && !is.na(dl)) 100 * ((1 + pc(dl) / 100) * tc_ipch(dl, f) / tc_ipch(d, f) - 1) else NA_real_
  vieux <- as.numeric(Sys.Date() - d) > c(J = 45, M = 190, T = 370, S = 550, A = 1400)[[f]]
  list(val = tc_val(x, l$dec, l$unite), vieux = vieux && !palier,
       quand = if (palier && length(k)) paste(tc_tr("depuis", "since"), tc_quand(a$date[k + 1], f)) else tc_quand(d, f),
       avant = if (length(k) && k > 0) tc_val(a$v[k], l$dec, l$unite) else "–",
       avant_quand = if (length(k) && k > 0 && !palier) tc_quand(a$date[k], f) else "",
       an = an, long = long,
       reel = if (is.na(reel)) "" else sprintf("<span class='cc-s'>%s %s%s</span>", tc_tr("hors inflation :", "after inflation:"),
         if (round(reel, 1) > 0) "+" else "", tc_val(reel, 1, "%")),
       courbe = tc_courbe(if (l$affiche == "evol") s else a, if (f == "J" && !palier) "M" else f, l$dec, l$unite, l$affiche != "evol", palier))
}

# Affichage « réel d'abord » (theme_cles(theme, reel = TRUE), page salaires) : dans chaque
# case, le chiffre corrigé des prix (IPCH) en gros et en couleur, le nominal dessous.
# Indicateurs déflatés, et comment :
#   fin   salaire relevé en fin de trimestre / IPCH du dernier mois du trimestre
#   moy   moyenne de la période / IPCH moyen de la période
#   mois  montant du mois / IPCH du mois ; mois pas encore publié : inflation sur un an
#         du dernier mois connu
#   taux  hausse sur un an (%) corrigée de la hausse de l'IPCH sur un an (moyennes trimestrielles)
tc_deflate <- c(smb = "fin", shboe = "fin", smpt = "moy", salaire_net = "moy", smic = "mois", nego_branches = "taux",
                poste_prive = "moy", poste_etat = "moy", niveau_vie = "moy")
# Années estimées, faute de publication de l'Insee : signalées sous le chiffre.
tc_estime <- list(poste_prive = c(2022, 2024), poste_etat = 2021:2023)

tc_prix <- function(dates, freq, mode) {
  p <- tc_serie("insee-ipc", "ipch")
  if (mode == "mois") {
    m <- seq(max(p$date), max(dates, p$date), by = "month")[-1]
    der <- p$v[nrow(p)] / tc_a(p, tc_moins(max(p$date), 1), "M")
    for (i in seq_along(m)) p <- rbind(p, tibble::tibble(date = m[i], v = tc_a(p, tc_moins(m[i], 1), "M") * der))
    return(p$v[match(dates, p$date)])
  }
  k <- c(T = 3, A = 12)[[freq]]
  vapply(seq_along(dates), function(i) {
    x <- p$v[p$date >= dates[i] & p$date < lubridate::`%m+%`(dates[i], months(k))]
    if (length(x) < k) NA_real_ else if (mode == "fin") x[k] else mean(x)
  }, 0)
}

# Valeurs numériques d'une ligne : dernier chiffre, précédent, un an, longue période.
tc_nombres <- function(s, l, base) {
  a <- s
  if (l$affiche == "ga") { a$v <- 100 * (s$v / s$v[match(tc_moins(s$date, 1), s$date)] - 1); a <- a[!is.na(a$v), ] }
  n <- nrow(a); d <- a$date[n]; dl <- if (is.null(base)) tc_moins(d, 10) else base
  ec <- function(q, points) if (points) a$v[n] - a$v[match(q, a$date)] else 100 * (s$v[nrow(s)] / s$v[match(q, s$date)] - 1)
  list(a = a, x = a$v[n], avant = a$v[n - 1], an = ec(tc_moins(d, 1), l$affiche == "ga" || l$ecart == "pt"), long = ec(dl, l$ecart == "pt"))
}

tc_cases_reel <- function(l, fichier, col, base, r) {
  mode <- tc_deflate[[l$id]]
  s <- tc_serie(fichier, col); s$v <- s$v * l$facteur
  p <- tc_prix(s$date, l$freq, mode); z <- s
  if (mode == "taux") {
    p0 <- tc_prix(tc_moins(s$date, 1), l$freq, "moy"); p1 <- tc_prix(s$date, l$freq, "moy")
    z$v <- 100 * ((1 + s$v / 100) / (p1 / p0) - 1)
  } else z$v <- s$v * p[length(p)] / p
  z <- z[!is.na(z$v), ]
  if (max(z$date) != max(s$date)) return(r)   # prix du dernier trimestre pas encore publiés : nominal
  N <- tc_nombres(s, l, base); R <- tc_nombres(z, l, base)
  signe <- function(x, u) if (is.na(x)) "–" else paste0(if (round(x, 1) > 0) "+" else "", tc_val(x, 1, u))
  sous <- function(x, u) sprintf("<span class='cc-s'>%s %s</span>", tc_tr("nominal :", "nominal:"), signe(x, u))
  gros <- function(x) sprintf("<span class='cc-r %s'>%s</span>", if (round(x, 1) > 0) "cc-h" else if (round(x, 1) < 0) "cc-b" else "cc-eg", signe(x, "%"))
  fl <- function(x, n, u) paste0("<span class='cc-r'>", tc_fleche(x, 1, u), "</span>", if (is.na(x)) "" else sous(n, u))
  taux <- l$unite == "%"
  if (taux) { r$val <- paste0(gros(R$x), sous(N$x, "%")); r$avant <- paste0("<span class='cc-ra'>", signe(R$avant, "%"), "</span>", sous(N$avant, "%")) }
  r$an <- fl(R$an, N$an, if (l$affiche == "ga" || l$ecart == "pt") "pt" else "%")
  r$long <- fl(R$long, N$long, if (l$ecart == "pt") "pt" else "%")
  r$reel <- ""
  r$courbe <- tc_courbe(R$a, l$freq, l$dec, if (taux) l$unite else tc_tr("€ constants", "€"), TRUE, FALSE)
  r$deflate <- TRUE
  est <- function(q) if (grepl("^[0-9]{4}$", q) && as.integer(q) %in% tc_estime[[l$id]]) paste0(q, tc_tr(" (estimé)", " (estimate)")) else q
  r$quand <- est(r$quand); r$avant_quand <- est(r$avant_quand)
  r
}
tc_style_reel <- "<style>
.cc-reel .cc-r { font-size: 1.2rem; font-weight: 700; line-height: 1.2; white-space: nowrap; }
.cc-reel .cc-r .cc-h, .cc-reel .cc-r .cc-b { font-weight: 700; } .cc-reel .cc-ra { font-weight: 600; }
.cc-reel .cc-n .cc-s, .cc-reel .cc-c .cc-s { white-space: nowrap; }
.cc-reel .cc-c .cc-s { font-size: .72rem; }
@container (max-width: 750px) { .cc-reel .cc-r { font-size: 1rem; } .cc-reel .cc-s { font-size: .72rem; } }
@container (max-width: 500px) { .cc-reel .cc-r { font-size: .9rem; } .cc-reel .cc-n .cc-s, .cc-reel .cc-c .cc-s { white-space: normal; } }
</style>"

tc_ligne <- function(cle, cat, zone, base, reel = FALSE) {
  p <- strsplit(cle, "@", fixed = TRUE)[[1]]
  c <- cat[cat$id == p[1], ]
  if (length(p) == 2) c <- c[vapply(strsplit(c$zones, " "), function(z) p[2] %in% z, NA), ]
  if (nrow(c) != 1) { warning("chiffres clés : ", cle, " introuvable ou ambigu dans _themes_cles.csv"); return(NULL) }
  l <- as.list(c); z <- strsplit(l$zones, " ")[[1]]
  pays <- if (length(p) == 2) p[2] else if (length(z) == 1) z else ""
  if (length(z) > 1 && length(p) == 1) { warning("chiffres clés : préciser le pays, ", cle, "@..."); return(NULL) }
  fc <- if (l$src == "serie") strsplit(l$def, "/")[[1]] else
    c(paste0("cles-", l$src, "-", tolower(l$freq)), if (nzchar(pays)) paste0(l$id, ".", pays) else l$id)
  r <- tc_calcul(l, fc[1], fc[2], base)
  if (is.null(r)) return(NULL)
  if (reel && l$id %in% names(tc_deflate)) r <- tc_cases_reel(l, fc[1], fc[2], base, r)
  # Pays précisé (et drapeau) seulement s'il diffère de celui de la page.
  nz <- if (nzchar(pays) && pays != zone) tc_zones[[pays]] else NULL
  nom <- paste0(tc_tr(l$fr, l$en), if (!is.null(nz)) paste0(", ", nz[tc_tr(2, 3)]))
  # Valeur ancienne : signe à côté du chiffre, ou de la date quand la case a deux chiffres.
  alerte <- if (r$vieux) sprintf("<sup title='%s'>\u26a0\ufe0e</sup>", tc_ech(tc_tr("Pas de nouvelle valeur depuis longtemps", "No new value for a long time"))) else ""
  html <- sprintf(paste0("<tr><td class='cc-i' aria-hidden='true'>%s</td><th scope='row'><a href='%s.html'>%s</a><span class='cc-s'>%s</span></th>",
                 "<td class='cc-n'><b>%s</b>%s<span class='cc-s'>%s</span></td><td class='cc-n cc-av'>%s<span class='cc-s'>%s</span></td>",
                 "<td class='cc-c'>%s</td><td class='cc-c'>%s%s</td><td class='cc-g'>%s</td></tr>"),
          if (is.null(nz)) l$icone else nz[1], l$page, tc_ech(nom), tc_ech(tc_tr(l$fr2, l$en2)), r$val,
          if (isTRUE(r$deflate)) "" else alerte, if (isTRUE(r$deflate)) paste0(alerte, r$quand) else r$quand, r$avant, r$avant_quand, r$an, r$long, r$reel, r$courbe)
  list(html = html, fichier = fc[1], source = sub("/.*", "", l$page), evol = l$affiche, freq = l$freq, reel = nzchar(r$reel), deflate = isTRUE(r$deflate),
       poste = l$id %in% names(tc_estime), raccord = l$id %in% c("niveau_vie", "seuil_pauvrete"))
}

tc_sources <- c(insee = "Insee", dares = "Dares", bdf = "Banque de France", ecb = "BCE|ECB", eurostat = "Eurostat", oecd = "OCDE|OECD",
  bis = "BRI|BIS", fred = "FRED", bea = "BEA", investing = "investing.com", ec = "Commission européenne|European Commission", cgedd = "IGEDD",
  ".." = "DGAFP, calculs de l'auteur|DGAFP, author's calculations")   # page = article à la racine du site

# reel = TRUE : réel (IPCH) en gros et nominal dessous, pour les salaires de tc_deflate.
theme_cles <- function(theme, reel = FALSE) {
  lire <- function(f, ...) readr::read_csv(file.path(tc_racine, "data", f), show_col_types = FALSE, na = character(),
                                           col_types = readr::cols(..., .default = "c"))
  cat_ <- lire("_themes_cles.csv", dec = "i", facteur = "d")
  p <- lire("_themes_cles_pages.csv"); p <- p[p$theme == theme, ]
  if (nrow(p) != 1) stop("theme_cles : ", theme, " absent de _themes_cles_pages.csv")
  base <- if (nzchar(p$base)) as.Date(p$base) else NULL
  l <- purrr::compact(lapply(strsplit(trimws(p$cles), " +")[[1]], tc_ligne, cat = cat_, zone = p$zone, base = base, reel = reel))
  if (!length(l)) return(invisible())
  champ <- function(c) vapply(l, function(x) as.character(x[[c]]), "")
  long <- if (is.null(base)) tc_tr("Sur 10 ans", "Over 10 years") else
    if (lubridate::month(base) == 1) tc_tr("Depuis début 2017", "Since early 2017") else tc_tr("Depuis le T2 2017", "Since Q2 2017")
  m <- utils::read.csv(file.path(tc_racine, "data", "_series", "_meta.csv"), colClasses = "character")
  maj <- max(as.Date(m$updated[m$name %in% champ("fichier")]), na.rm = TRUE)
  s <- unique(champ("source")); s <- ifelse(s %in% names(tc_sources), tc_sources[s], s)
  s <- vapply(strsplit(s, "|", fixed = TRUE), function(x) x[min(length(x), tc_tr(1, 2))], "")
  note <- c(tc_tr("Cliquer sur un indicateur ouvre sa page de données.", "Click an indicator to open its data page."),
    tc_tr("Évolutions en % pour les montants, les prix et les volumes, en points (pt) pour les taux, sinon dans l'unité de l'indicateur ; la flèche indique le sens de l'évolution, pas si elle est favorable.",
          "Changes in % for amounts, prices and volumes, in percentage points (pp) for rates, otherwise in the indicator's own unit; the arrow shows the direction of the change, not whether it is good news."),
    if (any(champ("evol") == "ga")) sprintf(tc_tr("Pour les indicateurs « sur un an », la colonne « Sur un an » compare le rythme actuel à celui d'il y a un an, et « %s » donne l'évolution cumulée.",
          "For indicators measured \u201cover one year\u201d, the \u201cOver one year\u201d column compares the current rate with that of a year ago, and \u201c%s\u201d gives the cumulative change."), long),
    if (any(champ("deflate") == "TRUE")) tc_tr("Réel : corrigé de l'indice des prix à la consommation harmonisé (IPCH), du dernier mois du trimestre pour le salaire mensuel de base et le salaire horaire, du mois pour le Smic (mois pas encore publié : inflation sur un an du dernier mois connu), moyen sur la période sinon ; les courbes sont en réel. Un seul chiffre par case : indicateur non déflaté.",
          "Real: adjusted with the French HICP (last month of the quarter for basic wages, same month for the minimum wage, or latest known annual inflation if not yet published, period average otherwise); curves show real values. A single figure per cell: indicator not deflated."),
    if (any(champ("poste") == "TRUE")) tc_tr("Salaire à poste donné : salaire net « à structure constante ». L'Insee ne l'a pas publié pour le privé en 2022 et en 2024, ni pour l'État depuis 2021 ; les années manquantes sont estimées, et la dernière année montrée pour le privé est la dernière publiée.",
          "Pay for a given job: net wage \u201cat constant structure\u201d. Insee did not publish it for the private sector in 2022 and 2024, nor for central government since 2021; missing years are estimated, and the last year shown for the private sector is the last one published."),
    if (any(champ("freq") == "J" & champ("evol") != "palier")) tc_tr("Séries quotidiennes ou hebdomadaires : « Avant » = un mois plus tôt.", "Daily or weekly series: \u201cBefore\u201d = one month earlier."),
    if (any(champ("raccord") == "TRUE")) tc_tr("Niveau de vie médian et seuil de pauvreté : séries raccordées aux changements de méthode de l'Insee (2010, 2012, 2020), donc comparables dans le temps ; les montants d'avant 2020 diffèrent un peu de ceux publiés à l'époque.",
          "Median living standard and poverty line: series spliced at Insee's changes of method (2010, 2012, 2020), hence comparable over time; amounts before 2020 differ slightly from those published at the time."),
    if (any(champ("reel") == "TRUE")) tc_tr("Hors inflation : corrigé de l'indice harmonisé (IPCH).", "After inflation: adjusted with the French HICP."),
    sprintf(tc_tr("Sources : %s ; données mises à jour le %s.", "Sources: %s; data updated on %s."), paste(s, collapse = ", "),
            if (tc_fr()) format(maj, "%d/%m/%Y") else paste(lubridate::day(maj), month.name[lubridate::month(maj)], lubridate::year(maj))))
  cat("```{=html}\n", tc_style, if (reel) paste0("\n", tc_style_reel, "\n<p class='cc-l'>", tc_tr(
        "<b>En gros : évolution réelle</b>, corrigée des prix (IPCH). En dessous : évolution nominale.",
        "<b>Large figures: real change</b>, adjusted for prices (HICP). Below: nominal change."), "</p>"),
      "\n<div class='cc-w'><table class='cc", if (reel) " cc-reel", "' data-quarto-disable-processing='true'><thead><tr><th class='cc-i'></th><th scope='col'>",
      tc_tr("Indicateur", "Indicator"), "</th><th class='cc-n' scope='col'>", tc_tr("Dernier chiffre", "Latest"),
      "</th><th class='cc-n cc-av' scope='col'>", tc_tr("Avant", "Before"), "</th><th class='cc-c' scope='col'>", tc_tr("Sur un an", "Over one year"),
      "</th><th class='cc-c' scope='col'>", long, "</th><th class='cc-g' scope='col'>", tc_tr("Depuis 2000", "Since 2000"), "</th></tr></thead><tbody>\n",
      paste(champ("html"), collapse = "\n"), "\n</tbody></table></div>\n<p class='cc-note'>", paste(note, collapse = " "), "</p>\n```\n\n", sep = "")
}
