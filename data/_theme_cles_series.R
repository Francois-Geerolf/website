# Séries des tableaux « Chiffres clés » des pages thèmes (code/theme_cles.R) :
# lit data/_themes_cles.csv, va chercher chaque série dans les parquets de
# ~/iCloud/website/data et écrit data/_series/cles-<source>-<freq>.csv, une
# colonne <id> ou <id>.<zone> par série, depuis 1999. Appelé par
# _theme_series.R (export(), src) ; seul :
#
#   cd ~/github/website/data; Rscript --vanilla _theme_series.R cles
#
# Colonne « src » du CSV, et forme de « def » pour chacune ({z} = code du pays) :
#   serie      <fichier>/<colonne> de data/_series/ : déjà exportée, rien à faire ici
#   ecb        <parquet>/<KEY>|<KEY de repli>
#   bdf        <parquet>/<variable>   (« +n » à la fin : cumul sur n périodes)
#   eurostat   <parquet>?dim=code;dim=code
#   oecd       <parquet>?DIM=code&DIM=code
#   bis        <parquet>/<Series>
#   fred       <parquet>/<variable>   (« moy » à la fin : moyenne par mois)
#   investing  <parquet>/<nom>  ou  <parquet>/<nom> - <nom>
#   bea, dares <élément de cc_sources>/<colonne> : séries construites par
#              data/<source>/_chiffres_cles.R (page de la source), réutilisées telles quelles
#   derive     nom d'une fonction de cles_derive ci-dessous
# Une série absente est signalée et laissée vide ; les autres sont écrites.

# Codes des zones dans chaque source ; plusieurs codes : le plus à jour.
cles_zones <- list(
  eurostat  = list(EA = c("EA21", "EA20", "EA"), EU = "EU27_2020", GR = "EL", GB = "UK"),
  oecd      = list(EA = c("EA20", "EA21", "EA"), EU = c("EU27_2020", "EU"), FR = "FRA", DE = "DEU", IT = "ITA", ES = "ESP",
                   GR = "GRC", PL = "POL", US = "USA", GB = "GBR", JP = "JPN", CN = "CHN", OC = "OECD"),
  bis       = list(EA = "XM", MO = "XW"),
  ecb       = list(EA = "U2"),
  investing = list(FR = "France", DE = "Germany", IT = "Italy", ES = "Spain", GR = "Greece", PL = "Poland",
                   US = "U.S.", GB = "U.K.", JP = "Japan", CN = "China"))
cles_code <- function(source, z) { c <- cles_zones[[source]][[z]]; if (is.null(c)) z else c }

cles_debut <- as.Date("1999-01-01")
# Période SDMX (2026, 2026-Q3, 2026Q3, 2026-10, 2026M10, 2026-S1, 2026S1, jour) -> premier jour.
cles_date <- function(x) {
  x <- as.character(x); a <- substr(x, 1, 4); r <- sub("^-", "", substring(x, 5))
  n <- suppressWarnings(as.integer(sub("^[A-Z]", "", r)))
  n[grepl("^W", r)] <- NA
  m <- ifelse(r == "", 1L, ifelse(grepl("^Q", r), 3L * n - 2L, ifelse(grepl("^[SH]", r), 6L * n - 5L, n)))
  out <- as.Date(ifelse(nchar(x) == 10, x, ifelse(is.na(m), NA, sprintf("%s-%02d-01", a, m))))
  w <- grepl("W", x)   # semaine -> vendredi
  if (any(w)) { j <- as.Date(paste0(a[w], "-01-04"))
    out[w] <- j - (as.integer(format(j, "%u")) - 1L) + 7L * (as.integer(sub(".*W", "", x[w])) - 1L) + 4L }
  out
}
cles_periode <- function(d, freq) if (freq == "J") as.Date(d) else
  lubridate::floor_date(as.Date(d), c(M = "month", T = "quarter", S = "halfyear", A = "year")[[freq]])
cles_cumul <- function(d, n, freq) {   # trou -> NA
  d <- tidyr::complete(d, date = seq(min(date), max(date), by = c(M = "month", T = "quarter")[[freq]]))
  d$v <- as.numeric(stats::filter(d$v, rep(1, n), sides = 1)); d[!is.na(d$v), ]
}

# Lecteurs : (def, zone, freq) -> tibble(date, v) ---------------------------------
cles_vus <- character()   # parquets lus, pour la date de mise à jour
cles_pq <- function(source, f) {
  p <- file.path(source, paste0(f, ".parquet"))
  cles_vus <<- union(cles_vus, p)
  arrow::open_dataset(file.path(src, p))
}
cles_couper <- function(def) c(sub("/.*", "", def), sub("^[^/]*/", "", def))
cles_dims <- function(d, txt, sep) {
  for (f in strsplit(strsplit(txt, sep, fixed = TRUE)[[1]], "=", fixed = TRUE)) d <- filter(d, .data[[f[1]]] == !!f[2])
  d
}
cles_par_zone <- function(d, codes) {   # plusieurs codes pour une zone : le plus à jour
  if (!nrow(d)) return(NULL)
  fin <- vapply(codes, function(c) { x <- d$date[d$z == c]; if (length(x)) as.numeric(max(x)) else -Inf }, 0)
  d[d$z == codes[which.max(fin)], c("date", "v")]
}
cles_env <- new.env()
cles_source <- function(s) {   # cc_sources de data/<s>/_chiffres_cles.R (bea, dares)
  if (is.null(cles_env[[s]])) {
    e <- new.env(parent = globalenv())
    sys.source(file.path(src, s, "_chiffres_cles.R"), envir = e)
    cles_env[[s]] <- e
  }
  cles_env[[s]]
}
cles_lecteurs <- list(
  ecb = function(def, z, freq) {
    p <- cles_couper(def); k <- strsplit(p[2], "|", fixed = TRUE)[[1]]
    cles_pq("ecb", p[1]) |> filter(KEY %in% k) |> select(KEY, TIME_PERIOD, OBS_VALUE) |> collect() |>
      transmute(k = match(KEY, !!k), date = cles_date(TIME_PERIOD), v = as.numeric(OBS_VALUE)) |>
      filter(!is.na(v)) |> arrange(k) |> distinct(date, .keep_all = TRUE)
  },
  bdf = function(def, z, freq) {
    p <- cles_couper(def); n <- if (grepl("\\+\\d+$", p[2])) as.integer(sub(".*\\+", "", p[2])) else NA
    k <- sub("\\+\\d+$", "", p[2])
    d <- cles_pq("bdf", p[1]) |> filter(variable == k) |> select(date, value) |> collect() |>
      transmute(date = cles_periode(date, freq), v = value) |> filter(!is.na(v)) |> distinct(date, .keep_all = TRUE)
    if (is.na(n)) d else cles_cumul(d, n, freq)
  },
  eurostat = function(def, z, freq) {
    p <- strsplit(def, "?", fixed = TRUE)[[1]]; codes <- cles_code("eurostat", z)
    cles_pq("eurostat", p[1]) |> cles_dims(p[2], ";") |> filter(geo %in% codes, !is.na(values)) |>
      select(geo, time, values) |> collect() |>
      transmute(z = as.character(geo), date = cles_date(time), v = values) |> cles_par_zone(codes)
  },
  oecd = function(def, z, freq) {
    p <- strsplit(def, "?", fixed = TRUE)[[1]]; codes <- cles_code("oecd", z)
    d <- cles_pq("oecd", p[1]) |> cles_dims(p[2], "&") |>
      filter(.data[[if (p[1] == "PAG") "COU" else "REF_AREA"]] %in% codes, !is.na(obsValue))
    if (p[1] == "PAG") d <- rename(d, REF_AREA = COU)
    d <- d |> select(REF_AREA, obsTime, obsValue) |> collect() |>
      transmute(z = REF_AREA, date = cles_date(obsTime), v = obsValue)
    # Perspectives économiques : les années à partir de celle de publication sont des prévisions.
    if (p[1] == "EO") d <- filter(d, date < as.Date(format(Sys.Date(), "%Y-01-01")))
    cles_par_zone(d, codes)
  },
  bis = function(def, z, freq) {
    p <- cles_couper(def)
    cles_pq("bis", p[1]) |> filter(Series == p[2]) |> select(date, value) |> collect() |>
      transmute(date = cles_periode(date, freq), v = value) |> filter(!is.na(v))
  },
  fred = function(def, z, freq) {
    p <- cles_couper(def); moy <- grepl(" moy$", p[2]); k <- sub(" moy$", "", p[2])
    d <- cles_pq("fred", p[1]) |> filter(variable == k) |> select(date, value) |> collect() |>
      transmute(date = cles_periode(date, freq), v = value) |> filter(!is.na(v))
    if (moy) summarise(d, v = mean(v), .by = date) else distinct(d, date, .keep_all = TRUE)
  },
  investing = function(def, z, freq) {
    p <- cles_couper(def); k <- strsplit(p[2], " - ", fixed = TRUE)[[1]]
    x <- cles_pq("investing", p[1]); nom <- intersect(c("symbol", "country", "commodity", "name"), names(x))[1]
    jour <- intersect(c("Date", "date"), names(x))[1]
    d <- x |> filter(.data[[nom]] %in% k) |> select(serie = all_of(nom), date = all_of(jour), v = Close) |> collect() |>
      mutate(date = as.Date(date), v = as.numeric(v)) |> filter(!is.na(v)) |> distinct(serie, date, .keep_all = TRUE)
    if (length(k) == 1) return(select(d, date, v))
    inner_join(d[d$serie == k[1], ], d[d$serie == k[2], ], by = "date") |> transmute(date, v = v.x - v.y)
  },
  bea   = function(def, z, freq) { p <- cles_couper(def); e <- cles_source("bea"); on.exit(cles_vus <<- union(cles_vus, sub(".*/website/data/", "", e$cc_vus))); e$cc_serie(p[1], p[2]) },
  dares = function(def, z, freq) { p <- cles_couper(def); e <- cles_source("dares"); on.exit(cles_vus <<- union(cles_vus, sub(".*/website/data/", "", e$cc_vus))); e$cc_serie(p[1], p[2]) },
  derive = function(def, z, freq) cles_derive[[def]](z))

cles_serie_locale <- function(f, col) {
  d <- readr::read_csv(file.path(out, paste0(f, ".csv")), show_col_types = FALSE,
                       col_types = readr::cols(date = readr::col_date(), .default = readr::col_double()))
  tibble(date = d$date, v = d[[col]]) |> filter(!is.na(v))
}
cles_joindre <- function(a, b, f) inner_join(a, b, by = "date") |> transmute(date, v = f(v.x, v.y))
cles_an <- function(s) { s$v <- 100 * (s$v / s$v[match(lubridate::`%m-%`(s$date, lubridate::years(1)), s$date)] - 1); s[!is.na(s$v), ] }
cles_ecb <- function(k) cles_lecteurs$ecb(k)
cles_pib4 <- function() cles_cumul(cles_ecb("MNA/MNA.Q.Y.I10.W2.S1.S1.B.B1GQ._Z._Z._Z.EUR.V.N"), 4, "T")
cles_derive <- list(
  # Inflation IPCH moins inflation IPC, en points.
  ecart_ipch_ipc = function(z) cles_joindre(cles_an(cles_serie_locale("insee-ipc", "ipch")),
                                            cles_an(cles_serie_locale("insee-ipc", "ipc")), `-`),
  seuil_pauvrete = function(z) cles_serie_locale("insee-cles-a", "niveau_vie_median") |> mutate(v = 0.6 * v),
  part_emploi_public = function(z) cles_joindre(cles_serie_locale("emploi-salarie", "public"),
                                                cles_serie_locale("emploi-salarie", "total"), function(a, b) 100 * a / b),
  d9_d1 = function(z) arrow::read_parquet(file.path(src, "insee", "ip2117_fig2.parquet")) |>
    transmute(date = as.Date(paste0(annee, "-01-01")), v = d9_d1) |> filter(!is.na(v)),
  s80_s20 = function(z) arrow::read_parquet(file.path(src, "insee", "ip2117_fig2.parquet")) |>
    transmute(date = as.Date(paste0(annee, "-01-01")), v = ratio_100s80_s20) |> filter(!is.na(v)),
  nb_pauvres = function(z) arrow::read_parquet(file.path(src, "insee", "ip2117_tc3.parquet")) |>
    filter(indicateur == "Nombre de personnes pauvres (en milliers)", grepl("^60", seuil)) |>
    transmute(date = as.Date(paste0(annee, "-01-01")), v = value) |> filter(!is.na(v)),
  intensite_pauvrete = function(z) arrow::read_parquet(file.path(src, "insee", "ip2117_tc3.parquet")) |>
    filter(indicateur == "Intensité de la pauvreté (en %)", grepl("^60", seuil)) |>
    transmute(date = as.Date(paste0(annee, "-01-01")), v = value) |> filter(!is.na(v)),
  ventes_logements = function(z) cles_pq("cgedd", "nombre-vente-maison-appartement-ancien") |> collect() |>
    transmute(date = cles_periode(date, "M"), v = nombre_transactions) |> filter(!is.na(v)),
  gazole = function(z) cles_pompe("diesel", z), sp95 = function(z) cles_pompe("euro95", z),
  # Zone euro (mêmes définitions que data/ecb/_key_figures.R).
  excedent_liquidite = function(z) cles_pq("ecb", "liq_daily") |>
    filter(variable %in% c("DF", "current_accounts", "reserve_requirements", "MLF"), !is.na(value)) |> collect() |>
    distinct(date, variable, .keep_all = TRUE) |>
    pivot_wider(id_cols = date, names_from = variable, values_from = value) |>
    transmute(date = as.Date(date), v = DF + current_accounts - reserve_requirements - MLF) |> filter(!is.na(v)),
  courant_ea = function(z) cles_joindre(cles_cumul(cles_ecb("BPS/BPS.Q.N.I10.W1.S1.S1.T.B.CA._Z._Z._Z.EUR._T._X.N.ALL"), 4, "T"),
                                        cles_pib4(), function(a, b) 100 * a / b),
  biens_ea = function(z) cles_cumul(cles_ecb("BPS/BPS.M.N.I10.W1.S1.S1.T.B.G._Z._Z._Z.EUR._T._X.N.ALL"), 12, "M"),
  # Salaire horaire américain corrigé des prix à la consommation (CPI).
  salaire_reel_us = function(z) cles_joindre(cles_serie_locale("us-mensuel", "ahe"), cles_serie_locale("us-mensuel", "cpi"), `/`),
  # Croissance trimestrielle du PIB (OCDE), chaînée en indice.
  pib_chaine = function(z) {
    d <- cles_lecteurs$oecd("KEI?FREQ=Q&MEASURE=B1GQ_Q&TRANSFORMATION=G1", z) |> arrange(date)
    d$v <- 100 * cumprod(1 + d$v / 100); d
  },
  # Émissions de gaz à effet de serre sur 4 trimestres, en millions de tonnes.
  ges_4t = function(z) cles_lecteurs$eurostat("env_ac_aigg_q?s_adj=NSA;unit=THS_T;nace_r2=TOTAL_HH", z) |> cles_cumul(4, "T") |> mutate(v = v / 1000))
# Point d'indice de la fonction publique corrigé des prix (IPCH), base 100 en 2000.
cles_derive$itb_reel <- function(z) {
  p <- cles_serie_locale("insee-ipc", "ipch") |> mutate(date = cles_periode(date, "T")) |>
    summarise(n = n(), v = mean(v), .by = date) |> filter(n == 3) |> select(date, v)
  cles_joindre(cles_serie_locale("industrie-fp-trim", "itb"), p, `/`) |> mutate(v = 100 * v)
}
cles_pompe <- function(produit, z) cles_pq("ec", "WOB") |>
  filter(geo == !!z, product == !!produit, dataset == "prices_with_taxes") |> select(date, values) |> collect() |>
  transmute(date = as.Date(date), v = values / 1000) |> filter(!is.na(v)) |> distinct(date, .keep_all = TRUE)

# Série quotidienne ou hebdomadaire : fins de mois, dix derniers jours et voisinage
# des dates de comparaison (un an, dix ans, début 2017), soit ~350 lignes au lieu de 7 000.
cles_eclaircir <- function(d) {
  fin <- max(d$date)
  autour <- c(lubridate::`%m-%`(fin, months(1)), lubridate::`%m-%`(fin, lubridate::years(c(1, 10))), as.Date(c("2017-01-01", "2017-04-01")))
  garde <- !duplicated(format(d$date, "%Y-%m"), fromLast = TRUE) | d$date > fin - 10
  for (a in as.list(autour)) garde <- garde | (d$date <= a & d$date > a - 10)
  d[garde, ]
}
# Taux directeur : seulement les dates où il change, et la dernière connue.
cles_paliers <- function(d) d[c(TRUE, diff(d$v) != 0) | d$date == max(d$date), ]

cles_exporter <- function() {
  t <- readr::read_csv(file.path(dirname(out), "_themes_cles.csv"), show_col_types = FALSE, na = character(),
                       col_types = readr::cols(.default = "c")) |> filter(src != "serie")
  for (g in split(t, paste(t$src, t$freq))) {
    s <- g$src[1]; freq <- g$freq[1]; cles_vus <<- character()
    nom <- paste0("cles-", s, "-", tolower(freq))
    export(nom, function() {
      l <- list()
      for (i in seq_len(nrow(g))) for (z in if (nzchar(g$zones[i])) strsplit(g$zones[i], " ")[[1]] else "") {
        col <- if (nzchar(z)) paste0(g$id[i], ".", z) else g$id[i]
        fr <- c(FR = "France", DE = "Allemagne", IT = "Italie", ES = "Espagne")[z]   # noms des CDS
        def <- gsub("{z}", if (s %in% c("eurostat", "oecd")) z else cles_code(s, z)[1], g$def[i], fixed = TRUE)
        if (startsWith(def, "cds/")) def <- paste0("cds/", fr)
        d <- tryCatch(cles_lecteurs[[s]](def, z, freq), error = function(e) { message("  ", nom, " / ", col, " : ", conditionMessage(e)); NULL })
        if (is.null(d) || !nrow(d)) { message("  ", nom, " / ", col, " : série vide (", def, ")"); next }
        d <- d |> transmute(date = as.Date(date), v = as.numeric(v)) |> filter(!is.na(v), date <= Sys.Date()) |> arrange(date)
        if (anyDuplicated(d$date)) { message("  ", nom, " / ", col, " : plusieurs séries pour ", def); next }
        d <- filter(d, date >= cles_debut)
        if (!nrow(d)) next
        d <- if (g$affiche[i] == "palier" && freq == "J") cles_paliers(d) else if (freq == "J") cles_eclaircir(d) else d
        l[[col]] <- transmute(d, date, series = col, value = v)
      }
      if (length(l)) bind_rows(l) |> wide() else NULL
    }, sources = function() unique(cles_vus))
  }
}
