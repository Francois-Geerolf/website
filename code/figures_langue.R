# figures_langue.R -- deuxième version, traduite, des graphiques cités par les
# pages de thèmes (data/X.qmd) qui existent en français et en anglais.
#
# Principe : la page source (data/<source>/<jeu>.qmd) n'est pas modifiée. Au rendu,
# chaque graphique inscrit dans data/_figures_langue.csv est redessiné juste après
# l'original, avec les mêmes données, ses textes traduits, sous le nom
#   <jeu>_files/figure-html/<chunk>-en-1.png  (ou -fr-1.png), et en .pdf
# d'où ig_d("<source>", "<jeu>", "<chunk>-en") dans la page de thème.
#   data/_figures_langue.csv        source, dataset, file, langue (cible : en ou fr)
#   data/_figures_traductions.csv   fr, en, jeu (vide = partout) ; {1} {2}... = nombres, dates, dans l'ordre ;
#                                   \n = retour à la ligne
# Nombres, mois et trimestres sont convertis tout seuls. Un texte absent du
# dictionnaire reste tel quel et est noté dans
#   ~/iCloud/website/data/_status/logs/_figures_a_traduire.csv
# Chargé par ~/iCloud/website/code/basic_functions.R ; sans effet sur une page
# source qui n'est pas dans _figures_langue.csv.

.fl <- new.env()
.fl$dossier <- path.expand("~/github/website/data")
.fl$mois_en <- c("Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec")
.fl$mois_fr <- c("janv.","févr.","mars","avr.","mai","juin","juil.","août","sept.","oct.","nov.","déc.")
.fl$long_en <- c("January","February","March","April","May","June","July","August","September","October","November","December")
.fl$long_fr <- c("janvier","février","mars","avril","mai","juin","juillet","août","septembre","octobre","novembre","décembre")

.fl$maj_fr <- c("Janvier","Février","Mars","Avril","Mai","Juin","Juillet","Août","Septembre","Octobre","Novembre","Décembre")

.fl$cle <- function(s) trimws(gsub("[[:space:]\u00a0\u202f]+", " ", s))

# Jetons : dates, trimestres, nombres
.fl$re_mois <- paste0("(?:", paste(gsub(".", "\\.", unique(c(.fl$long_en, .fl$long_fr, .fl$maj_fr, .fl$mois_fr, sub(".", "", .fl$mois_fr, fixed = TRUE), .fl$mois_en)), fixed = TRUE), collapse = "|"), ")")
.fl$re_jeton <- paste0("(?:\\b[0-9]{1,2} )?\\b", .fl$re_mois, "(?!\\p{L})(?: '?[0-9]{2,4})?",
                       "|\\b[QT][1-4](?:[ -][0-9]{4})?\\b|\\b[0-9]{4}[ -]?[QT][1-4]\\b",
                       "|[-\u2212+]?[0-9]{1,3}(?:[ \u00a0\u202f][0-9]{3})+(?![0-9])(?:[.,][0-9]+)?|[-\u2212+]?[0-9]+(?:[.,][0-9]+)*")

.fl$jeton <- function(x, l) {
  if (grepl("[QT][1-4]", x)) return(gsub("[QT]([1-4])", if (l == "fr") "T\\1" else "Q\\1", x))
  if (grepl("[[:alpha:]]", x)) {
    m <- regmatches(x, regexpr(.fl$re_mois, x, perl = TRUE))
    for (p in list(list(.fl$long_en, .fl$long_fr), list(.fl$long_en, .fl$maj_fr), list(.fl$mois_en, .fl$mois_fr), list(.fl$mois_en, sub(".", "", .fl$mois_fr, fixed = TRUE)))) {
      i <- match(m, p[[1]]); if (is.na(i)) i <- match(m, p[[2]])
      if (!is.na(i)) return(sub(m, if (l == "fr") p[[2]][i] else p[[1]][i], x, fixed = TRUE))
    }
    return(x)
  }
  mil <- "^[-\u2212+]?[1-9][0-9]{0,2}(,[0-9]{3})+(\\.[0-9]+)?$"          # 12,345.6
  if (l == "fr") {
    if (grepl(mil, x)) return(gsub("@", "\u00a0", sub(".", ",", gsub(",", "@", x), fixed = TRUE)))
    return(sub("^([-\u2212+]?[0-9]+)\\.([0-9]+)$", "\\1,\\2", x))
  }
  if (grepl(mil, x)) return(x)
  esp <- grepl("[ \u00a0\u202f]", x)
  if (esp) return(gsub("[ \u00a0\u202f]", ",", sub(",", ".", x, fixed = TRUE)))
  sub("^([-\u2212+]?[0-9]+),([0-9]+)$", "\\1.\\2", x)
}

.fl$dico <- function(l) {
  d <- utils::read.csv(file.path(.fl$dossier, "_figures_traductions.csv"), stringsAsFactors = FALSE,
                       encoding = "UTF-8", na.strings = character())
  d[] <- lapply(d, function(z) gsub("\\n", "\n", z, fixed = TRUE))
  # colonne jeu : traduction propre à un jeu de données, prioritaire
  d <- d[d$jeu %in% c("", .fl$jeu), ]; d <- d[order(d$jeu == ""), ]
  de <- if (l == "fr") d$en else d$fr; vers <- if (l == "fr") d$fr else d$en
  k <- .fl$cle(de); ok <- nzchar(k) & !duplicated(k)
  list(map = stats::setNames(vers[ok], k[ok]), deja = .fl$cle(vers))
}

.fl$un <- function(s, l, D) {
  if (is.na(s) || !grepl("[[:alnum:]]", s) || grepl("^[[:alpha:]]$", s)) return(s)
  if (startsWith(s, "\n")) return(paste0("\n", .fl$un(substring(s, 2), l, D)))
  k <- .fl$cle(s)
  if (grepl(" [\u00b7:]$", k)) return(paste0(.fl$un(sub("[[:space:]\u00a0]*[\u00b7:]$", "", k), l, D), if (endsWith(k, ":")) (if (l == "fr") "\u00a0:" else ":") else " \u00b7"))   # « Nom · »
  remet <- function(r) {                       # mêmes nombre de lignes que l'original
    n <- lengths(regmatches(s, gregexpr("\n", s))) + 1
    if (n == 1 || grepl("\n", r)) return(r)
    w <- ceiling(nchar(r) / n); repeat { z <- strwrap(r, w + 1); if (length(z) <= n) break; w <- w + 1 }
    paste(z, collapse = "\n")
  }
  if (!is.na(r <- D$map[k])) return(remet(unname(r)))
  pos <- gregexpr(.fl$re_jeton, k, perl = TRUE)
  j <- regmatches(k, pos)[[1]]
  jt <- vapply(j, .fl$jeton, "", l = l, USE.NAMES = FALSE)
  if (grepl("^(1[89]|20)[0-9]{2} ?[-\u2013] ?(1[89]|20)[0-9]{2}$", k)) return(s)      # « 1960-1983 » : des années, pas des âges
  gab <- k
  if (length(j)) regmatches(gab, pos) <- list(paste0("{", seq_along(j), "}"))
  pose <- function(g) { for (i in seq_along(jt)) g <- gsub(paste0("{", i, "}"), jt[i], g, fixed = TRUE); g }
  if (!is.na(r <- D$map[gab])) return(remet(pose(unname(r))))
  if (!grepl("[[:alpha:]]", gsub("\\{[0-9]+\\}", "", gab))) {  # nombres et dates seuls
    if (!length(j)) return(s)
    ps <- gregexpr(.fl$re_jeton, s, perl = TRUE); js <- regmatches(s, ps)[[1]]
    if (length(js)) regmatches(s, ps) <- list(vapply(js, .fl$jeton, "", l = l, USE.NAMES = FALSE))
    if (l == "fr") s <- sub("^([$\u00a5])([0-9][0-9.,\u00a0]*)$", "\\2\u00a0\\1", s)
    if (l == "fr") s <- gsub("([0-9])%", "\\1\u00a0%", s) else s <- gsub("([0-9])[ \u00a0\u202f]%", "\\1%", s)
    return(s)
  }
  # « Nom : 12,3 » ou « Nom 122 » : le nom seul est dans le dictionnaire
  m <- regmatches(k, regexec("^(.*?[[:alpha:].)])( ?: ?|[ (]+)([-\u2212+]?[0-9][0-9.,\u00a0 ]*)( ?%?\\)?)$", k, perl = TRUE))[[1]]
  if (length(m) && !is.na(r <- D$map[.fl$cle(m[2])])) {
    sep <- if (grepl(":", m[3])) (if (l == "fr") "\u00a0: " else ": ") else m[3]
    if (grepl("\n", s, fixed = TRUE)) sep <- if (grepl(":", m[3])) paste0(trimws(sep, "right"), "\n") else "\n"
    return(paste0(r, sep, .fl$un(paste0(m[4], m[5]), l, D)))
  }
  if (!k %in% D$deja && !gab %in% D$deja && !k %in% .fl$faits) .fl$manque <- c(.fl$manque, gab)
  ps <- gregexpr(.fl$re_jeton, s, perl = TRUE); js <- regmatches(s, ps)[[1]]   # garde les retours à la ligne
  if (length(js)) regmatches(s, ps) <- list(vapply(js, .fl$jeton, "", l = l, USE.NAMES = FALSE))
  s
}

.fl$tr <- function(x) {
  if (is.null(x) || is.expression(x) || is.call(x) || !(is.character(x) || is.factor(x))) return(x)
  if (is.factor(x)) x <- as.character(x)
  x[] <- vapply(as.character(x), function(s) {
    if (!is.na(s) && .fl$cle(s) %in% .fl$faits) return(s)
    if (!is.na(s) && grepl("<(img|b|span|br|/)[^<>]*>", s)) return(.fl$md(s))
    r <- .fl$un(s, .fl$l, .fl$D)
    if (.fl$l == "fr") r <- gsub(paste0("(", .fl$re_mois, ") ([0-9]{1,2}),? ([0-9]{4})"), "\\2 \\1 \\3", r, perl = TRUE)   # Dec 18, 2026
    .fl$faits <- c(.fl$faits, .fl$cle(r)); r
  }, "", USE.NAMES = FALSE)
  x
}

# Étiquettes markdown (ggtext) : le texte entre les balises, <br> = retour à la ligne
.fl$md <- function(x) {
  if (!(is.character(x) || is.factor(x))) return(x)
  vapply(as.character(x), function(s) {
    if (is.na(s)) return(s)
    s <- gsub("<br ?/?>", "\n", s)
    b <- gregexpr("<[^<>]+>|\\*\\*|&[#a-z0-9]+;", s)
    if (b[[1]][1] == -1) return(gsub("\n", "<br>", .fl$tr(s)))
    r <- regmatches(s, b, invert = TRUE)
    regmatches(s, b, invert = TRUE) <- lapply(r, function(z) vapply(z, function(m) {
      if (!nzchar(trimws(m))) return(m)
      v <- regmatches(m, regexec("(?s)^([[:space:]\u00a0\u2002\u202f]*)(.*?)([[:space:]\u00a0\u2002\u202f]*)$", m, perl = TRUE))[[1]]
      if (length(v) == 4) paste0(v[2], .fl$tr(v[3]), v[4]) else .fl$tr(m)
    }, "", USE.NAMES = FALSE))
    gsub("\n", "<br>", s)
  }, "", USE.NAMES = FALSE)
}
.fl$lie <- function(nom, val, env) { unlockBinding(nom, env); assign(nom, val, env); lockBinding(nom, env) }

# Textes posés sur le graphique (geom_text, ggrepel, annotations)
.fl$marche <- function(g) {
  if (inherits(g, c("richtext_grob", "textbox_grob"))) return(g)   # déjà traduit, avant découpage en mots
  if (inherits(g, "gtable")) { g$grobs <- lapply(g$grobs, .fl$marche); return(g) }
  if (inherits(g, "text") && !is.null(g$label)) g$label <- .fl$tr(g$label)
  if (inherits(g, c("textrepeltree", "labelrepeltree")) && !is.null(g$data$label)) g$data$label <- .fl$tr(g$data$label)
  if (!is.null(g$lab) && (is.character(g$lab) || is.factor(g$lab))) g$lab <- .fl$tr(g$lab)
  if (!is.null(g$children) && length(g$children)) for (n in names(g$children)) g$children[[n]] <- .fl$marche(g$children[[n]])
  if (!is.null(g$grobs)) g$grobs <- lapply(g$grobs, .fl$marche)
  g
}

# Grob traduit : titres, axes et légendes sont traduits avant la mise en page
# (les marges suivent la longueur du texte), le reste après.
fig_traduite <- function(p, langue) {
  .fl$l <- langue; .fl$D <- .fl$dico(langue); .fl$faits <- character()
  ns <- asNamespace("ggplot2"); orig <- get("titleGrob", ns)
  neuf <- function(label, ...) {
    a <- list(...)
    x <- .fl$tr(label)
    # titre plus long que le graphique : sur deux lignes
    if (length(x) == 1 && is.character(x) && !is.na(x) && nchar(x) > 40 && !grepl("\n", x)) {
      v <- isTRUE(a$angle %in% c(90, 270)); place <- grDevices::dev.size("in")[if (v) 2 else 1] * (if (v) 0.82 else if (isTRUE(a$hjust == 0.5)) 0.62 else 0.9)
      l <- tryCatch(grid::convertWidth(grid::grobWidth(grid::textGrob(x, gp = if (is.null(a$gp)) grid::gpar() else a$gp)), "in", valueOnly = TRUE), error = function(e) 0)
      if (l > place) for (w in seq(ceiling(nchar(x) / 2), nchar(x))) { z <- strwrap(gsub(" ([:;%?!])", "\u00a0\\1", x), w + 1); if (length(z) <= 2) { x <- paste(z, collapse = "\n"); break } }
    }
    orig(x, ...)
  }
  utils::assignInNamespace("titleGrob", neuf, ns)
  on.exit(utils::assignInNamespace("titleGrob", orig, ns))
  if (requireNamespace("ggtext", quietly = TRUE)) {
    e <- parent.env(asNamespace("ggtext")); rich <- gridtext::richtext_grob
    .fl$lie("richtext_grob", function(text, ...) rich(.fl$md(text), ...), e)
    on.exit(.fl$lie("richtext_grob", rich, e), add = TRUE)
  }
  g <- if (inherits(p, "patchwork")) patchwork::patchworkGrob(p) else ggplot2::ggplotGrob(p)
  .fl$marche(g)
}

# Relevé des textes d'un graphique, sans rien dessiner (FL_RELEVE = dossier de sortie,
# avec la liste à relever dans FL_LISTE, même format que _figures_langue.csv)
.fl$releve <- function(p, options, source, dataset) {
  .fl$vus <- character(); tr0 <- .fl$tr
  .fl$tr <- function(x) {
    if (is.character(x) || is.factor(x)) {
      m <- !is.na(x) & grepl("<(img|b|span|br|/)[^<>]*>", as.character(x))
      if (any(m)) .fl$md(as.character(x)[m])
      .fl$vus <- c(.fl$vus, as.character(x)[!m])
    }
    x
  }
  on.exit(.fl$tr <- tr0)
  grDevices::pdf(NULL, options$fig.width, options$fig.height); on.exit(grDevices::dev.off(), add = TRUE)
  fig_traduite(p, "en")
  v <- unique(.fl$vus[!is.na(.fl$vus) & grepl("[[:alpha:]]", .fl$vus)])
  jsonlite::write_json(list(source = source, dataset = dataset, file = options$label, textes = v),
                       file.path(Sys.getenv("FL_RELEVE"), paste0(source, "@", dataset, "@", options$label, ".json")), auto_unbox = FALSE)
}

.fl$ecrit <- function(p, options, langue, source, dataset) {
  base <- paste0(knitr::opts_current$get("fig.path"), options$label, "-", langue, "-1")
  dir.create(dirname(base), recursive = TRUE, showWarnings = FALSE)
  w <- options$fig.width; h <- options$fig.height; res <- options$dpi %||% 192
  .fl$manque <- character()
  ragg::agg_png(paste0(base, ".png"), w, h, units = "in", res = res)
  d1 <- grDevices::dev.cur(); g <- NULL
  tryCatch({ g <- fig_traduite(p, langue); grid::grid.newpage(); grid::grid.draw(g) },
           finally = grDevices::dev.off(d1))
  grDevices::cairo_pdf(paste0(base, ".pdf"), w, h)
  d2 <- grDevices::dev.cur()
  tryCatch({ grid::grid.newpage(); grid::grid.draw(g) }, finally = grDevices::dev.off(d2))
  f <- path.expand("~/iCloud/website/data/_status/logs/_figures_a_traduire.csv")
  a <- if (file.exists(f)) utils::read.csv(f, stringsAsFactors = FALSE) else NULL
  if (!is.null(a)) a <- a[!(a$dataset == dataset & a$source == source & a$file == options$label), ]
  if (length(.fl$manque)) a <- rbind(a, data.frame(source = source, dataset = dataset, file = options$label,
                                                   langue = langue, texte = unique(.fl$manque)))
  if (!is.null(a)) utils::write.csv(a, f, row.names = FALSE)
}

(function() {
  releve <- nzchar(Sys.getenv("FL_RELEVE"))
  f <- if (releve) Sys.getenv("FL_LISTE") else file.path(.fl$dossier, "_figures_langue.csv")
  page <- knitr::current_input(dir = TRUE)
  if (is.null(page) || !file.exists(f)) return(invisible())
  # Quarto donne X.rmarkdown à knitr
  dataset <- sub("\\.(qmd|rmarkdown|Rmd)$", "", basename(page)); source <- basename(dirname(page))
  L <- utils::read.csv(f, stringsAsFactors = FALSE)
  L <- L[L$source == source & L$dataset == dataset, ]
  if (!nrow(L)) return(invisible())
  .fl$vu <- list(); .fl$jeu <- dataset
  knitr::opts_chunk$set(fg_langue = TRUE, render = function(x, options, ...) {
    if (ggplot2::is_ggplot(x) && is.null(.fl$vu[[options$label]])) .fl$vu[[options$label]] <- x
    knitr::knit_print(x, options = options, ...)
  })
  knitr::knit_hooks$set(fg_langue = function(before, options, envir) {
    if (before || !options$label %in% L$file) return()
    p <- .fl$vu[[options$label]]; if (is.null(p)) p <- ggplot2::last_plot()
    .fl$vu[[options$label]] <- NULL
    if (releve) {
      tryCatch(suppressWarnings(suppressMessages(.fl$releve(p, options, source, dataset))),
               error = function(e) message("figures_langue : ", options$label, " (relevé) : ", conditionMessage(e)))
      return()
    }
    for (l in L$langue[L$file == options$label])
      tryCatch(suppressWarnings(suppressMessages(.fl$ecrit(p, options, l, source, dataset))),
               error = function(e) message("figures_langue : ", options$label, " (", l, ") : ", conditionMessage(e)))
    NULL
  })
})()
