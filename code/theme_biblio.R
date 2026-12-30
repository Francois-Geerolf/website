# Bibliographie d'une page de thème : tous les travaux de data/_themes_biblio.csv
# rattachés au thème, du plus récent au plus ancien, d'abord dans la langue de la page.
#
#   source(here::here("code", "theme_biblio.R"))
#   theme_bibliography("xrates")               sous un titre #
#   theme_bibliography("industrie", 3)         sous un titre ## (niveau des sous-titres)
#
# data/_themes_biblio.csv, une ligne par travail :
#   fr, en  : fiche française / anglaise, sans .qmd (l'une ou l'autre suffit)
#   themes  : pages françaises du catalogue (_themes_catalogue.csv), "a|b|c" ; vaut pour
#             la page anglaise et les variantes 2017
# Un nouveau travail = une ligne ; toutes ses pages suivent à la compilation suivante.
# Vérifier (nombre par thème, fiches sans ligne ou sans thème) :
#   cd ~/github/website; Rscript code/theme_biblio.R

.tb_root <- if (file.exists(path.expand("~/github/website/data/_themes_biblio.csv")))
  path.expand("~/github/website") else here::here()
if (!exists("theme_topic")) source(file.path(.tb_root, "code", "theme_datasets.R"))

.tb_table <- function() {
  readr::read_csv(file.path(.tb_root, "data", "_themes_biblio.csv"),
                  col_types = readr::cols(.default = "c"), na = "", progress = FALSE)
}

# "septembre 2021", "January 12, 2025" ou, à défaut, l'année seule -> aaaamm
.tb_date <- function(x) {
  x <- tolower(stringi::stri_trans_general(gsub("\\]\\((?:[^()]|\\([^()]*\\))*\\)", "", x, perl = TRUE), "Latin-ASCII"))
  mois <- c("janvier|january", "fevrier|february", "mars|march", "avril|april", "mai|may", "juin|june",
            "juillet|july", "aout|august", "septembre|september", "octobre|october",
            "novembre|november", "decembre|december")
  m <- regmatches(x, regexpr(paste0("\\b(", paste(mois, collapse = "|"), "),? (\\d{1,2},? )?(19|20)\\d{2}\\b"), x, perl = TRUE))
  if (length(m)) {
    i <- which(vapply(mois, function(p) grepl(paste0("^(", p, ")\\b"), m, perl = TRUE), NA))
    return(100 * as.integer(sub(".*(\\d{4})$", "\\1", m)) + i[1])
  }
  a <- regmatches(x, regexpr("\\b(19|20)\\d{2}\\b", x, perl = TRUE))
  if (length(a)) 100 * as.integer(a) else 0
}

theme_bibliography <- function(theme, niveau = 2) {
  topic <- theme_topic(theme)
  t <- .tb_table()
  t <- t[vapply(strsplit(t$themes, "|", fixed = TRUE), function(x) topic$fr %in% x, NA), ]
  fr <- identical(topic$lang, "fr")
  bloc <- function(langue, titre) {
    f <- file.path(.tb_root, paste0(stats::na.omit(t[[langue]]), ".qmd"))
    if (!nrow(t) || all(is.na(t[[langue]]))) return(NULL)
    absents <- f[!file.exists(f)]
    if (length(absents)) warning("fiches introuvables : ", paste(absents, collapse = ", "))
    txt <- vapply(setdiff(f, absents), function(p)
      trimws(paste(readLines(p, encoding = "UTF-8", warn = FALSE), collapse = "\n")), "")
    txt <- txt[order(-vapply(txt, .tb_date, 1))]
    c(paste(strrep("#", niveau), titre), txt)
  }
  l <- list(fr = bloc("fr", if (fr) "Français" else "French"), en = bloc("en", if (fr) "Anglais" else "English"))
  out <- unlist(l[if (fr) c("fr", "en") else c("en", "fr")], use.names = FALSE)
  if (!length(out)) { warning("aucun travail pour le thème ", theme); return(invisible()) }
  knitr::asis_output(paste0("\n\n", paste(out, collapse = "\n\n"), "\n\n"))
}

# --- contrôle en ligne de commande ------------------------------------------
if (sys.nframe() == 0L) {
  t <- .tb_table()
  cat_th <- readr::read_csv(file.path(.tb_root, "data", "_themes_catalogue.csv"), show_col_types = FALSE)$fr
  th <- strsplit(t$themes, "|", fixed = TRUE)
  print(data.frame(travaux = vapply(cat_th, function(x) sum(vapply(th, function(y) x %in% y, NA)), 1L)))
  inconnus <- setdiff(stats::na.omit(unlist(th)), cat_th)
  if (length(inconnus)) cat("\nThèmes inconnus du catalogue :", inconnus, "\n")
  fiches <- c(t$fr, t$en); fiches <- fiches[!is.na(fiches)]
  absents <- fiches[!file.exists(file.path(.tb_root, paste0(fiches, ".qmd")))]
  if (length(absents)) cat("\nLignes sans fiche :", absents, sep = "\n  ")
  cat("\nTravaux sans thème :", ifelse(is.na(t$fr), t$en, t$fr)[is.na(t$themes)], sep = "\n  ")
  suivies <- system2("git", c("-C", shQuote(.tb_root), "ls-files"), stdout = TRUE)
  suivies <- grep("^(working-papers|publications|public-debate|presentations|press)/(fr|en)/.*\\.qmd$", suivies, value = TRUE)
  cat("\nFiches publiées absentes de la table :", setdiff(sub("\\.qmd$", "", suivies), fiches), sep = "\n  ")
  cat("\n")
}
