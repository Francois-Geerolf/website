# Versions anglaises des pages thèmes : traduction, au rendu, des libellés écrits en français
# dans les fonctions partagées (theme_charts.R) et des tableaux lus sur insee.fr.
# Dictionnaire : data/_pages_traductions.csv (colonnes fr, en). Un texte absent du dictionnaire
# reste en français, avec un message dans le journal de compilation.

.pe <- new.env()

pages_dico <- function() {
  if (is.null(.pe$d)) {
    d <- utils::read.csv(here::here("data", "_pages_traductions.csv"), encoding = "UTF-8", stringsAsFactors = FALSE)
    .pe$d <- stats::setNames(d$en, pages_norm(d$fr))
  }
  .pe$d
}

# Espaces insécables, apostrophes, appels de note en exposant : sans effet sur la recherche.
pages_norm <- function(x) {
  x <- gsub("[\u00a0\u202f\u2009]", " ", x); x <- gsub("[\u2019`]", "'", x); x <- gsub("[\u2013\u2014\u2212]", "-", x)
  trimws(gsub("[ \t\r\n]+", " ", x))
}

pages_mois <- c(janvier = "January", "f\u00e9vrier" = "February", mars = "March", avril = "April", mai = "May", juin = "June",
                juillet = "July", "ao\u00fbt" = "August", septembre = "September", octobre = "October",
                novembre = "November", "d\u00e9cembre" = "December")

page_en1 <- function(x) {
  if (is.na(x) || !grepl("[[:alpha:]]", x)) return(x)
  d <- pages_dico(); k <- pages_norm(x)
  if (k %in% names(d)) return(d[[k]])
  note <- regmatches(k, regexpr("[\u00b9\u00b2\u00b3\u2074\u2075]+$", k))
  if (length(note)) { r <- sub("[\u00b9\u00b2\u00b3\u2074\u2075]+$", "", k); if (trimws(r) %in% names(d)) return(paste0(d[[trimws(r)]], note)) }
  if (grepl("^(.*, )?[Bb]ase 100 (en|au) ", k)) {
    p <- sub("[Bb]ase 100 (en|au) .*$", "", k); q <- sub("^.*[Bb]ase 100 (en|au) ", "", k)
    return(paste0(if (nzchar(p)) paste0(page_en1(sub(", $", "", p)), ", ") else "", page_en1(q), " = 100"))
  }
  if (grepl("^[0-9]{4}([ -]?[QT][1-4])?( ?\\((sd|p)\\))?$", k))
    return(gsub("T([1-4])", "Q\\1", sub("\\(sd\\)", "(semi-final)", sub("\\(p\\)", "(prov.)", k))))
  if (grepl("^T[1-4] ?[0-9]{4}$", k)) return(sub("^T", "Q", k))
  m <- regmatches(k, regexec("^([1-4])(er|e) trimestre ([0-9]{4})$", k))[[1]]
  if (length(m)) return(paste0("Q", m[2], " ", m[4]))
  m <- regmatches(k, regexec("^([1-6])(er|e) bimestre ([0-9]{4})$", k))[[1]]
  if (length(m)) return(paste(c("Jan.-Feb.", "Mar.-Apr.", "May-June", "July-Aug.", "Sept.-Oct.", "Nov.-Dec.")[as.integer(m[2])], m[4]))
  m <- regmatches(k, regexec("^(([0-9]{1,2})(er)? )?([[:alpha:]]+) ([0-9]{4})$", k))[[1]]
  if (length(m) && tolower(m[5]) %in% names(pages_mois))
    return(paste0(if (nzchar(m[3])) paste0(as.integer(m[3]), " ") else "", pages_mois[[tolower(m[5])]], " ", m[6]))
  m <- regmatches(k, regexec("^([0-9 ,]+) (milliards d'euros|milliers|euros)$", k))[[1]]
  if (length(m)) return(paste0(if (m[3] != "milliers") "\u20ac" else "", page_nombre(m[2]),
                               c(`milliards d'euros` = " billion", milliers = " thousand", euros = "")[[m[3]]]))
  if (hover_langue_brute(k)) return(x)
  cat("pages_en : \u00e0 traduire : ", k, "\n", sep = "", file = stderr())
  x
}

# Texte sans rien à traduire (année, sigle, déjà traduit par tr()).
hover_langue_brute <- function(k) k %in% unname(pages_dico()) || grepl("^[A-Z0-9 .,%()/+-]*$", k)

page_en <- function(x) {
  if (is.null(x)) return(x)
  n <- names(x); y <- vapply(as.character(x), page_en1, character(1), USE.NAMES = FALSE); names(y) <- n; y
}

# « 1 234,5 » en « 1,234.5 »
page_nombre <- function(x) {
  k <- pages_norm(x)
  ok <- grepl("^[+-]? ?[0-9]{1,3}( [0-9]{3})*(,[0-9]+)?( ?%)?$|^[+-]? ?[0-9]+(,[0-9]+)?( ?%)?$", k)
  y <- gsub("([0-9]) ([0-9]{3})", "\\1@\\2", k); y <- gsub("([0-9]) ([0-9]{3})", "\\1@\\2", y)
  y <- sub(",", ".", y, fixed = TRUE); y <- gsub("@", ",", y, fixed = TRUE)
  y <- sub(" %", "%", y, fixed = TRUE); y <- sub("^-", "\u2212", y)
  ifelse(ok, y, x)
}

# Tableau lu sur insee.fr : en-têtes, libellés et nombres.
table_en <- function(d) {
  vide <- !nzchar(names(d))
  for (j in seq_along(d)) if (is.character(d[[j]])) d[[j]] <- page_en(page_nombre(d[[j]]))
  n <- page_en(names(d)); n[vide] <- names(d)[vide]; names(d) <- make.unique(n, sep = " ")
  if (any(vide)) names(d)[vide] <- names(d)[vide]
  d
}

# Titres du calendrier des publications (release-calendar.qmd) : « Titre - novembre 2026 ». Les études
# ponctuelles de l'Insee, absentes du dictionnaire, gardent leur titre français.
titre_en <- function(x) vapply(x, function(x1) {
  k <- pages_norm(x1); d <- pages_dico(); suite <- ""
  re <- " - (([1-4](er|e) trimestre|[[:alpha:]\u00e9\u00fb]+)( [0-9]{4})?)( \\[.*\\])?$"
  m <- regmatches(k, regexec(re, k))[[1]]
  if (!k %in% names(d) && length(m)) {
    p <- suppressMessages(page_en1(m[2])); if (p != m[2]) { suite <- paste0(" - ", p); k <- sub(re, "", k) }
  }
  m <- regmatches(k, regexec("^Enqu\u00eate de conjoncture : r\u00e9sultats sectoriels \\(([0-9]+) secteurs?\\)$", k))[[1]]
  if (length(m)) return(paste0("Business survey: sectoral results (", m[2], " sector", if (m[2] != "1") "s", ")"))
  if (k %in% names(d)) paste0(d[[k]], suite) else x1
}, character(1), USE.NAMES = FALSE)
