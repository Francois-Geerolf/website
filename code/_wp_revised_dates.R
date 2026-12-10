# Met à jour « révisé en <mois> <année> » / "revised <Month> <year>" dans
# working-papers/{fr,en}/*.qmd à partir du champ `date-modified:` du .qmd
# source de chaque papier (retrouvé dans ~/Dropbox via le nom du pdf).
# Usage : Rscript code/_wp_revised_dates.R   (depuis la racine du dépôt)

mois_fr <- c("janvier", "février", "mars", "avril", "mai", "juin", "juillet",
             "août", "septembre", "octobre", "novembre", "décembre")
mois_en <- month.name

src_files <- Sys.glob(path.expand(c("~/Dropbox/*.qmd", "~/Dropbox/*/*.qmd")))

yaml_date <- function(lines, key) {
  l <- grep(paste0("^", key, ":"), lines, value = TRUE)[1]
  if (is.na(l)) return(NA)
  as.Date(regmatches(l, regexpr("[0-9]{4}-[0-9]{2}-[0-9]{2}", l)))
}

for (f in list.files("working-papers", pattern = "\\.qmd$", recursive = TRUE,
                     full.names = TRUE)) {
  txt <- readLines(f, warn = FALSE, encoding = "UTF-8")
  if (!length(txt)) next
  line <- txt[1]
  slug <- regmatches(line, regexpr("fgeerolf\\.com/[^)]+?\\.pdf", line, perl = TRUE))
  if (!length(slug)) next
  slug <- sub("\\.pdf$", "", sub("fgeerolf\\.com/", "", slug))
  src <- src_files[basename(src_files) == paste0(slug, ".qmd")]
  if (!length(src)) next
  src_txt <- readLines(src[1], n = 60, warn = FALSE, encoding = "UTF-8")
  d0 <- yaml_date(src_txt, "date")
  dm <- yaml_date(src_txt, "date-modified")
  if (is.na(dm) || (!is.na(d0) && format(dm, "%Y-%m") == format(d0, "%Y-%m"))) next

  fr <- grepl("^fr/|/fr/", f)
  m <- as.integer(format(dm, "%m")); y <- format(dm, "%Y")
  rev <- if (fr) paste("révisé en", mois_fr[m], y) else paste("revised", mois_en[m], y)
  pat <- if (fr) "révisé en [[:alpha:]éû]+ [0-9]{4}" else "revised [A-Za-z]+ [0-9]{4}"

  new <- if (grepl(pat, line)) {
    sub(pat, rev, line)
  } else {
    # insère après la date initiale : « …, octobre 2026. [[ » → « …, octobre 2026, révisé en … . [[ »
    sub("([[:alpha:]éû]+ [0-9]{4})\\. \\[\\[", paste0("\\1, ", rev, ". [["), line)
  }
  if (!identical(new, line)) {
    txt[1] <- new
    writeLines(txt, f, useBytes = TRUE)
    message(f, " : ", rev)
  }
}
