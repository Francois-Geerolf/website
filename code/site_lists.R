# Listes de pages du site (thèmes, jeux de données) : un seul aspect partout.
#
# Tableau HTML simple, classe fg-tab + fg-list (data/_fgeerolf.scss), de même
# allure que les tableaux reactable. Chargé à la fin de _rinit.R (github et
# iCloud) et de ~/iCloud/website/code/basic_functions.R, dont il remplace les
# anciennes versions gt :
#   tribble(~ theme, "inflation")         |> theme_file_updates()
#   tribble(~ source, ~ dataset, "ecb", "CES") |> source_dataset_file_updates()

.sl_fr <- function() {
  o <- getOption("fg.fr"); if (!is.null(o)) return(isTRUE(o))
  q <- Sys.getenv("QUARTO_EXECUTE_INFO")
  l <- if (nzchar(q) && file.exists(q)) tryCatch(
    jsonlite::fromJSON(q, simplifyVector = FALSE)$format$metadata$lang, error = function(e) NULL)
  length(l) == 1 && grepl("^fr", l)
}

# Objet `name` d'un .RData de data/, lu dans le dépôt github (local ou CI).
.sl_data <- function(file, name) {
  local <- path.expand(file.path("~/github/website/data", file))
  e <- new.env()
  load(if (file.exists(local)) local else here::here("data", file), envir = e)
  e[[name]]
}

# `d` : colonnes déjà prêtes (HTML permis) ; `cur` : numéros des lignes de la page en cours.
site_list <- function(d, cur = integer()) {
  if (!isTRUE(knitr::is_html_output())) {
    d[] <- lapply(d, function(x) gsub("<[^>]+>", "", as.character(x)))
    return(knitr::kable(d, booktabs = TRUE, linesep = "", longtable = TRUE, row.names = FALSE))
  }
  d[] <- lapply(d, function(x) ifelse(is.na(x), "", as.character(x)))
  h <- as.character(knitr::kable(
    d, format = "html", align = "l", escape = FALSE, row.names = FALSE,
    table.attr = sprintf("class='fg-tab fg-list%s' data-quarto-disable-processing='true'",
                         if (ncol(d) == 2) " fg-list-2" else "")))
  if (length(cur)) {
    # ligne 1 = en-tête : la ligne i du tableau est le (i + 1)e <tr>
    tr <- gregexpr("<tr>", h, fixed = TRUE)[[1]]
    for (i in rev(sort(cur))) {
      p <- tr[i + 1]
      h <- paste0(substr(h, 1, p - 1), "<tr class='fg-cur'>", substr(h, p + 4, nchar(h)))
    }
  }
  structure(h, format = "html", class = "knitr_kable")
}

# cur_source / cur_dataset : la page en cours, grisée et sans lien.
source_dataset_file_updates <- function(data, cur_source = NULL, cur_dataset = NULL) {
  catalogue <- .sl_data("_datasets.RData", "datasets") |>
    dplyr::transmute(source, dataset, Title,
                     Updated = pmin(as.Date(data_updated), as.Date(.html), na.rm = TRUE)) |>
    dplyr::distinct(source, dataset, .keep_all = TRUE)
  d <- data |>
    dplyr::ungroup() |>
    dplyr::mutate(source = as.character(source), dataset = as.character(dataset)) |>
    dplyr::select(source, dataset) |>
    dplyr::left_join(catalogue, by = c("source", "dataset"))
  # pages hors catalogue (data/<source>/api.qmd) : titre et date lus sur le disque
  if (exists("fs_dataset_title")) d <- dplyr::mutate(
    d, Title   = dplyr::coalesce(Title, fs_dataset_title(source, dataset)),
       Updated = dplyr::coalesce(Updated, fs_dataset_updated(source, dataset)))
  cur <- if (is.null(cur_source)) rep(FALSE, nrow(d)) else
    d$source == cur_source & d$dataset == cur_dataset
  fr <- .sl_fr()
  out <- data.frame(
    Title   = d$Title,
    Source  = paste0(source_logo_md(d$source), ifelse(
      cur, d$source, sprintf('<a href="https://fgeerolf.com/data/%s">%s</a>', d$source, d$source))),
    Page    = ifelse(cur, d$dataset, sprintf('<a href="https://fgeerolf.com/data/%s/%s.html">%s</a>',
                                             d$source, d$dataset, d$dataset)),
    Updated = format(d$Updated, "%Y-%m-%d"))
  if (fr) names(out) <- c("Titre", "Source", "Page", "Mise à jour")
  site_list(out, which(cur))
}

theme_file_updates <- function(data) {
  th <- .sl_data("_themes.RData", "themes")
  t <- as.character(data$theme)
  icone <- if (exists("theme_icon_md")) theme_icon_md(t) else ""
  titre <- sub(" - [^ ]+$", "", th$Title[match(t, th$theme)])
  out <- data.frame(
    Title = ifelse(is.na(titre), t, titre),
    Page  = paste0(icone, sprintf('<a href="https://fgeerolf.com/data/%s.html">%s</a>', t, t)))
  if (.sl_fr()) names(out) <- c("Titre", "Page")
  site_list(out)
}
