# Jeux de données d'une page de thème : ceux tracés sur la page (theme_datasets,
# extraits des ig_d() par data/_themes.R) et les autres du catalogue qui portent
# sur le même sujet, retenus par les règles de data/_themes_datasets.csv.
#
#   source(here::here("code", "theme_datasets.R"))
#   theme_datasets_table("inflation-expectations")
#
# data/_themes_datasets.csv, une règle par ligne, lues dans l'ordre (la dernière
# qui s'applique l'emporte, comme dans un .gitignore) :
#   theme   : page française du catalogue (_themes_catalogue.csv) ; vaut pour la
#             page anglaise et les variantes 2017. Plusieurs thèmes : "a|b|c".
#   signe   : + ajoute, - retire
#   source  : sources, "bls|frb" (vide = toutes)
#   dataset : expression régulière sur le nom de la page (vide = toutes)
#   titre   : expression régulière sur le titre, en minuscules et sans accents,
#             parenthèses contenant un % retirées : « (% of GDP) » (vide = tous)
# Un nouveau jeu de données rejoint donc ses thèmes sans rien écrire. Vérifier les
# règles (nombre par thème, jeux de données sans thème) :
#   cd ~/github/website; Rscript code/theme_datasets.R [theme]

.td_root <- if (file.exists(path.expand("~/github/website/data/_themes_datasets.csv")))
  path.expand("~/github/website") else here::here()

.td_titre <- function(x, dataset) {
  x <- mapply(function(t, d) sub(paste0(" - ", d), "", t, fixed = TRUE), x, dataset, USE.NAMES = FALSE)
  x <- gsub("\\([^)]*%[^)]*\\)|,? (- |as )?(% of|share of) (total )?(gdp|population)\\b.*$", "", x,
            ignore.case = TRUE, perl = TRUE)
  tolower(stringi::stri_trans_general(x, "Latin-ASCII"))
}

# page de thème -> page française du catalogue ; NA si le thème n'y est pas
theme_topic <- function(theme) {
  cat <- readr::read_csv(file.path(.td_root, "data", "_themes_catalogue.csv"),
                         show_col_types = FALSE, progress = FALSE)
  hit <- function(v) !is.na(v) & v == theme
  i <- which(hit(cat$fr) | hit(cat$en) | hit(cat$var_fr) | hit(cat$var_en))
  if (length(i)) list(fr = cat$fr[i[1]], lang = if (hit(cat$fr[i[1]]) || hit(cat$var_fr[i[1]])) "fr" else "en")
  else list(fr = NA_character_, lang = NA_character_)
}

theme_related_datasets <- function(theme, catalog = datasets) {
  topic <- theme_topic(theme)$fr
  rules <- readr::read_csv(file.path(.td_root, "data", "_themes_datasets.csv"),
                           col_types = readr::cols(.default = "c"), na = "", progress = FALSE)
  rules <- rules[vapply(strsplit(rules$theme, "|", fixed = TRUE), function(t) topic %in% t, NA), ]
  titre <- .td_titre(catalog$Title, catalog$dataset)
  keep <- rep(FALSE, nrow(catalog))
  for (i in seq_len(nrow(rules))) {
    r <- rules[i, ]
    m <- rep(TRUE, nrow(catalog))
    if (!is.na(r$source))  m <- m & catalog$source %in% strsplit(r$source, "|", fixed = TRUE)[[1]]
    if (!is.na(r$dataset)) m <- m & grepl(r$dataset, catalog$dataset, perl = TRUE)
    if (!is.na(r$titre))   m <- m & grepl(r$titre, titre, perl = TRUE)
    keep[m] <- r$signe == "+"
  }
  # pages de service (listes, API) : pas des jeux de données
  keep <- keep & !catalog$dataset %in% c("api", "index", "datasets", "catalogue", "autres_sources")
  dplyr::distinct(catalog[keep, ], source, dataset, .keep_all = TRUE)
}

theme_datasets_table <- function(theme, page_size = 15) {
  traces <- theme_source_datasets(theme)
  autres <- theme_related_datasets(theme) |> dplyr::anti_join(traces, by = c("source", "dataset"))
  haut <- if (nrow(traces)) source_dataset_file_updates(traces)
  if (!nrow(autres) || !isTRUE(knitr::is_html_output())) return(haut)

  fr <- identical(theme_topic(theme)$lang, "fr")
  if (!"rank_score" %in% names(autres)) autres$rank_score <- NA_real_
  bas <- autres |>
    dplyr::arrange(dplyr::desc(dplyr::coalesce(rank_score, -Inf)), source, dataset) |>
    dplyr::transmute(
      Title,
      page    = sprintf('<a href="https://fgeerolf.com/data/%s/%s.html">%s</a>', source, dataset, dataset),
      source  = sprintf('%s<a href="https://fgeerolf.com/data/%s">%s</a>', source_logo_md(source), source, source),
      updated = pmin(as.Date(data_updated), as.Date(.html), na.rm = TRUE)) |>
    dplyr::select(Title, source, page, updated) |>
    reactable::reactable(
      searchable = nrow(autres) > page_size, pagination = nrow(autres) > page_size,
      defaultPageSize = page_size, showPageSizeOptions = TRUE,
      pageSizeOptions = c(15, 30, 100), compact = TRUE, highlight = TRUE, wrap = TRUE,
      language = if (fr) reactable::reactableLang(
        searchPlaceholder = "Rechercher", pageNext = "Suivant", pagePrevious = "Précédent",
        pageInfo = "{rowStart} à {rowEnd} sur {rows}", pageSizeOptions = "Afficher {rows}",
        noData = "Aucun résultat") else reactable::reactableLang(),
      defaultColDef = reactable::colDef(
        align = "left", headerStyle = list(fontWeight = "bold"),
        style = list(whiteSpace = "normal", wordBreak = "break-word")),
      columns = list(
        Title   = reactable::colDef(name = if (fr) "Titre" else "Title", minWidth = 220),
        source  = reactable::colDef(name = "Source", html = TRUE, minWidth = 90, maxWidth = 170),
        page    = reactable::colDef(name = "Page", html = TRUE, minWidth = 90, maxWidth = 200),
        updated = reactable::colDef(name = if (fr) "Mise à jour" else "Updated", minWidth = 80, maxWidth = 110)))
  intro <- function(txt) htmltools::tags$p(htmltools::tags$strong(txt), style = "margin-top:1.2em")
  htmltools::tagList(
    if (!is.null(haut)) intro(if (fr) "Tracés sur cette page" else "Charted on this page"),
    if (!is.null(haut)) htmltools::as.tags(haut),
    intro(sprintf(if (fr) "Autres jeux de données sur ce sujet (%d)" else "Other datasets on this topic (%d)", nrow(autres))),
    bas)
}

# --- contrôle en ligne de commande ------------------------------------------
if (sys.nframe() == 0L) {
  suppressMessages({library(dplyr); library(readr)})
  load(file.path(.td_root, "data", "_datasets.RData")); load(file.path(.td_root, "data", "_themes.RData"))
  a <- commandArgs(TRUE)
  if (length(a)) {
    theme_related_datasets(a[1]) |> arrange(source, dataset) |>
      with(cat(paste0(source, "/", dataset, "  ", Title), sep = "\n"))
  } else {
    cat_th <- read_csv(file.path(.td_root, "data", "_themes_catalogue.csv"), show_col_types = FALSE)$fr
    tous <- lapply(setNames(cat_th, cat_th), theme_related_datasets)
    n <- vapply(tous, nrow, 1L)
    n_tr <- vapply(cat_th, function(t) nrow(distinct(filter(theme_datasets, theme == t), source, dataset)), 1L)
    print(data.frame(traces = n_tr, regles = n), max = 1e4)
    vus <- distinct(bind_rows(tous), source, dataset)
    sans <- anti_join(datasets, bind_rows(vus, distinct(theme_datasets, source, dataset)), by = c("source", "dataset"))
    cat("\n", nrow(sans), "jeux de données sur", nrow(datasets), "sans thème, par source :\n")
    print(count(sans, source, sort = TRUE), n = 30)
    write_tsv(select(sans, source, dataset, Title), file.path(tempdir(), "sans_theme.tsv"))
  }
}
