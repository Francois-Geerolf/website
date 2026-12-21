#!/usr/bin/env Rscript
# Génère toutes les pages .qmd de data/meteo/ à partir de `meteo_stations`
# (code/meteo.R) : index.qmd, une page par station, stations.qmd,
# station_list.qmd, et des redirections pour les anciennes URL.
#
# Ajouter / retirer une station : modifier `meteo_stations` dans code/meteo.R,
# ajouter l'ancienne page dans `redirects` ci-dessous si on en retire une, puis
#   cd ~/github/website && Rscript data/meteo/_pages.R
# Les pages sont recompilées toutes les heures par .github/workflows/themes.yml.

source(here::here("code", "meteo.R"))
dir <- here::here("data", "meteo")

# Anciennes pages -> nouvelle cible
redirects <- c("montsouris"      = "paris-montsouris.html",
               "montsouris-jour" = "paris-montsouris.html",
               "lille"           = "index.html",
               "chamonix"        = "index.html")

yaml <- function(title, back = "Toutes les stations") paste0('---
title: "', title, '"
lang: fr
filters:
  - ../../code/genderize-fr.lua
subtitle: \'<img src="https://fgeerolf.com/data/logos/meteo.png" alt="" style="height:1em;width:1em;object-fit:contain;vertical-align:-0.15em;margin-right:.35em"><a href="https://fgeerolf.com/data/" style="color: inherit; text-decoration: none;">Données</a> - <a href="https://fgeerolf.com/data/meteo/" style="color: inherit; text-decoration: none;">Météo</a>\'
author:
  - name: François Geerolf
    url: https://fgeerolf.com
format:
  html:
    code-fold: true
    toc: true
    theme: [flatly, ../_fgeerolf.scss]
    embed-resources: false
    other-links:
      - text: "', back, '"
        href: "https://fgeerolf.com/data/meteo/"
      - text: "Autres données"
        href: "https://fgeerolf.com/data/"
        icon: layers
      - href: "https://fgeerolf.com/"
        text: "Accueil"
        icon: house
    include-after-body: ../../statcounter.html
editor: source
---
')

setup <- function(extra = "") paste0('
<!-- Généré par data/meteo/_pages.R : modifier le générateur, pas ce fichier. -->

```{r, echo = FALSE, message = FALSE, warning = FALSE}
source(here::here("_rinit.R"))
invisible(Sys.setlocale("LC_TIME", "fr_FR.UTF-8"))
invisible(Sys.setenv(TZ = "Europe/Paris"))
source(here::here("code", "meteo.R"))
knitr::opts_chunk$set(echo = FALSE, message = FALSE, warning = FALSE,
                      dpi = 150, fig.align = "center", out.width = "560px")
', extra, '
```
')

footer <- '
Sources : [meteo60.fr](https://www.meteo60.fr/stations-releves/) (stations Météo-France) ; [Météo-France, données climatologiques horaires](https://www.data.gouv.fr/fr/datasets/donnees-climatologiques-de-base-horaires/) (enneigement) ; [Iowa Environmental Mesonet](https://mesonet.agron.iastate.edu/) (stations ASOS/METAR hors de France).

```{r}
#| output: asis
page_compile_line()
```
'

chunk <- function(code, w = NULL, h = NULL, asis = FALSE) {
  opts <- if (!is.null(w)) sprintf("r, fig.width = %s, fig.height = %s", w, h) else "r"
  paste0("\n```{", opts, "}\n", if (asis) "#| output: asis\n", code, "\n```\n")
}

write_qmd <- function(name, txt) {
  writeLines(txt, file.path(dir, paste0(name, ".qmd")), useBytes = TRUE)
  message("✅ ", name, ".qmd")
}

# Enneigement : chargé avec tryCatch pour qu'une panne du fichier Météo-France
# n'empêche pas le reste de la page de se compiler.
snow_setup <- '
sh <- tryCatch(meteo_snow_hourly("74"), error = \\(e) NULL)
snow <- if (!is.null(sh)) meteo_snow_latest(sh) else NULL'
snow_gm <- paste0(
  chunk('if (!is.null(snow)) cat(meteo_snow_md(snow, "74014004"), "\\n") else cat("Données d\'enneigement indisponibles.\\n")', asis = TRUE),
  chunk('if (!is.null(sh)) meteo_plot_snow_season(sh, "74014004")', 5, 4.2))
snow_map <- chunk('if (!is.null(snow)) meteo_snow_map_74(snow)', 5, 6.5)
snow_links <- "[**France →**](neige.html) · [**Haute-Savoie →**](neige-haute-savoie.html) · [**Historique →**](neige-historique.html)\n"

# --- index.qmd ---------------------------------------------------------------
idx <- paste0(
  yaml("Météo", back = "Données Météo"),
  setup(paste0('stations <- setNames(meteo_stations$court, meteo_stations$id)
daily <- meteo_daily(stations, 30)
hs <- meteo_hourly_all(Sys.Date() - 2)
hiver <- meteo_snow_winter()', sub('meteo_snow_hourly("74")', 'meteo_snow_hourly(if (meteo_snow_winter()) meteo_snow_massifs$dept else "74")', snow_setup, fixed = TRUE))),
  "\n# En ce moment\n",
  chunk("cat(meteo_freshness_md(hs), \"\\n\")", asis = TRUE),
  chunk("meteo_now_table(hs)"),
  # carte de France de la neige, de novembre à mai seulement
  chunk(paste0('if (hiver && !is.null(snow)) cat("\\n# Enneigement\\n\\n", "', sub("\n$", "", snow_links), '", "\\n\\n", meteo_snow_summary_md(snow), "\\n")'), asis = TRUE),
  "\n```{r, fig.width = 6, fig.height = 7.2}\n#| eval: !expr hiver\nif (!is.null(snow)) meteo_snow_map_france(snow)\n```\n",
  "\n# Comparaison par jour\n\n## Températures maximales, 30 derniers jours\n",
  chunk('meteo_plot_heatmap(daily, "tmax")', 5, 9.5),
  "\n## Température moyenne\n",
  chunk('meteo_plot_lines(daily, "tmoy")', 5, 4),
  "\n# Enneigement en Haute-Savoie\n\n", snow_links, snow_map,
  paste0(purrr::pmap_chr(meteo_stations, \(id, slug, court, nom, ...) paste0(
    "\n# ", nom, "\n",
    chunk(sprintf('cat(meteo_stations$lieu[meteo_stations$slug == "%s"], " · [**Page détaillée →**](%s.html)\\n")', slug, slug), asis = TRUE),
    chunk(sprintf('meteo_plot_hours(h = hs[["%s"]], title = "%s — 48 dernières heures")', id, nom), 5, 6.5),
    chunk(sprintf('meteo_plot_days(dplyr::filter(daily, station == "%s"), "%s — 30 derniers jours")', court, nom), 5, 6)
  )), collapse = ""),
  "\n# Toutes les pages\n", chunk("meteo_pages_reactable()"),
  footer)
write_qmd("index", idx)

# --- une page par station ------------------------------------------------------
purrr::pwalk(meteo_stations, \(id, slug, court, nom, ...) write_qmd(slug, paste0(
  yaml(paste("Météo —", nom)),
  setup(paste0(sprintf('st <- meteo_station_info("%s")
h7 <- meteo_hourly(st$id, from = Sys.Date() - 7)
daily <- meteo_daily(setNames(st$court, st$id), 400)
last30 <- dplyr::filter(daily, date > Sys.Date() - 30)', slug), if (slug == "samoens") snow_setup)),
  chunk('cat(st$lieu, " · station ", st$id, "\\n\\n", meteo_now_md(h7), "\\n", sep = "")', asis = TRUE),
  if (slug == "samoens") paste0(
    "\n# Enneigement du Grand Massif\n\nLa station de Samoëns ne mesure pas la neige : relevés de Flaine (1611 m). [**Toute la Haute-Savoie →**](neige-haute-savoie.html)\n",
    snow_gm),
  "\n# 7 derniers jours, heure par heure\n",
  chunk(sprintf('meteo_plot_hours(h = h7, title = "%s — 7 derniers jours", detail = TRUE)', nom), 5, 9.5),
  "\n# 30 derniers jours\n",
  chunk(sprintf('meteo_plot_days(last30, "%s — 30 derniers jours")', nom), 5, 6),
  "\n# Par rapport à l'an dernier\n",
  chunk('meteo_plot_vs_last_year(daily, 30, paste("30 derniers jours vs mêmes jours en", format(Sys.Date() - 365, "%Y")))', 5, 3.8),
  "\n# 12 derniers mois\n",
  chunk(sprintf('meteo_plot_year(daily, "%s — 12 derniers mois")', nom), 5, 6),
  '\n# Tableaux\n\n::: {.callout-note collapse="true"}\n## Heure par heure, 7 derniers jours\n',
  chunk("meteo_table_hours(h7)"),
  ':::\n\n::: {.callout-note collapse="true"}\n## Jour par jour, 30 derniers jours\n',
  chunk("meteo_table_days(last30)"),
  ":::\n\n[← Toutes les stations](index.html)\n",
  footer)))

# --- neige.qmd : toutes les stations de montagne de France ----------------------
massifs <- unique(meteo_snow_massifs$massif)
write_qmd("neige", paste0(
  yaml("Météo — Enneigement en France"),
  setup('sh <- tryCatch(meteo_snow_hourly(meteo_snow_massifs$dept), error = \\(e) NULL)
snow <- if (!is.null(sh)) meteo_snow_latest(sh) else NULL'),
  '
Hauteur de neige au sol mesurée par toutes les stations Météo-France des départements de montagne (stations automatiques et postes nivologiques des stations de ski). Données horaires publiées chaque jour par Météo-France ; les stations sans mesure depuis 3 jours ne sont pas affichées.
', "\n", snow_links,
  chunk('if (!is.null(snow)) cat(meteo_snow_summary_md(snow), "\\n")', asis = TRUE),
  "\n# Par massif\n\n% normale : médiane, sur les postes ayant une normale 1991-2020, du rapport entre la neige actuelle et la normale du jour.\n",
  chunk("if (!is.null(snow)) meteo_snow_massif_table(snow)"),
  "\n# Selon l'altitude\n",
  chunk("if (!is.null(snow)) meteo_plot_snow_altitude(snow)", 5, 5),
  "\n# Cartes par massif\n",
  paste0(purrr::map_chr(massifs, \(m) paste0(
    "\n## ", m, "\n",
    chunk(sprintf('if (!is.null(snow)) meteo_snow_map_massif(snow, "%s")', m), 5, 6))), collapse = ""),
  "\n# Neige fraîche\n",
  chunk("if (!is.null(snow)) meteo_plot_snow_fresh(dplyr::slice_max(snow, fraiche_72h, n = 25, with_ties = FALSE))", 5, 6),
  "\n# Toutes les stations\n",
  chunk("if (!is.null(snow)) meteo_snow_table(snow)"),
  footer))

# --- neige-haute-savoie.qmd : détail Haute-Savoie ---------------------------------
write_qmd("neige-haute-savoie", paste0(
  yaml("Météo — Enneigement en Haute-Savoie"),
  setup(paste0(snow_setup, '
debut <- meteo_snow_season_start()
postes_saison <- sh |> dplyr::filter(t >= as.POSIXct(debut), neige > 0) |>
  dplyr::distinct(poste) |> dplyr::pull()
# Les Carroz Kedeusaz (74014402) alterne entre deux capteurs : courbe illisible
postes_saison <- setdiff(dplyr::filter(snow, poste %in% postes_saison)$poste, "74014402")')),
  "\n", snow_links,
  "\n# Carte\n", snow_map,
  "\n# Grand Massif (Flaine, Samoëns)\n", snow_gm,
  "\n# Selon l'altitude\n",
  chunk('if (!is.null(snow)) meteo_plot_snow_altitude(snow, "Haute-Savoie : hauteur de neige selon l\'altitude")', 5, 4.5),
  "\n# Neige fraîche\n",
  chunk("if (!is.null(snow)) meteo_plot_snow_fresh(snow)", 5, 4.5),
  "\n# Saison en cours, station par station\n",
  chunk("if (!is.null(sh) && length(postes_saison)) meteo_plot_snow_season(sh, postes_saison, ncol = 2)",
        5, "max(4, 1.9 * ceiling(length(postes_saison) / 2) + 1.5)"),
  "\n# Toutes les stations\n",
  chunk("if (!is.null(snow)) meteo_snow_table(snow, with_massif = FALSE)"),
  footer))

# --- neige-historique.qmd : tous les hivers -------------------------------------
write_qmd("neige-historique", paste0(
  yaml("Météo — Enneigement : historique"),
  setup("saisons <- meteo_snow_seasons()"),
  '
Résumé de chaque hiver pour les postes Météo-France de montagne, à partir des données quotidiennes depuis 1950 (hauteur de neige au sol à 6h). Un hiver est retenu s\'il a au moins 100 jours mesurés du 1er décembre au 31 mars. Mis à jour une fois par an (`data/meteo/_neige_normales.R`).
', "\n", snow_links,
  "\n# Flaine depuis 1973\n",
  chunk('meteo_plot_snow_history(saisons, "74014400")', 5, 7),
  "\n# Chamonix\n",
  chunk('meteo_plot_snow_history(saisons, "74056001")', 5, 7),
  "\n# Tous les postes, hiver par hiver\n",
  chunk("meteo_plot_snow_history_heatmap(saisons)", 6, "0.14 * dplyr::n_distinct(meteo_snow_long_records(saisons)$poste) + 2.5"),
  "\n# Tableau\n",
  chunk("meteo_snow_seasons_table(saisons)"),
  footer))

# --- stations.qmd : toutes les stations meteo60, hier ---------------------------
write_qmd("stations", paste0(
  yaml("Météo — Toutes les stations, hier"),
  setup("d <- meteo_all_stations(Sys.Date() - 1)"),
  chunk('cat("Relevés du ", format(Sys.Date() - 1, "%A %d %B %Y"), " pour ", nrow(d), " stations Météo-France.\\n\\n", meteo_extremes_md(d), sep = "")', asis = TRUE),
  "\n# Toutes les stations\n",
  chunk('meteo_reactable(d, page_size = 25, columns = list(
  Dépt = reactable::colDef(maxWidth = 60),
  Station = reactable::colDef(minWidth = 130)))'),
  footer))

# --- station_list.qmd : liste Météo-France des stations temps réel -------------
write_qmd("station_list", paste0(
  yaml("Météo — Liste des stations Météo-France"),
  setup('load(here::here("data", "meteo", "station_list.RData"))
sl <- station_list |>
  dplyr::transmute(
    Station = stringr::str_to_title(.data[[names(station_list)[4]]]),
    Dépt = substr(`NUM_POSTE / NUMER_STA`, 1, 2),
    `Id OMM` = Id_OMM, `N° poste` = `NUM_POSTE / NUMER_STA`,
    `Altitude m` = as.numeric(`ALTITUDE / ELEVATION`),
    Ouverture = as.Date(`DATE OUVERTURE / DATA SERIES START`, "%Y%m%d"),
    Type = `TYPE POSTE / STATION TYPE`
  ) |>
  dplyr::arrange(Dépt, Station)'),
  '
Liste des stations temps réel publiée par Météo-France (juillet 2014, `station_list.R`). L\'identifiant meteo60 d\'une station est son **Id OMM** s\'il existe, sinon son **N° poste** (ex. Samoëns : 74258002).

**Type de poste**

- **0** : stations synoptiques Radome, temps réel, expertise à J+1
- **1** : stations Radome du Réseau Régional Auto (RRA), temps réel, expertise à J+1
- **2** : stations automatiques non Radome, temps réel, expertise à J+1
- **3** : stations automatiques non Radome, temps réel, expertise à J+2

# Stations OMM
',
  chunk('meteo_reactable(dplyr::filter(sl, !is.na(`Id OMM`)), page_size = 25)'),
  "\n# Toutes les stations\n",
  chunk("meteo_reactable(sl, page_size = 25)"),
  footer))

# --- redirections ----------------------------------------------------------------
purrr::iwalk(redirects, \(to, from) write_qmd(from, sprintf('---
title: "Météo"
include-in-header:
  text: \'<meta http-equiv="refresh" content="0; url=%s"><link rel="canonical" href="https://fgeerolf.com/data/meteo/%s">\'
---

Cette page a déménagé : [%s](%s).
', to, to, to, to)))
