# Graphiques interactifs partagés par les pages thèmes (data/*.qmd compilées en
# CI) : une fonction par graphique, réutilisée d'une page à l'autre (chômage sur
# chomage, emploi, conjoncture, macro-france...). Données : petites séries CSV
# de data/_series/ (theme_series(), _rinit.R), exportées en local par
# data/_theme_series.R ; dessin : hover_lines() / hover_bars() (theme_hover.R).
#
#   source(here::here("code", "theme_charts.R"))
#   hc_chomage()            # dans un chunk de la page

source(here::here("code", "theme_hover.R"))

hc_long <- function(df, labels) {
  df <- df[, c("date", names(labels))]
  names(df) <- c("date", unname(labels))
  tidyr::pivot_longer(df, -date, names_to = "series")
}
hc_since <- function(df, since) dplyr::filter(df, date >= as.Date(since))

hc_src <- c(
  enquete_emploi = "Source : Insee, enquête Emploi, France hors Mayotte, données CVS.",
  emploi = "Source : Insee, estimations d'emploi salarié, données CVS, en fin de trimestre.",
  cnt = "Source : Insee, comptes nationaux trimestriels (base 2020), données CVS-CJO.",
  ipc = "Source : Insee, indices des prix à la consommation, base 2025.")

# Indice des prix moyen par trimestre (trimestres complets).
hc_ipc_q <- function() {
  theme_series("insee-ipc") |>
    dplyr::mutate(date = quarter_start(date)) |>
    dplyr::group_by(date) |>
    dplyr::summarise(n = dplyr::n(), ipc = mean(ipc), .groups = "drop") |>
    dplyr::filter(n == 3) |> dplyr::select(-n)
}

# --- Chômage, emploi ---------------------------------------------------------

hc_chomage <- function(since = "1975-01-01") {
  theme_series("chomage") |> hc_since(since) |>
    hc_long(c(ensemble = "Ensemble", femmes = "Femmes", hommes = "Hommes")) |>
    hover_lines(c(Ensemble = "#2c3e50", Femmes = "#D1495B", Hommes = "#3B8EA5"),
                ylab = "% de la population active", sign = FALSE, caption = hc_src[["enquete_emploi"]])
}

hc_chomage_age <- function(since = "2003-01-01") {
  theme_series("chomage") |> hc_since(since) |>
    hc_long(c(moins_25 = "15-24 ans", de_25_49 = "25-49 ans", plus_50 = "50 ans ou plus", ensemble = "Ensemble")) |>
    hover_lines(c(`15-24 ans` = "#D1495B", `25-49 ans` = "#3B8EA5", `50 ans ou plus` = "#1B998B", Ensemble = "#2c3e50"),
                ylab = "% de la population active", sign = FALSE, caption = hc_src[["enquete_emploi"]])
}

hc_emploi_rebase <- function(labels, colors, since, base) {
  theme_series("emploi-salarie") |> hc_since(since) |> hc_long(labels) |>
    dplyr::group_by(series) |> dplyr::mutate(value = rebase(value, date, base)) |> dplyr::ungroup() |>
    hover_lines(colors, ylab = paste("Base 100 au", hover_period(as.Date(base), 91)), unit = "", sign = FALSE,
                zero = FALSE, ref = 100, caption = hc_src[["emploi"]])
}

hc_emploi <- function(since = "2015-01-01", base = "2019-10-01")
  hc_emploi_rebase(c(total = "Ensemble", prive = "Privé", public = "Public"),
                   c(Ensemble = "#2c3e50", `Privé` = "#3B8EA5", Public = "#D1495B"), since, base)

hc_emploi_secteurs <- function(since = "2015-01-01", base = "2019-10-01")
  hc_emploi_rebase(c(industrie = "Industrie", construction = "Construction",
                     tertiaire_marchand = "Tertiaire marchand", interim = "Intérim"),
                   c(Industrie = "#3B8EA5", Construction = "#F0A202", `Tertiaire marchand` = "#1B998B",
                     `Intérim` = "#D1495B"), since, base)

# --- Conjoncture, PIB --------------------------------------------------------

hc_pib <- function(since = "2022-01-01") {
  theme_series("pib") |> hc_since(since) |>
    hc_long(c(pib = "PIB", consommation = "Consommation", fbcf = "Investissement", stocks = "Stocks",
              solde_exterieur = "Commerce extérieur")) |>
    hover_bars(c(Consommation = "#3B8EA5", Investissement = "#1B998B", Stocks = "#F0A202",
                 `Commerce extérieur` = "#D1495B"), total = "PIB", ylab = "Évolution trimestrielle",
               caption = "Points noirs : PIB en volume, sur un trimestre (%). Barres : contributions. Source : Insee, comptes trimestriels.")
}

hc_climat <- function(since = "2010-01-01") {
  theme_series("conjoncture") |> hc_since(since) |>
    hc_long(c(climat_affaires = "Climat des affaires", climat_emploi = "Climat de l'emploi")) |>
    hover_lines(c(`Climat des affaires` = "#2c3e50", `Climat de l'emploi` = "#1B998B"),
                ylab = "Indicateur", unit = "", digits = 0, sign = FALSE, zero = FALSE,
                ref = 100, ref_label = "Moyenne de long terme",
                caption = "Source : Insee, enquêtes de conjoncture, tous secteurs.")
}

hc_ipi <- function(since = "2015-01-01") {
  theme_series("conjoncture") |> hc_since(since) |>
    hc_long(c(ipi_industrie = "Industrie", ipi_manufacturiere = "Industrie manufacturière")) |>
    hover_lines(c(Industrie = "#2c3e50", `Industrie manufacturière` = "#3B8EA5"),
                ylab = "Base 100 en 2021", unit = "", sign = FALSE, zero = FALSE, ref = 100,
                caption = "Indice CVS-CJO. Source : Insee, indice de la production industrielle.")
}

hc_inflation <- function(since = "2000-01-01", core = TRUE) {
  d <- theme_series("insee-ipc") |> dplyr::arrange(date) |>
    dplyr::transmute(date, ipch = yoy(ipch), ipc = yoy(ipc), sj = yoy(sous_jacent)) |> hc_since(since)
  lab <- c(ipch = "IPCH", ipc = "IPC", sj = "Sous-jacente")
  if (!core) lab <- lab[1:2]
  hover_lines(hc_long(d, lab), c(IPCH = "#7A57FF", IPC = "#2c3e50", `Sous-jacente` = "#F0A202")[unname(lab)],
              ylab = "Glissement annuel", ref = 2, ref_label = "Cible de 2 % (IPCH)", caption = hc_src[["ipc"]])
}

# --- Salaires, pouvoir d'achat, épargne --------------------------------------

hc_salaires <- function(since = "2010-01-01") {
  theme_series("salaires") |> dplyr::left_join(hc_ipc_q(), by = "date") |> dplyr::arrange(date) |>
    dplyr::transmute(date, smpt = yoy_q(smpt), smb = yoy_q(smb), ipc = yoy_q(ipc)) |> hc_since(since) |>
    hc_long(c(smpt = "Salaire moyen par tête (SMPT)", smb = "Salaire mensuel de base (SMB)", ipc = "Prix (IPC)")) |>
    hover_lines(c(`Salaire moyen par tête (SMPT)` = "#2c3e50", `Salaire mensuel de base (SMB)` = "#1B998B",
                  `Prix (IPC)` = "#D1495B"), ylab = "Glissement sur un an",
                caption = "Sources : Insee (SMPT, comptes trimestriels ; IPC, moyenne trimestrielle), Dares (SMB).")
}

hc_salaires_reels <- function(base = "2019-10-01") {
  theme_series("salaires") |> dplyr::left_join(hc_ipc_q(), by = "date") |>
    hc_since(base) |> dplyr::filter(!is.na(ipc)) |>
    dplyr::transmute(date, smpt = rebase(smpt / ipc, date, base), smb = rebase(smb / ipc, date, base)) |>
    hc_long(c(smpt = "Salaire moyen par tête réel", smb = "Salaire de base réel")) |>
    hover_lines(c(`Salaire moyen par tête réel` = "#2c3e50", `Salaire de base réel` = "#1B998B"),
                ylab = paste("Base 100 au", hover_period(as.Date(base), 91)), unit = "", sign = FALSE,
                zero = FALSE, ref = 100, caption = "Salaires déflatés par l'IPC (moyenne trimestrielle). Sources : Insee, Dares.")
}

hc_pouvoir_achat <- function(since = "2015-01-01") {
  theme_series("pouvoir-achat") |> dplyr::arrange(date) |>
    dplyr::mutate(dplyr::across(c(rdb, prix, pouvoir_achat, pouvoir_achat_uc), cum4)) |> hc_since(since) |>
    hc_long(c(rdb = "Revenu disponible brut", prix = "Prix de la consommation",
              pouvoir_achat = "Pouvoir d'achat", pouvoir_achat_uc = "Pouvoir d'achat par UC")) |>
    hover_lines(c(`Revenu disponible brut` = "#191919", `Prix de la consommation` = "#D1495B",
                  `Pouvoir d'achat` = "#2c3e50", `Pouvoir d'achat par UC` = "#1B998B"),
                ylab = "Glissement sur un an", caption = paste("UC : unité de consommation.", hc_src[["cnt"]]))
}

hc_epargne <- function(since = "1990-01-01") {
  theme_series("pouvoir-achat") |> hc_since(since) |>
    hc_long(c(taux_epargne = "Taux d'épargne", taux_epargne_fin = "Taux d'épargne financière")) |>
    hover_lines(c(`Taux d'épargne` = "#2c3e50", `Taux d'épargne financière` = "#1B998B"),
                ylab = "% du revenu disponible brut", sign = FALSE, caption = hc_src[["cnt"]])
}

# --- Logement ----------------------------------------------------------------

hc_prix_logements <- function(since = "2000-01-01") {
  theme_series("logement-prix-loyers") |> hc_since(since) |>
    hc_long(c(prix_france = "France, ensemble", prix_france_appart = "France, appartements",
              prix_paris_appart = "Paris, appartements")) |>
    hover_lines(c(`France, ensemble` = "#2c3e50", `France, appartements` = "#3B8EA5", `Paris, appartements` = "#D1495B"),
                ylab = "Base 100 en 2015", unit = "", sign = FALSE, zero = FALSE, ref = 100,
                caption = "Logements anciens, données CVS. Source : Insee, notaires.")
}

hc_loyers <- function(since = "2005-01-01") {
  theme_series("logement-prix-loyers") |> dplyr::arrange(date) |>
    dplyr::transmute(date, irl = yoy_q(irl), libre = yoy_q(loyer_libre), social = yoy_q(loyer_social)) |>
    hc_since(since) |>
    hc_long(c(irl = "Indice de référence des loyers (IRL)", libre = "Loyers, secteur libre", social = "Loyers, secteur social")) |>
    hover_lines(c(`Indice de référence des loyers (IRL)` = "#2c3e50", `Loyers, secteur libre` = "#3B8EA5",
                  `Loyers, secteur social` = "#1B998B"),
                ylab = "Glissement sur un an", caption = "France métropolitaine. Source : Insee, IRL et indices des loyers d'habitation.")
}

hc_taux_credit <- function(since = "2010-01-01") {
  theme_series("credit-habitat") |> hc_since(since) |>
    hc_long(c(taux = "Taux des crédits nouveaux à l'habitat", taux_depot_bce = "Taux de la facilité de dépôt (BCE)")) |>
    hover_lines(c(`Taux des crédits nouveaux à l'habitat` = "#003399", `Taux de la facilité de dépôt (BCE)` = "#E6A800"),
                ylab = "%", sign = FALSE, digits = 2,
                caption = "Crédits nouveaux à l'habitat des ménages ; taux de dépôt en fin de mois. Sources : Banque de France, BCE.")
}

hc_credit_volumes <- function(since = "2005-01-01") {
  d <- theme_series("credit-habitat") |> dplyr::arrange(date) |>
    dplyr::transmute(date, production = roll_sum(production_hr, 12), encours = yoy(encours)) |> hc_since(since)
  list(
    production = hover_lines(hc_long(d, c(production = "Crédits nouveaux, hors renégociations")),
                             c(`Crédits nouveaux, hors renégociations` = "#003399"),
                             ylab = "Md€, cumul sur 12 mois", unit = " Md€", digits = 0, sign = FALSE,
                             caption = "Source : Banque de France, crédits nouveaux à l'habitat des ménages."),
    encours = hover_lines(hc_long(d, c(encours = "Encours de crédits à l'habitat")),
                          c(`Encours de crédits à l'habitat` = "#003399"),
                          ylab = "Glissement sur un an", caption = "Source : Banque de France, encours de crédits à l'habitat des ménages."))
}
hc_production_credit <- function(since = "2005-01-01") hc_credit_volumes(since)$production
hc_encours_credit <- function(since = "2005-01-01") hc_credit_volumes(since)$encours

# --- Finances publiques ------------------------------------------------------

hc_dette <- function(since = "1995-01-01") {
  theme_series("finances-publiques") |> hc_since(since) |> dplyr::filter(!is.na(dette_pib)) |>
    hc_long(c(dette_pib = "Dette publique (Maastricht)")) |>
    hover_lines(c(`Dette publique (Maastricht)` = "#2c3e50"), ylab = "% du PIB", sign = FALSE,
                caption = "Fin de trimestre, base 2020. Source : Insee, dette trimestrielle des APU.")
}

hc_apu <- function(since = "1980-01-01") {
  theme_series("finances-publiques") |> hc_since(since) |>
    dplyr::mutate(solde = recettes - depenses) |>
    hc_long(c(depenses = "Dépenses", recettes = "Recettes", solde = "Solde")) |>
    hover_lines(c(`Dépenses` = "#D1495B", Recettes = "#2c3e50", Solde = "#F0A202"),
                ylab = "% du PIB", sign = FALSE, caption = paste("Administrations publiques.", hc_src[["cnt"]]))
}

# --- Démographie -------------------------------------------------------------

hc_naissances_deces <- function(since = "1995-01-01") {
  theme_series("naissances-deces") |> dplyr::arrange(date) |>
    dplyr::mutate(naissances = roll_sum(naissances, 12) / 1000, deces = roll_sum(deces, 12) / 1000) |>
    hc_since(since) |>
    hc_long(c(naissances = "Naissances", deces = "Décès")) |>
    hover_lines(c(Naissances = "#1B998B", `Décès` = "#2c3e50"), ylab = "Milliers, cumul sur 12 mois",
                unit = "", digits = 1, sign = FALSE, zero = FALSE,
                caption = "France (y c. Mayotte depuis 2014), derniers mois provisoires. Source : Insee, état civil.")
}
