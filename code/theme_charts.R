# Graphiques interactifs partagés par les pages thèmes (data/*.qmd compilées en
# CI) : une fonction par graphique, réutilisée d'une page à l'autre (chômage sur
# chomage, emploi, conjoncture, macro-france...). Données : petites séries CSV
# de data/_series/ (theme_series(), _rinit.R), exportées en local par
# data/_theme_series.R ; dessin : hover_lines() / hover_bars() (theme_hover.R).
#
#   source(here::here("code", "theme_charts.R"))
#   hc_chomage()            # dans un chunk de la page

source(here::here("code", "theme_hover.R"))

tr <- function(fr, en) if (hover_en()) en else fr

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

# IPCH (indice harmonisé, prix_q : moyenne du trimestre ; prix_fin : dernier mois,
# pour les salaires de base relevés en fin de trimestre), trimestres complets.
hc_ipch_q <- function() {
  theme_series("insee-ipc") |>
    dplyr::arrange(date) |> dplyr::mutate(date = quarter_start(date)) |>
    dplyr::group_by(date) |>
    dplyr::summarise(n = dplyr::n(), prix_q = mean(ipch), prix_fin = dplyr::last(ipch), .groups = "drop") |>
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
  lab <- c(ipch = tr("IPCH", "HICP"), ipc = tr("IPC", "CPI"), sj = tr("Sous-jacente", "Core"))
  if (!core) lab <- lab[1:2]
  hover_lines(hc_long(d, lab), stats::setNames(c("#7A57FF", "#2c3e50", "#F0A202"), c(lab, tr("Sous-jacente", "Core"))[1:3])[unname(lab)],
              ylab = tr("Glissement annuel", "Year-on-year"), ref = 2,
              ref_label = tr("Cible de 2 % (IPCH)", "2% target (HICP)"),
              caption = tr(hc_src[["ipc"]], "Source: Insee, consumer price indices, base 2025."))
}

# Écart IPCH - IPC (points de glissement annuel).
hc_ipch_ipc_gap <- function(since = "1997-01-01") {
  lab <- tr("Écart IPCH - IPC", "HICP minus CPI")
  theme_series("insee-ipc") |> dplyr::arrange(date) |>
    dplyr::transmute(date, gap = yoy(ipch) - yoy(ipc)) |> hc_since(since) |>
    hc_long(stats::setNames(lab, "gap")) |>
    hover_lines(stats::setNames("#7A57FF", lab), ylab = tr("Points de pourcentage", "Percentage points"),
                unit = tr(" pt", " pp"), caption = tr(hc_src[["ipc"]], "Source: Insee, consumer price indices, base 2025."))
}

# --- Salaires, pouvoir d'achat, épargne --------------------------------------

hc_salaires <- function(since = "2010-01-01") {
  theme_series("salaires") |> dplyr::left_join(hc_ipc_q(), by = "date") |> dplyr::arrange(date) |>
    dplyr::left_join(hc_ipch_q(), by = "date") |>
    dplyr::transmute(date, smpt = yoy_q(smpt), smb = yoy_q(smb), ipch = yoy_q(prix_q), ipc = yoy_q(ipc)) |> hc_since(since) |>
    hc_long(c(smpt = "Salaire moyen par tête (SMPT)", smb = "Salaire mensuel de base (SMB)",
              ipch = "Prix (IPCH)", ipc = "Prix (IPC)")) |>
    hover_lines(c(`Salaire moyen par tête (SMPT)` = "#2c3e50", `Salaire mensuel de base (SMB)` = "#1B998B",
                  `Prix (IPCH)` = "#D1495B", `Prix (IPC)` = "#F0A202"), ylab = "Glissement sur un an",
                caption = "Sources : Insee (SMPT, comptes trimestriels ; IPC et IPCH, moyenne trimestrielle), Dares (SMB).")
}

# Salaires réels déflatés par l'IPCH. SMB : série longue de la Dares, derniers
# trimestres provisoires compris (cles-dares-t, même série que les chiffres clés).
hc_sal_ipch <- function() {
  theme_series("cles-dares-t") |> dplyr::select(date, smb = smb.FR) |>
    dplyr::full_join(theme_series("salaires") |> dplyr::select(date, smpt), by = "date") |>
    dplyr::inner_join(hc_ipch_q(), by = "date") |> dplyr::arrange(date) |>
    dplyr::transmute(date, smb = smb / prix_fin, smpt = smpt / prix_q)
}
hc_sal_ipch_note <- paste0("Salaires bruts déflatés par l'IPCH (SMB : dernier mois du trimestre ; SMPT : moyenne du trimestre).\n",
                           "SMPT 2020-2021 : effet de l'activité partielle. Sources : Dares (SMB), Insee (SMPT, IPCH).")

# smpt = FALSE : salaire de base seul (le creux du SMPT en 2020 écrase l'échelle).
hc_salaires_reels_ipch <- function(since = "1999-01-01", base = "2019-10-01", smpt = TRUE) {
  lab <- c(smb = "Salaire mensuel de base réel", smpt = "Salaire moyen par tête réel")
  hc_sal_ipch() |> hc_since(since) |>
    dplyr::mutate(dplyr::across(c(smb, smpt), ~ rebase(.x, date, base))) |>
    hc_long(if (smpt) lab else lab["smb"]) |>
    hover_lines(c(`Salaire mensuel de base réel` = "#1B998B", `Salaire moyen par tête réel` = "#2c3e50")[if (smpt) 1:2 else 1],
                ylab = paste("Base 100 au", hover_period(as.Date(base), 91)), unit = "", sign = FALSE,
                zero = FALSE, ref = 100, caption = if (smpt) hc_sal_ipch_note else
                  "SMB brut, déflaté par l'IPCH du dernier mois du trimestre. Sources : Dares (SMB), Insee (IPCH).")
}

# Gain ou perte sur un an du salaire mensuel de base réel.
hc_smb_reel_gl <- function(since = "2010-01-01") {
  d <- hc_sal_ipch()   # date alignée par mois, pas par rang : un trimestre peut manquer
  d |> dplyr::transmute(date, gl = 100 * (smb / smb[match(lubridate::`%m-%`(date, lubridate::years(1)), date)] - 1)) |>
    hc_since(since) |> hc_long(c(gl = "Salaire mensuel de base réel")) |>
    hover_bars(c(`Salaire mensuel de base réel` = "#1B998B"), ylab = "Évolution sur un an", unit = " %",
               caption = paste0("SMB déflaté par l'IPCH du dernier mois du trimestre. T1 2020 : salaires non disponibles.\n",
                                "Sources : Dares (SMB), Insee (IPCH)."))
}

# Salaire net moyen et Smic net réels, moyennes annuelles (années complètes).
hc_salaires_nets_reels <- function(since = "2006-01-01") {
  an <- function(d) as.Date(paste0(format(d, "%Y"), "-01-01"))
  annuel <- function(df) df |> dplyr::filter(!is.na(v)) |> dplyr::group_by(date = an(date)) |>
    dplyr::summarise(n = dplyr::n(), v = mean(v), .groups = "drop") |> dplyr::filter(n == 12) |> dplyr::select(date, v)
  prix <- theme_series("insee-ipc") |> dplyr::transmute(date, v = ipch) |> annuel() |> dplyr::rename(ipch = v)
  smic <- theme_series("insee-cles-m") |> dplyr::transmute(date, v = smic_net) |> annuel() |> dplyr::rename(smic = v)
  theme_series("insee-cles-a") |> dplyr::select(date, net = salaire_net) |>
    dplyr::inner_join(prix, by = "date") |> dplyr::left_join(smic, by = "date") |> hc_since(since) |>
    dplyr::transmute(date, net = rebase(net / ipch, date, since), smic = rebase(smic / ipch, date, since)) |>
    hc_long(c(net = "Salaire net moyen réel", smic = "Smic net réel")) |>
    hover_lines(c(`Salaire net moyen réel` = "#2c3e50", `Smic net réel` = "#D1495B"),
                ylab = paste("Base 100 en", format(as.Date(since), "%Y")), unit = "", sign = FALSE, zero = FALSE, ref = 100,
                caption = paste0("Moyennes annuelles, déflatées par l'IPCH. Salaire net : secteur privé, équivalent temps plein.\n",
                                 "Smic : 35 heures par semaine. Source : Insee."))
}

# Phrase de synthèse, recalculée à chaque compilation (même trimestre d'une année à l'autre).
salaire_reel_phrase <- function() {
  d <- hc_sal_ipch() |> dplyr::filter(!is.na(smb))
  if (exists("theme_series_seen")) theme_series_seen$names <- NULL
  z <- d[nrow(d), ]
  ev <- function(n) 100 * (z$smb / d$smb[match(lubridate::`%m-%`(z$date, lubridate::years(n)), d$date)] - 1)
  dit <- function(x) if (is.na(x)) "non disponible" else if (round(x, 1) == 0) "stable" else
    paste0("en ", if (x > 0) "hausse" else "baisse", " de ", hover_num(abs(x), 1, " %"))
  cat(sprintf("Au %s, le salaire mensuel de base corrigé des prix (IPCH) est **%s sur un an** et **%s sur dix ans**.\n\n",
              hover_period(z$date, 91), dit(ev(1)), dit(ev(10))))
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

# --- Pouvoir d'achat : page vitrine (salaire, tous revenus, écart) ------------

# Pouvoir d'achat du salaire et pouvoir d'achat tous revenus, base 100 en 1995.
# Salaires : série de l'article « Mesurer l'évolution des salaires » (salaire-poste.csv).
# Tous revenus : moyenne annuelle de l'indice trimestriel de l'Insee, années complètes.
hc_salaire_tous_revenus <- function(base = "1995-01-01") {
  lab <- c(tous = "Tous revenus (Insee)", net = "Salaire net moyen, privé",
           prive = "À poste donné, privé", etat = "À poste donné, État")
  tous <- theme_series("insee-cles-t") |> dplyr::filter(!is.na(pouvoir_achat_uc)) |>
    dplyr::group_by(date = as.Date(paste0(format(date, "%Y"), "-01-01"))) |>
    dplyr::summarise(n = dplyr::n(), tous = mean(pouvoir_achat_uc), .groups = "drop") |>
    dplyr::filter(n == 4) |> dplyr::select(-n)
  theme_series("salaire-poste") |> dplyr::left_join(tous, by = "date") |> dplyr::arrange(date) |> hc_since(base) |>
    dplyr::transmute(date, tous = rebase(tous, date, base), net = rebase(net_prive_ipch, date, base),
                     prive = rebase(prive_ipch, date, base), etat = rebase(etat_ipch, date, base))  |>
    hc_long(lab) |>
    hover_lines(stats::setNames(c("#2c3e50", "#3B8EA5", "#1B998B", "#D1495B"), lab),
                ylab = paste("Base 100 en", format(as.Date(base), "%Y")), unit = "", sign = FALSE, zero = FALSE, ref = 100,
                caption = paste0("Salaires nets déflatés par l'IPCH. Tous revenus : revenu disponible brut par unité de consommation, déflateur de l'Insee.\n",
                                 "À poste donné : structure constante, estimée pour le privé en 2022 et 2024, pour l'État de 2021 à 2023.\n",
                                 "Sources : Insee, DGAFP, calculs de l'auteur."))
}

# Évolution cumulée (%) entre deux années d'une série annuelle de salaire-poste.csv ou de l'indicateur de l'Insee.
pa_cumul <- function(serie, debut, fin) {
  d <- if (serie == "tous") theme_series("insee-cles-t") |> dplyr::rename(v = pouvoir_achat_uc) else
    dplyr::rename(theme_series("salaire-poste"), v = dplyr::all_of(serie))
  if (exists("theme_series_seen")) theme_series_seen$names <- NULL
  m <- function(a) mean(d$v[format(d$date, "%Y") == a])
  x <- 100 * (m(fin) / m(debut) - 1)
  paste0(if (x > 0) "+" else "\u2212", hover_num(abs(x), 0), if (hover_en()) "%" else "\u00a0%")
}

# Hausse cumulée d'une série de loyers depuis une date, et dernier trimestre commun.
loyers_cumul <- function(serie, base = "2019-10-01") {
  d <- theme_series("logement-prix-loyers") |> dplyr::filter(!is.na(irl), !is.na(loyer_libre)) |> dplyr::arrange(date)
  if (exists("theme_series_seen")) theme_series_seen$names <- NULL
  if (serie == "date") return(hover_period(max(d$date), 91))
  paste0(hover_num(100 * (dplyr::last(d[[serie]]) / d[[serie]][d$date == as.Date(base)] - 1), 1), if (hover_en()) "%" else "\u00a0%")
}

# Pouvoir d'achat par UC, avec et sans les revenus de la propriété (article pouvoir-achat-2025).
hc_pa_hors_propriete <- function() {
  theme_series("pouvoir-achat-hors-propriete") |>   # depuis 2000
    dplyr::mutate(dplyr::across(c(tous_revenus, hors_propriete), ~ rebase(.x, date, "2000-01-01"))) |>
    hc_long(c(tous_revenus = "Tous revenus", hors_propriete = "Hors revenus de la propriété")) |>
    hover_lines(c(`Tous revenus` = "#2c3e50", `Hors revenus de la propriété` = "#1B998B"),
                ylab = "Base 100 en 2000", unit = "", sign = FALSE, zero = FALSE, ref = 100,
                caption = paste0("Par unité de consommation. 2026 : prévision de l'Insee (septembre 2026).\nHors revenus de la propriété : intérêts, dividendes et assurance-vie, nets des intérêts versés, services bancaires imputés neutralisés.\n",
                                 "Sources : Insee, comptes nationaux (base 2020) ; Eurostat ; calculs de l'auteur."))
}

# Trois mesures de la hausse des prix, moyennes annuelles, base 100 en 1996.
hc_trois_prix <- function(base = "1996-01-01") {
  lab <- c(ipch = "IPCH", ipc = "IPC", deflateur = "Déflateur de la consommation")
  hc_prix_annuels() |> dplyr::mutate(dplyr::across(-date, ~ rebase(.x, date, base))) |> hc_long(lab) |>
    hover_lines(stats::setNames(c("#7A57FF", "#F0A202", "#2c3e50"), lab), ylab = paste("Base 100 en", format(as.Date(base), "%Y")),
                unit = "", sign = FALSE, zero = FALSE, ref = 100, caption = "Moyennes annuelles, France. Source : Insee.")
}
hc_prix_annuels <- function() {
  ipch <- theme_series("insee-ipc") |> dplyr::group_by(date = as.Date(paste0(format(date, "%Y"), "-01-01"))) |>
    dplyr::summarise(n = dplyr::n(), ipch = mean(ipch), .groups = "drop") |> dplyr::filter(n == 12) |> dplyr::select(-n)
  theme_series("prix-ipc-deflateur") |> dplyr::inner_join(ipch, by = "date")
}

# Indice de référence des loyers et indices des loyers de l'Insee, base 100 au T4 2019.
hc_loyers_cumul <- function(since = "2009-10-01", base = "2019-10-01") {
  lab <- c(irl = "Indice de référence (IRL)", loyer_social = "Loyers, secteur social", loyer_libre = "Loyers, secteur libre")
  theme_series("logement-prix-loyers") |> hc_since(since) |>
    dplyr::mutate(dplyr::across(c(irl, loyer_social, loyer_libre), ~ rebase(.x, date, base))) |> hc_long(lab) |>
    hover_lines(stats::setNames(c("#2c3e50", "#1B998B", "#3B8EA5"), lab), ylab = paste("Base 100 au", hover_period(as.Date(base), 91)),
                unit = "", sign = FALSE, zero = FALSE, ref = 100,
                caption = "France métropolitaine. Source : Insee, IRL et indices des loyers d'habitation.")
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
  lab <- c(naissances = tr("Naissances", "Births"), deces = tr("Décès", "Deaths"))
  theme_series("naissances-deces") |> dplyr::arrange(date) |>
    dplyr::mutate(naissances = roll_sum(naissances, 12) / 1000, deces = roll_sum(deces, 12) / 1000) |>
    hc_since(since) |> hc_long(lab) |>
    hover_lines(stats::setNames(c("#1B998B", "#2c3e50"), lab),
                ylab = tr("Milliers, cumul sur 12 mois", "Thousands, last 12 months"),
                unit = "", digits = 1, sign = FALSE, zero = FALSE,
                caption = tr("France (y c. Mayotte depuis 2014), derniers mois provisoires. Source : Insee, état civil.",
                             "France (incl. Mayotte since 2014), latest months provisional. Source: Insee, civil registration."))
}

# --- Europe et international -------------------------------------------------

# Libellés et couleurs des pays.
hc_geo <- function(codes) {
  fr <- c(U2 = "Zone euro", XM = "Zone euro", EA21 = "Zone euro", FR = "France", DE = "Allemagne", IT = "Italie",
          ES = "Espagne", NL = "Pays-Bas", US = "États-Unis", GB = "Royaume-Uni", JP = "Japon")
  en <- c(U2 = "Euro area", XM = "Euro area", EA21 = "Euro area", FR = "France", DE = "Germany", IT = "Italy",
          ES = "Spain", NL = "Netherlands", US = "United States", GB = "United Kingdom", JP = "Japan")
  unname((if (hover_en()) en else fr)[codes])
}
hc_geo_col <- c(U2 = "#2c3e50", XM = "#2c3e50", EA21 = "#2c3e50", FR = "#0055A4", DE = "#F0A202", IT = "#1B998B",
                ES = "#D1495B", NL = "#FF7F0E", US = "#7A57FF", GB = "#8D6A9F", JP = "#E377C2")
hc_geo_lines <- function(df, codes, ...) {
  lab <- stats::setNames(hc_geo(codes), codes)
  hover_lines(hc_long(df, lab), stats::setNames(hc_geo_col[codes], lab), ...)
}
hc_yoy_lab <- function() tr("Glissement annuel", "Year-on-year")
hc_q_mean <- function(df) df |> dplyr::mutate(date = quarter_start(date)) |> dplyr::group_by(date) |>
  dplyr::summarise(dplyr::across(dplyr::everything(), ~ if (sum(!is.na(.x)) == 3) mean(.x) else NA_real_), .groups = "drop")

# IPCH, glissement annuel : France, zone euro, Allemagne, Italie, Espagne.
hc_ipch_pays <- function(since = "2019-01-01") {
  theme_series("ipch-pays") |> hc_since(since) |>
    hc_geo_lines(c("FR", "U2", "DE", "IT", "ES"), ylab = hc_yoy_lab(), ref = 2,
                 ref_label = tr("Cible de 2 %", "2% target"),
                 caption = tr("Source : BCE, IPCH, glissement annuel.", "Source: ECB, HICP, year-on-year."))
}

# Zone euro : ensemble, sous-jacente, services, alimentation.
hc_ipch_zone_euro <- function(since = "2015-01-01") {
  lab <- c(total = tr("Ensemble", "Headline"), core = tr("Sous-jacente", "Core"),
           services = "Services", food = tr("Alimentation", "Food"), energy = tr("Énergie", "Energy"))
  theme_series("ipch-zone-euro") |> hc_since(since) |> hc_long(lab[1:4]) |>
    hover_lines(stats::setNames(c("#2c3e50", "#F0A202", "#7A57FF", "#1B998B"), lab[1:4]),
                ylab = hc_yoy_lab(), ref = 2, ref_label = tr("Cible de 2 %", "2% target"),
                caption = tr("Sous-jacente : hors énergie, alimentation, alcool et tabac. Source : BCE, IPCH.",
                             "Core: excluding energy, food, alcohol and tobacco. Source: ECB, HICP."))
}

# États-Unis (CPI, PCE) et zone euro (IPCH), ensemble ou hors énergie et alimentation.
hc_us_ea <- function(since = "2015-01-01", core = FALSE) {
  us <- theme_series("us-mensuel") |> dplyr::arrange(date) |>
    dplyr::transmute(date, cpi = yoy(if (core) cpi_core else cpi), pce = yoy(if (core) pce_core else pce))
  ea <- if (core) theme_series("ipch-zone-euro") |> dplyr::transmute(date, ea = core)
        else theme_series("ipch-pays") |> dplyr::transmute(date, ea = U2)
  lab <- c(cpi = tr("États-Unis, CPI", "United States, CPI"), pce = tr("États-Unis, PCE", "United States, PCE"),
           ea = tr("Zone euro, IPCH", "Euro area, HICP"))
  if (core) lab <- c(cpi = tr("États-Unis, CPI sous-jacent", "United States, core CPI"),
                     pce = tr("États-Unis, PCE sous-jacent", "United States, core PCE"),
                     ea = tr("Zone euro, IPCH sous-jacent", "Euro area, core HICP"))
  dplyr::full_join(us, ea, by = "date") |> dplyr::arrange(date) |> hc_since(since) |> hc_long(lab) |>
    hover_lines(stats::setNames(c("#7A57FF", "#D1495B", "#2c3e50"), lab), ylab = hc_yoy_lab(), ref = 2,
                caption = tr(paste(if (core) "Hors énergie et alimentation (zone euro : aussi hors alcool et tabac)." else "",
                                   "Sources : BEA, BLS (via FRED), BCE."),
                             paste(if (core) "Excluding energy and food (euro area: also alcohol and tobacco)." else "",
                                   "Sources: BEA, BLS (via FRED), ECB.")))
}

# Inflation dans les grandes économies (BRI).
hc_inflation_monde <- function(since = "2019-01-01") {
  theme_series("inflation-monde") |> hc_since(since) |>
    hc_geo_lines(c("XM", "US", "GB", "JP", "FR", "DE"), ylab = hc_yoy_lab(), ref = 2,
                 caption = tr("Prix à la consommation. Source : BRI.", "Consumer prices. Source: BIS."))
}

# Taux de chômage par pays (Eurostat).
hc_chomage_pays <- function(since = "2000-01-01", codes = c("EA21", "FR", "DE", "IT", "ES", "US")) {
  theme_series("chomage-pays") |> hc_since(since) |>
    hc_geo_lines(codes, ylab = tr("% de la population active", "% of labour force"), sign = FALSE,
                 caption = tr("Données CVS. Source : Eurostat.", "Seasonally adjusted. Source: Eurostat."))
}

# PIB en volume, base 100 au T4 2019.
hc_pib_pays <- function(since = "2015-01-01", base = "2019-10-01") {
  d <- theme_series("pib-pays") |> hc_since(since)
  d <- dplyr::mutate(d, dplyr::across(-date, ~ rebase(.x, date, base)))
  hc_geo_lines(d, c("EA21", "FR", "DE", "IT", "ES"),
               ylab = tr(paste("Base 100 au", hover_period(as.Date(base), 91)), paste(hover_period(as.Date(base), 91), "= 100")),
               unit = "", sign = FALSE, zero = FALSE, ref = 100,
               caption = tr("PIB en volume, CVS-CJO. Source : Eurostat.", "Real GDP, seasonally and calendar adjusted. Source: Eurostat."))
}

# Prix des logements, glissement annuel.
hc_logement_pays <- function(since = "2010-01-01") {
  theme_series("prix-logements-pays") |> hc_since(since) |>
    hc_geo_lines(c("EA21", "FR", "DE", "IT", "ES", "NL"), ylab = hc_yoy_lab(),
                 caption = tr("Indice des prix des logements. Source : Eurostat.", "House price index. Source: Eurostat."))
}

# Taux des crédits immobiliers : zone euro, grands pays, États-Unis (30 ans fixe).
hc_taux_immo <- function(since = "2010-01-01") {
  d <- theme_series("taux-immobiliers-pays") |>
    dplyr::full_join(theme_series("us-mensuel") |> dplyr::select(date, US = mortgage30), by = "date") |>
    dplyr::arrange(date) |> hc_since(since)
  hc_geo_lines(d, c("U2", "FR", "DE", "IT", "ES", "US"), ylab = "%", sign = FALSE, digits = 2,
               caption = tr("Europe : crédits nouveaux à l'habitat (BCE). États-Unis : taux fixe à 30 ans (Freddie Mac, via FRED).",
                            "Europe: new housing loans (ECB). United States: 30-year fixed rate (Freddie Mac, via FRED)."))
}

# Anticipations d'inflation des consommateurs, zone euro (BCE CES).
hc_anticipations <- function() {
  lab <- c(y1 = tr("Dans 12 mois", "12 months ahead"), y3 = tr("Dans 3 ans", "3 years ahead"),
           y5 = tr("Dans 5 ans", "5 years ahead"))
  theme_series("anticipations-inflation") |> hc_long(lab) |>
    hover_lines(stats::setNames(c("#D1495B", "#2c3e50", "#1B998B"), lab), ylab = tr("Médiane, %", "Median, %"),
                ref = 2, sign = FALSE,
                caption = tr("Médiane pondérée. Source : BCE, enquête sur les anticipations des consommateurs (CES).",
                             "Weighted median. Source: ECB Consumer Expectations Survey (CES)."))
}

# États-Unis : anticipations de marché (5 ans dans 5 ans) et des ménages (Michigan, 1 an).
hc_us_anticipations <- function(since = "2010-01-01") {
  lab <- c(t5yifr = tr("Marchés : 5 ans dans 5 ans", "Markets: 5-year, 5-year forward"),
           mich = tr("Ménages (Michigan) : 1 an", "Consumers (Michigan): 1 year ahead"))
  theme_series("us-mensuel") |> hc_since(since) |> hc_long(lab) |>
    hover_lines(stats::setNames(c("#2c3e50", "#D1495B"), lab), ylab = "%", sign = FALSE, digits = 2, ref = 2,
                caption = tr("Moyenne mensuelle. Sources : Fed de St. Louis, université du Michigan (via FRED).",
                             "Monthly average. Sources: St. Louis Fed, University of Michigan (via FRED)."))
}

# États-Unis : croissance du PIB réel (rythme annualisé).
hc_us_pib <- function(since = "2015-01-01") {
  lab <- tr("PIB réel", "Real GDP")
  theme_series("us-trimestriel") |> hc_since(since) |> hc_long(stats::setNames(lab, "gdp")) |>
    hover_bars(stats::setNames("#3B8EA5", lab), ylab = tr("% en rythme annualisé", "% annualized"), unit = tr(" %", "%"),
               caption = tr("Évolution trimestrielle en rythme annualisé. Source : BEA, NIPA 1.1.1.",
                            "Quarter-on-quarter, annualized. Source: BEA, NIPA table 1.1.1."))
}

hc_us_chomage <- function(since = "2000-01-01") {
  lab <- tr("Taux de chômage", "Unemployment rate")
  theme_series("us-mensuel") |> hc_since(since) |> hc_long(stats::setNames(lab, "unrate")) |>
    hover_lines(stats::setNames("#7A57FF", lab), ylab = tr("% de la population active", "% of labour force"),
                sign = FALSE, caption = tr("Source : BLS (via FRED).", "Source: BLS (via FRED)."))
}

hc_us_inflation <- function(since = "2017-01-01") {
  lab <- c(cpi = "CPI", cpi_core = tr("CPI sous-jacent", "Core CPI"), pce = "PCE", pce_core = tr("PCE sous-jacent", "Core PCE"))
  theme_series("us-mensuel") |> dplyr::arrange(date) |>
    dplyr::mutate(dplyr::across(c(cpi, cpi_core, pce, pce_core), yoy)) |> hc_since(since) |> hc_long(lab) |>
    hover_lines(stats::setNames(c("#2c3e50", "#F0A202", "#D1495B", "#1B998B"), lab), ylab = hc_yoy_lab(), ref = 2,
                caption = tr("Sous-jacent : hors énergie et alimentation. Sources : BLS, BEA (via FRED).",
                             "Core: excluding food and energy. Sources: BLS, BEA (via FRED)."))
}

# États-Unis : salaires (ECI, salaire horaire moyen) et prix (CPI), sur un an.
hc_us_salaires <- function(since = "2010-01-01") {
  m <- theme_series("us-mensuel") |> dplyr::arrange(date) |> dplyr::transmute(date, ahe = yoy(ahe), cpi = yoy(cpi))
  q <- theme_series("us-trimestriel") |> dplyr::arrange(date) |> dplyr::transmute(date, eci = yoy_q(eci))
  lab <- c(eci = tr("Indice du coût de l'emploi, salaires", "Employment Cost Index, wages"),
           ahe = tr("Salaire horaire moyen, privé", "Average hourly earnings, private"), cpi = tr("Prix (CPI)", "Prices (CPI)"))
  dplyr::full_join(m, q, by = "date") |> dplyr::arrange(date) |> hc_since(since) |> hc_long(lab) |>
    hover_lines(stats::setNames(c("#2c3e50", "#1B998B", "#D1495B"), lab), ylab = hc_yoy_lab(),
                caption = tr("ECI trimestriel ; autres séries mensuelles. Source : BLS (via FRED).",
                             "ECI quarterly; other series monthly. Source: BLS (via FRED)."))
}

# Zone euro : salaires négociés et IPCH (moyenne trimestrielle), sur un an.
hc_ea_salaires <- function(since = "2005-01-01") {
  hicp <- theme_series("ipch-pays") |> dplyr::select(date, hicp = U2) |> hc_q_mean()
  lab <- c(total = tr("Salaires négociés", "Negotiated wages"),
           excl_oneoff = tr("Salaires négociés, hors primes exceptionnelles", "Negotiated wages, excl. one-off payments"),
           hicp = tr("Prix (IPCH)", "Prices (HICP)"))
  theme_series("salaires-negocies") |> dplyr::left_join(hicp, by = "date") |> hc_since(since) |> hc_long(lab) |>
    hover_lines(stats::setNames(c("#2c3e50", "#3B8EA5", "#D1495B"), lab), ylab = hc_yoy_lab(),
                caption = tr("Trimestriel. Source : BCE (salaires négociés, IPCH).", "Quarterly. Source: ECB (negotiated wages, HICP)."))
}

# --- Industrie ---------------------------------------------------------------

hc_ipi_covid <- function(since = "2018-01-01", base = "2020-02-01") {
  theme_series("industrie") |> hc_since(since) |>
    dplyr::transmute(date, ensemble = rebase(ensemble, date, base), manufacturiere = rebase(manufacturiere, date, base)) |>
    hc_long(c(ensemble = "Industrie", manufacturiere = "Industrie manufacturière")) |>
    hover_lines(c(Industrie = "#2c3e50", `Industrie manufacturière` = "#3B8EA5"),
                ylab = "Base 100 en février 2020", unit = "", sign = FALSE, zero = FALSE, ref = 100,
                caption = "Indice CVS-CJO. Source : Insee, indice de la production industrielle.")
}

hc_ipi_branches <- function(since = "2019-01-01") {
  lab <- c(agroalimentaire = "Agroalimentaire", equipements = "Équipements électriques",
           transport = "Matériels de transport", autres = "Autres produits",
           energie_eau = "Énergie, eau")
  theme_series("industrie") |> hc_since(since) |>
    dplyr::mutate(dplyr::across(-date, ~ 100 * .x / mean(.x[format(date, "%Y") == "2019"]))) |>
    hc_long(lab) |>
    hover_lines(stats::setNames(c("#1B998B", "#3B8EA5", "#D1495B", "#F0A202", "#7A57FF"), lab),
                ylab = "Base 100 en 2019", unit = "", sign = FALSE, zero = FALSE, ref = 100,
                caption = "Indice CVS-CJO, branches NAF A17. Source : Insee, indice de la production industrielle.")
}

hc_tuc <- function(since = "1990-01-01") {
  theme_series("industrie-fp-trim") |> hc_since(since) |>
    hc_long(c(tuc = "Taux d'utilisation des capacités")) |>
    hover_lines(c(`Taux d'utilisation des capacités` = "#2c3e50"), ylab = "%", sign = FALSE, zero = FALSE,
                caption = "Industrie manufacturière, données CVS. Source : Insee, enquête trimestrielle de conjoncture.")
}

hc_climat_industrie <- function(since = "2010-01-01") {
  theme_series("industrie") |> dplyr::select(date, climat_industrie) |>
    dplyr::full_join(theme_series("conjoncture") |> dplyr::select(date, climat_affaires), by = "date") |>
    dplyr::arrange(date) |> hc_since(since) |>
    hc_long(c(climat_industrie = "Industrie manufacturière", climat_affaires = "Tous secteurs")) |>
    hover_lines(c(`Industrie manufacturière` = "#3B8EA5", `Tous secteurs` = "#2c3e50"),
                ylab = "Indicateur", unit = "", digits = 0, sign = FALSE, zero = FALSE,
                ref = 100, ref_label = "Moyenne de long terme",
                caption = "Climat des affaires, données CVS. Source : Insee, enquêtes de conjoncture.")
}

# --- Fonction publique -------------------------------------------------------

hc_part_public <- function(since = "2010-10-01") {
  theme_series("emploi-salarie") |> hc_since(since) |> dplyr::filter(!is.na(total)) |>
    dplyr::transmute(date, part = 100 * public / total) |>
    hc_long(c(part = "Part de l'emploi public")) |>
    hover_lines(c(`Part de l'emploi public` = "#D1495B"), ylab = "% de l'emploi salarié", sign = FALSE,
                zero = FALSE, digits = 2, caption = hc_src[["emploi"]])
}

hc_traitement_reel <- function(base = "2000-10-01") {
  lab <- c(itb = "Toutes catégories", itb_a = "Catégorie A", itb_b = "Catégorie B", itb_c = "Catégorie C")
  theme_series("industrie-fp-trim") |> dplyr::left_join(hc_ipc_q(), by = "date") |>
    hc_since(base) |> dplyr::filter(!is.na(itb), !is.na(ipc)) |>
    dplyr::mutate(dplyr::across(c(itb, itb_a, itb_b, itb_c), ~ rebase(.x / ipc, date, base))) |>
    hc_long(lab) |>
    hover_lines(stats::setNames(c("#191919", "#3B8EA5", "#F0A202", "#1B998B"), lab),
                ylab = paste("Déflaté par l'IPC, base 100 au", hover_period(as.Date(base), 91)), unit = "",
                sign = FALSE, zero = FALSE, ref = 100,
                caption = "Indice de traitement brut (grille indiciaire) / IPC (moyenne trimestrielle). Source : Insee.")
}

hc_traitement_gl <- function(since = "2005-01-01") {
  theme_series("industrie-fp-trim") |> dplyr::left_join(hc_ipc_q(), by = "date") |> dplyr::arrange(date) |>
    dplyr::filter(!is.na(itb)) |>
    dplyr::transmute(date, itb = yoy_q(itb), ipc = yoy_q(ipc)) |> hc_since(since) |>
    hc_long(c(itb = "Indice de traitement brut", ipc = "Prix (IPC)")) |>
    hover_lines(c(`Indice de traitement brut` = "#2c3e50", `Prix (IPC)` = "#D1495B"),
                ylab = "Glissement sur un an", caption = "Source : Insee (indice de traitement, IPC en moyenne trimestrielle).")
}
