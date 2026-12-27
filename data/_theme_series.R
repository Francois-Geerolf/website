# Petites séries (CSV, quelques dizaines de Ko) pour les graphiques
# interactifs des pages thèmes (data/*.qmd). Ces pages sont compilées en CI,
# qui n'a pas les parquets (~/iCloud/website/data) et ne peut pas joindre
# certaines sources : on exporte donc ici, en local, juste les séries dont
# elles ont besoin, dans data/_series/<nom>.csv, versionné avec
# _datasets.RData (même commit, cf. refresh_datasets() dans
# ~/iCloud/website/data/_status/run_all_silent.sh). Les pages les lisent avec
# theme_series("<nom>") (_rinit.R).
#
#   cd ~/github/website/data; Rscript --vanilla _theme_series.R
#
# Format : CSV large, une ligne par date (« date » = AAAA-MM-JJ), une
# colonne par série. CSV plutôt que parquet ou JSON : texte, donc une mise à
# jour mensuelle n'ajoute qu'une ligne dans l'historique git (un parquet
# binaire serait recopié en entier à chaque fois) et le fichier se lit sur
# GitHub. Une série qui échoue n'empêche pas les autres.

suppressMessages({library(dplyr); library(tidyr)})
src <- path.expand("~/iCloud/website/data")
out <- file.path(path.expand("~/github/website/data"), "_series")
dir.create(out, showWarnings = FALSE)

write_series <- function(name, df) {
  # Colonnes en ordre alphabétique : ordre stable d'un export à l'autre (diffs git).
  df <- df[, c("date", sort(setdiff(names(df), "date")))]
  df <- df |> filter(if_any(-date, ~ !is.na(.x))) |> arrange(date) |>
    mutate(date = format(date, "%Y-%m-%d"))
  df <- mutate(df, across(where(is.numeric), ~ signif(.x, 7)))
  readr::write_csv(df, file.path(out, paste0(name, ".csv")), na = "")
  cat(sprintf("%-22s %4d dates, %s -> %s, %d séries\n", name, nrow(df),
              df$date[1], df$date[nrow(df)], ncol(df) - 1))
}

# Date de mise à jour de chaque série : date de modification la plus récente
# des parquets sources (repérés dans le code de f), dans data/_series/_meta.csv,
# affichée sous les graphiques (« données mises à jour le ... »).
meta <- list()
export_sources <- function(f) {
  txt <- paste(deparse(body(f)), collapse = " ")
  files <- unique(regmatches(txt, gregexpr("[A-Za-z0-9_.-]+[.]parquet", txt))[[1]])
  dirs <- unique(c(sub('.*"([a-z0-9-]+)"$', "\\1", regmatches(txt, gregexpr('file[.]path[(]src,\\s*"[a-z0-9-]+"', txt))[[1]]), "insee"))
  p <- unlist(lapply(files, function(x) { c <- file.path(src, dirs, x); c[file.exists(c)][1] }))
  p[!is.na(p)]
}
# Arguments : ne réexporter que les séries dont le nom commence ainsi (« cles » :
# chiffres clés des thèmes) ; sans argument, toutes.
seulement <- commandArgs(trailingOnly = TRUE)
export <- function(name, f, sources = NULL) {
  if (length(seulement) && !any(startsWith(name, seulement))) return(invisible())
  r <- tryCatch(f(), error = function(e) { message(name, " : ", conditionMessage(e)); NULL })
  if (!is.null(r) && nrow(r)) {
    write_series(name, r)
    if (is.function(sources)) sources <- sources()   # connues après lecture
    p <- if (is.null(sources)) export_sources(f) else file.path(src, sources)
    meta[[name]] <<- data.frame(name = name,
                                updated = if (length(p)) format(max(file.mtime(p)), "%Y-%m-%d") else NA,
                                sources = paste(sub(paste0(src, "/"), "", p, fixed = TRUE), collapse = " "))
  }
}

insee_idbanks <- function(file, ids) {
  arrow::read_parquet(file.path(src, "insee", file),
                      col_select = c("IDBANK", "TIME_PERIOD", "OBS_VALUE")) |>
    filter(IDBANK %in% ids) |>
    transmute(date = period_date(TIME_PERIOD),
              series = names(ids)[match(IDBANK, ids)],
              value = as.numeric(OBS_VALUE)) |>
    distinct(date, series, .keep_all = TRUE)
}

# "2026-10" / "2026-Q3" / "2026T3" / "2026" -> premier jour de la période.
period_date <- function(x) {
  x <- sub("^(\\d{4})-?[QT]([1-4])$", "\\1-Q\\2", x)
  q <- grepl("-Q", x)
  out <- rep(as.Date(NA), length(x))
  if (any(q)) out[q] <- as.Date(paste0(substr(x[q], 1, 4), "-", sprintf("%02d", 3 * as.integer(substr(x[q], 7, 7)) - 2), "-01"))
  m <- grepl("^\\d{4}-\\d{2}$", x); if (any(m)) out[m] <- as.Date(paste0(x[m], "-01"))
  a <- grepl("^\\d{4}$", x); if (any(a)) out[a] <- as.Date(paste0(x[a], "-01-01"))
  out
}

wide <- function(df) pivot_wider(df, names_from = series, values_from = value)

# --- inflation-france -------------------------------------------------------

# Indices des prix (base 2025 = 100), mensuels, France.
export("insee-ipc", function() {
  bind_rows(
    insee_idbanks("IPC-2025.parquet",
                  c(ipc = "011814630", alimentation = "011813717", energie = "011813864",
                    manufactures = "011813780", services = "011813906", tabac = "011814110",
                    sous_jacent = "011814143")),
    insee_idbanks("IPCH-2025.parquet", c(ipch = "011812231"))) |>
    distinct(date, series, .keep_all = TRUE) |>
    pivot_wider(names_from = series, values_from = value)
})

# IPCH, glissement annuel (%), grands pays de la zone euro (BCE, ecb/HICP :
# plus récent d'un mois que bdf/HICP).
ecb_hicp <- function(areas, items) {
  arrow::open_dataset(file.path(src, "ecb", "HICP.parquet")) |>
    filter(FREQ == "M", ICP_SUFFIX == "ANR", ADJUSTMENT == "N", REF_AREA %in% areas, ICP_ITEM %in% items) |>
    select(REF_AREA, ICP_ITEM, TIME_PERIOD, OBS_VALUE) |> collect() |>
    filter(!is.na(OBS_VALUE)) |>
    transmute(date = period_date(TIME_PERIOD), REF_AREA, ICP_ITEM, value = OBS_VALUE)
}
export("ipch-pays", function() {
  ecb_hicp(c("FR", "DE", "IT", "ES", "U2"), "000000") |>
    transmute(date, series = REF_AREA, value) |>
    distinct(date, series, .keep_all = TRUE) |> wide() |>
    select(date, any_of(c("FR", "U2", "DE", "IT", "ES")))
}, sources = "ecb/HICP.parquet")

# --- chomage, emploi, conjoncture, macro-france -----------------------------

# Taux de chômage BIT (%), trimestriel CVS, France hors Mayotte.
export("chomage", function() {
  insee_idbanks("CHOMAGE-TRIM-NATIONAL.parquet",
                c(ensemble = "001688527", moins_25 = "001688537", de_25_49 = "001688529",
                  plus_50 = "001688531", femmes = "001688533", hommes = "001688535")) |> wide()
})

# Emploi salarié trimestriel CVS (milliers). Total/privé/public depuis 2010.
export("emploi-salarie", function() {
  insee_idbanks("EMPLOI-SALARIE-TRIM-NATIONAL.parquet",
                c(total = "001796852", prive = "001796854", public = "001796853",
                  industrie = "001577235", construction = "001577236",
                  tertiaire_marchand = "001577237", interim = "001577293")) |> wide()
})

# Climat des affaires (Insee), mensuel ; production industrielle CVS-CJO, base 2021.
export("conjoncture", function() {
  bind_rows(
    insee_idbanks("CLIMAT-AFFAIRES.parquet",
                  c(climat_affaires = "001565530", climat_emploi = "001796629",
                    retournement = "001565531")),
    insee_idbanks("IPI-2021.parquet", c(ipi_industrie = "010768261", ipi_manufacturiere = "010768307"))) |>
    wide()
})

# PIB en volume, évolution trimestrielle (%) et contributions (points).
export("pib", function() {
  insee_idbanks("CNT-2020-PIB-EQB-RF.parquet",
                c(pib = "011794844", consommation = "011794837", fbcf = "011794893",
                  stocks = "011794839", solde_exterieur = "011794843")) |> wide()
})

# --- salaires, pouvoir-achat, epargne ---------------------------------------

# Indices de salaire, trimestriels : SMPT (Insee, comptes trimestriels, ensemble
# de l'économie) et SMB (Dares, ensemble des secteurs non agricoles).
export("salaires", function() {
  smpt <- arrow::read_parquet(file.path(src, "insee", "t_salaire_val.parquet")) |>
    filter(variable == "TOTAL") |> transmute(date, series = "smpt", value)
  smb <- arrow::read_parquet(file.path(src, "dares", "les-indices-de-salaire-de-base.parquet")) |>
    filter(sheets == "Sal. mens. ensemble", secteur == "ENS") |>
    transmute(date = period_date(TIME_PERIOD), series = "smb", value = as.numeric(value))
  bind_rows(smpt, smb) |> distinct(date, series, .keep_all = TRUE) |> wide()
})

# Pouvoir d'achat (évolutions trimestrielles, %) et taux d'épargne (% du RDB).
export("pouvoir-achat", function() {
  v <- c(rdb = "B6", prix = "P3prix", pouvoir_achat = "B6 / P3prix", pouvoir_achat_uc = "(B6/P3prix)/UC",
         taux_epargne = "B8/(B6+D8)", taux_epargne_fin = "B9NF/(B6+D8)")
  arrow::read_parquet(file.path(src, "insee", "t_pouvachat_val.parquet")) |>
    filter(variable %in% v) |>
    transmute(date, series = names(v)[match(variable, v)], value) |>
    distinct(date, series, .keep_all = TRUE) |> wide()
})

# --- immobilier, loyers ------------------------------------------------------

# Prix des logements anciens (base 100 en 2015, CVS) et indices des loyers.
export("logement-prix-loyers", function() {
  insee_idbanks("IPLA-IPLNA-2015.parquet",
                c(prix_france = "010567059", prix_paris_appart = "010567013",
                  prix_france_appart = "010567057")) |>
    bind_rows(insee_idbanks("INDICES_LOYERS.parquet",
                            c(loyer_libre = "010600351", loyer_social = "010600358",
                              loyer_libre_paris = "010600352")),
              insee_idbanks("IRL.parquet", c(irl = "001515333"))) |> wide()
})

# Crédits à l'habitat (Banque de France, Webstat), mensuel : taux des crédits
# nouveaux (%), production hors renégociations (Md€), encours (M€) ; taux de la
# facilité de dépôt BCE (%, fin de mois). bdf/immobilier.parquet est plus
# ancien : on lit directement MIR1, BSI1 et FM.
export("credit-habitat", function() {
  rd <- function(f, v) arrow::open_dataset(file.path(src, "bdf", f)) |>
    filter(variable %in% v) |> select(variable, date, value) |> collect() |>
    transmute(date = as.Date(format(date, "%Y-%m-01")), series = names(v)[match(variable, v)], value)
  dfr <- rd("FM.parquet", c(taux_depot_bce = "FM.D.U2.EUR.4F.KR.DFR.LEV")) |>
    filter(!is.na(value)) |> group_by(date, series) |> summarise(value = last(value), .groups = "drop")
  bind_rows(
    rd("MIR1.parquet", c(taux = "MIR1.M.FR.B.A22.A.R.A.2254U6.EUR.N",
                         production_hr = "MIR1.M.FR.B.A22HR.A.5.A.2254U6.EUR.N")),
    rd("BSI1.parquet", c(encours = "BSI1.M.FR.N.R.A220Z.A.1.U6.2254FR.Z01.E")),
    dfr) |>
    distinct(date, series, .keep_all = TRUE) |> wide() |>
    filter(date >= as.Date("1999-01-01"))
})

# --- dette-publique, finances-publiques ------------------------------------

# Dette de Maastricht (% du PIB, Md€) ; dépenses et recettes des APU (% du PIB),
# trimestriel CVS-CJO (t_compteapu_val : c4 dépenses, c18 recettes, c33 PIB).
export("finances-publiques", function() {
  apu <- arrow::read_parquet(file.path(src, "insee", "t_compteapu_val.parquet")) |>
    filter(column %in% c(4, 18, 33)) |>
    pivot_wider(names_from = column, values_from = value, names_prefix = "c") |>
    transmute(date, depenses = 100 * c4 / c33, recettes = 100 * c18 / c33) |>
    pivot_longer(-date, names_to = "series")
  insee_idbanks("DETTE-TRIM-APU-2020.parquet", c(dette_pib = "010777608", dette_mds = "010777616")) |>
    mutate(value = ifelse(series == "dette_mds", value / 1000, value)) |>
    bind_rows(apu) |> wide()
})

# --- industrie, fonction-publique ------------------------------------------

# Production industrielle par branche (CVS-CJO, base 100 en 2021) et climat des
# affaires dans l'industrie manufacturière, mensuel.
export("industrie", function() {
  bind_rows(
    insee_idbanks("IPI-2021.parquet",
                  c(ensemble = "010768261", manufacturiere = "010768307", agroalimentaire = "010768267",
                    raffinage = "010768269", equipements = "010768271", transport = "010768273",
                    autres = "010768275", energie_eau = "010768311")),
    insee_idbanks("ENQ-CONJ-ACT-IND.parquet", c(climat_industrie = "001585934"))) |> wide()
})

# Trimestriel : taux d'utilisation des capacités (%, enquête Insee) ; indice
# de traitement brut de la fonction publique (base 100 en 2000), ensemble et
# catégories A, B, C.
export("industrie-fp-trim", function() {
  bind_rows(
    insee_idbanks("ENQ-CONJ-ACT-IND.parquet", c(tuc = "001586737")),
    insee_idbanks("INDICE-TRAITEMENT-FP.parquet",
                  c(itb = "001572130", itb_a = "001572131", itb_b = "001572132", itb_c = "001572133"))) |> wide()
})

# --- demographie -------------------------------------------------------------

# Naissances et décès par mois, France (inclus Mayotte depuis 2014).
export("naissances-deces", function() {
  bind_rows(insee_idbanks("NAISSANCES-FECONDITE.parquet", c(naissances = "001641601")),
            insee_idbanks("DECES-MORTALITE.parquet", c(deces = "001641603"))) |> wide()
})

# --- data/insee/index.qmd : chiffres clés ------------------------------------
# Séries du tableau « Chiffres clés » qui ne sont pas déjà dans un CSV plus haut
# (le tableau lit aussi insee-ipc, conjoncture, chomage, emploi-salarie...).
# Liste, libellés et formats : data/insee/_chiffres_cles.csv.
insee_parquet <- function(f, ...) arrow::read_parquet(file.path(src, "insee", f), ...)
# Cumul sur 12 mois : NA tant qu'il manque un mois.
cumul12 <- function(x) as.numeric(stats::filter(x, rep(1, 12), sides = 1))

export("insee-cles-m", function() {
  brut <- bind_rows(
    insee_idbanks("ENQ-CONJ-MENAGES.parquet", c(confiance_menages = "001587668")),
    insee_idbanks("CONSO-MENAGES-2020.parquet", c(conso_biens = "011794487")),
    insee_idbanks("IPPI-2021.parquet", c(prix_production = "010764009")),
    insee_idbanks("SMIC-COTISATIONS.parquet", c(smic_net = "000879878")),
    insee_idbanks("DEFAILLANCES-ENTREPRISES.parquet", c(defaillances_12m = "001656101")),
    insee_idbanks("CONSTRUCTION-LOGEMENTS.parquet",
                  c(logements_commences_12m = "001718270")))
  # Séries mensuelles brutes ou CVS cumulées sur 12 mois ; solde commercial en Md€.
  cumuls <- bind_rows(
    insee_idbanks("CREATIONS-ENTREPRISES-METHODE-2022.parquet", c(creations_12m = "010755537")),
    insee_idbanks("COM-EXT.parquet", c(solde_biens_12m = "001568614")) |> mutate(value = value / 1000),
    insee_idbanks("NAISSANCES-FECONDITE.parquet", c(naissances_12m = "001641601")),
    insee_idbanks("DECES-MORTALITE.parquet", c(deces_12m = "001641603"))) |>
    group_by(series) |> complete(date = seq(min(date), max(date), by = "month")) |>
    arrange(date) |> mutate(value = cumul12(value)) |> ungroup()
  bind_rows(brut, cumuls) |> wide() |>
    mutate(solde_naturel_12m = naissances_12m - deces_12m)
})

export("insee-cles-t", function() {
  # Pouvoir d'achat par unité de consommation : évolutions trimestrielles
  # publiées, chaînées en indice (100 au premier trimestre connu).
  pa <- insee_parquet("t_pouvachat_val.parquet") |> filter(variable == "(B6/P3prix)/UC", !is.na(value)) |>
    arrange(date) |> transmute(date, series = "pouvoir_achat_uc", value = 100 * cumprod(1 + value / 100))
  bind_rows(
    insee_idbanks("CNT-2020-PIB-EQB-RF.parquet",
                  c(pib_vol = "011794860", pib_val = "011794859", exports_vol = "011794877",
                    exports_val = "011794876", imports_val = "011794878")),
    insee_idbanks("CNT-2020-OPERATIONS.parquet", c(manuf_x = "011795480", manuf_m = "011795522")),
    insee_idbanks("CNT-2020-CSI.parquet", c(snf_va = "011794722", snf_ebe = "011794733", snf_fbcf = "011794792")),
    insee_idbanks("EMPLOI-BIT-TRIM.parquet", c(taux_emploi = "011818676", neet = "011818639")),
    insee_idbanks("INDICES_LOYERS.parquet", c(loyers = "010600365")), pa) |>
    wide() |>
    mutate(taux_marge = 100 * snf_ebe / snf_va, taux_investissement = 100 * snf_fbcf / snf_va,
           solde_exterieur_pib = 100 * (exports_val - imports_val) / pib_val,
           solde_manufacture_pib = 100 * (manuf_x - manuf_m) / pib_val) |>
    select(-starts_with("snf_"), -starts_with("manuf_"), -exports_val, -imports_val, -pib_val)
})

export("insee-cles-a", function() {
  an <- function(x) as.Date(paste0(x, "-01-01"))
  bdm <- bind_rows(
    insee_idbanks("CNA-2020-PIB.parquet", c(pib = "011779992", pib_habitant = "011779993")),
    insee_idbanks("SALAIRES-ANNUELS.parquet", c(sal = "010752333", sal_h = "010752331", sal_f = "010752332")),
    insee_idbanks("NAISSANCES-FECONDITE.parquet", c(fecondite = "001686832")),
    insee_idbanks("DECES-MORTALITE.parquet", c(esperance_vie_h = "001686956", esperance_vie_f = "001686961")))
  # Administrations publiques (Md€), rapportées au PIB plus bas. t_3216 donne
  # chaque année deux lignes de même intitulé : Md€ puis % du PIB.
  apu <- insee_parquet("t_3201.parquet") |>
    mutate(series = c("Total des dépenses" = "depenses", "Total des recettes" = "recettes",
                      "Intérêts (D41)" = "interets")[label]) |>
    filter(!is.na(series)) |> distinct(year, series, .keep_all = TRUE) |>
    transmute(date = an(year), series, value)
  po <- insee_parquet("t_3216.parquet") |> filter(label == "S13 et S212 - Prélèvements obligatoires") |>
    distinct(year, .keep_all = TRUE) |> transmute(date = an(year), series = "po", value)
  va <- insee_parquet("T_6201_6203.parquet") |> filter(sheet == "T_6201 en niveau") |>
    group_by(year) |> summarise(value = 100 * sum(value[code %in% paste0("A17_C", 1:5)]) / value[code == "_T"][1]) |>
    filter(value > 0) |> transmute(date = an(year), series = "part_manufacturier", value)
  rdb <- insee_parquet("T_2102.parquet") |> filter(label %in% c("Revenu disponible brut", "Dépense de consommation finale pré-engagée")) |>
    distinct(year, label, .keep_all = TRUE) |>
    transmute(date = an(year), series = ifelse(label == "Revenu disponible brut", "rdb", "preengagees_md"), value)
  patrimoine <- insee_parquet("t_8210.parquet") |> filter(code == "B90") |>
    distinct(year, .keep_all = TRUE) |> transmute(date = an(year), series = "patrimoine_md", value)
  # Niveaux de vie : le seuil de pauvreté vaut 60 % du niveau de vie médian. Les
  # années de rupture (2010, 2012, 2020) ont deux valeurs, ancienne puis nouvelle
  # série : les années antérieures sont multipliées par leur rapport, ce qui redonne
  # la série rétropolée de l'Insee Première n° 2117. Avant 1996, hors revenus
  # financiers : non comparable.
  seuil <- insee_parquet("reve-pauv-seuil-mensuel.parquet") |>
    filter(taux == 60, unite == "Euros courants", year >= 1996) |>
    group_by(year) |> summarise(ancienne = first(value), nouvelle = last(value)) |> arrange(desc(year)) |>
    transmute(date = an(year), series = "seuil_pauvrete",
              value = nouvelle * cumprod(lag(nouvelle / ancienne, default = 1)))
  pauvrete <- insee_parquet("ip2117_tc3.parquet") |>
    filter(indicateur == "Taux de pauvreté (en %)", grepl("^60", seuil)) |> transmute(date = an(annee), series = "taux_pauvrete", value)
  inegalites <- insee_parquet("ip2117_fig2.parquet") |> transmute(date = an(annee), series = "gini", value = gini)
  population <- insee_parquet("ip2087_tc1.parquet") |> filter(indicateur == "Population au 1er janvier") |>
    group_by(annee) |> summarise(value = last(valeur)) |> transmute(date = an(annee), series = "population", value)
  bind_rows(bdm, apu, po, va, rdb, patrimoine, seuil, pauvrete, inegalites, population) |> wide() |>
    mutate(pib = pib / 1000, salaire_net = sal / 12, ecart_salaire_fh = 100 * (1 - sal_f / sal_h),
           fecondite = fecondite / 100,
           solde_public_pib = 100 * (recettes - depenses) / pib, depenses_pib = 100 * depenses / pib,
           po_pib = 100 * po / pib,
           preengagees = 100 * preengagees_md / rdb, patrimoine_revenu = patrimoine_md / rdb,
           niveau_vie_median = seuil_pauvrete / 0.6) |>
    select(-sal, -sal_h, -sal_f, -recettes, -depenses, -po, -preengagees_md, -patrimoine_md, -rdb, -seuil_pauvrete)
})

# --- Europe et international (pages en anglais pour la plupart) ---------------

# IPCH zone euro par composante, glissement annuel (%) : ensemble, sous-jacente
# (hors énergie, alimentation, alcool, tabac), services, énergie, alimentation.
export("ipch-zone-euro", function() {
  it <- c(total = "000000", core = "XEF000", services = "SERV00", energy = "NRGY00", food = "FOOD00")
  ecb_hicp("U2", it) |> transmute(date, series = names(it)[match(ICP_ITEM, it)], value) |>
    distinct(date, series, .keep_all = TRUE) |> wide()
}, sources = "ecb/HICP.parquet")

# Inflation des prix à la consommation (%, sur un an), BRI : zone euro (XM),
# États-Unis, Royaume-Uni, Japon, France, Allemagne.
export("inflation-monde", function() {
  arrow::read_parquet(file.path(src, "bis", "CPI.parquet"),
                      col_select = c("date", "iso2c", "FREQ", "UNIT_MEASURE", "value")) |>
    filter(FREQ == "M", UNIT_MEASURE == "771", iso2c %in% c("XM", "US", "GB", "JP", "FR", "DE")) |>
    transmute(date = as.Date(format(date, "%Y-%m-01")), series = iso2c, value) |>
    distinct(date, series, .keep_all = TRUE) |> wide() |> filter(date >= as.Date("1990-01-01"))
})

# États-Unis, mensuel (FRED) : indices de prix CPI/PCE (et hors énergie et
# alimentation), anticipations (5y5y de marché, Michigan à 1 an), taux
# hypothécaire à 30 ans et taux des fed funds (moyennes mensuelles), taux de
# chômage, salaire horaire moyen du privé.
export("us-mensuel", function() {
  rd <- function(f, v) arrow::read_parquet(file.path(src, "fred", f), col_select = c("date", "variable", "value")) |>
    filter(variable %in% v) |>
    transmute(date = as.Date(format(date, "%Y-%m-01")), series = names(v)[match(variable, v)], value) |>
    filter(!is.na(value)) |> group_by(date, series) |> summarise(value = mean(value), .groups = "drop")
  bind_rows(
    rd("inflation.parquet", c(cpi = "CPIAUCSL", cpi_core = "CPILFESL", pce = "PCEPI", pce_core = "PCEPILFE",
                              t5yifr = "T5YIFR", mich = "MICH")),
    rd("r.parquet", c(mortgage30 = "MORTGAGE30US", fedfunds = "FEDFUNDS")),
    rd("unr.parquet", c(unrate = "UNRATE")),
    rd("wage.parquet", c(ahe = "CES0500000003"))) |>
    wide() |> filter(date >= as.Date("1960-01-01"))
})

# États-Unis, trimestriel : croissance du PIB réel (% en rythme annualisé, BEA
# NIPA 1.1.1) et indice du coût de l'emploi, salaires (ECI, FRED).
export("us-trimestriel", function() {
  gdp <- arrow::read_parquet(file.path(src, "bea", "T10101_Q.parquet")) |>
    filter(LineNumber == 1) |> transmute(date = period_date(TimePeriod), series = "gdp", value = DataValue)
  eci <- arrow::read_parquet(file.path(src, "fred", "wage.parquet"), col_select = c("date", "variable", "value")) |>
    filter(variable == "ECIWAG") |> transmute(date, series = "eci", value)
  bind_rows(gdp, eci) |> distinct(date, series, .keep_all = TRUE) |> wide()
})

# Taux de chômage (%), Eurostat, CVS, mensuel : zone euro, grands pays, USA, Japon.
export("chomage-pays", function() {
  arrow::open_dataset(file.path(src, "eurostat", "une_rt_m.parquet")) |>
    filter(geo %in% c("EA21", "FR", "DE", "IT", "ES", "US", "JP"), s_adj == "SA", age == "TOTAL",
           sex == "T", unit == "PC_ACT") |>
    select(geo, time, values) |> collect() |>
    transmute(date = as.Date(paste0(sub("M", "-", time), "-01")), series = geo, value = values) |>
    distinct(date, series, .keep_all = TRUE) |> wide() |> filter(date >= as.Date("1995-01-01"))
})

# PIB en volume (millions d'euros chaînés 2020, CVS-CJO), trimestriel, Eurostat.
export("pib-pays", function() {
  arrow::open_dataset(file.path(src, "eurostat", "namq_10_gdp.parquet")) |>
    filter(geo %in% c("EA21", "FR", "DE", "IT", "ES"), na_item == "B1GQ", unit == "CLV20_MEUR", s_adj == "SCA") |>
    select(geo, time, values) |> collect() |>
    transmute(date = period_date(time), series = geo, value = values) |>
    distinct(date, series, .keep_all = TRUE) |> wide() |> filter(date >= as.Date("1995-01-01"))
})

# Prix des logements, glissement annuel (%), Eurostat (ei_hppi_q, RT4).
export("prix-logements-pays", function() {
  arrow::open_dataset(file.path(src, "eurostat", "ei_hppi_q.parquet")) |>
    filter(unit == "RT4", geo %in% c("EA21", "FR", "DE", "IT", "ES", "NL")) |>
    select(geo, time, values) |> collect() |>
    transmute(date = period_date(time), series = geo, value = values) |>
    distinct(date, series, .keep_all = TRUE) |> wide()
})

# Taux des crédits nouveaux à l'habitat (%), BCE (MIR, A2C), mensuel.
export("taux-immobiliers-pays", function() {
  arrow::open_dataset(file.path(src, "ecb", "MIR.parquet")) |>
    filter(FREQ == "M", REF_AREA %in% c("U2", "FR", "DE", "IT", "ES"), BS_ITEM == "A2C",
           MATURITY_NOT_IRATE == "A", DATA_TYPE_MIR == "R", IR_BUS_COV == "N") |>
    select(REF_AREA, TIME_PERIOD, OBS_VALUE) |> collect() |>
    transmute(date = period_date(TIME_PERIOD), series = REF_AREA, value = OBS_VALUE) |>
    filter(!is.na(value)) |> distinct(date, series, .keep_all = TRUE) |> wide()
})

# Anticipations d'inflation des consommateurs de la zone euro (médiane
# pondérée, %), BCE CES : 12 mois, 3 ans, 5 ans. EA6 (Z17) jusqu'au début de
# l'agrégat EA11 (Z18), puis Z18.
export("anticipations-inflation", function() {
  v <- c(y1 = "C1120", y3 = "C1220", y5 = "E2020")
  d <- arrow::open_dataset(file.path(src, "ecb", "CES.parquet")) |>
    filter(FREQ == "M", CES_DENOM == "WM", CES_BREAKDOWN == "ALL", CES_VARIABLE %in% v,
           REF_AREA %in% c("Z17", "Z18")) |>
    select(REF_AREA, CES_VARIABLE, TIME_PERIOD, OBS_VALUE) |> collect() |>
    filter(!is.na(OBS_VALUE)) |> mutate(date = period_date(TIME_PERIOD))
  z18 <- min(d$date[d$REF_AREA == "Z18"])
  d |> filter((REF_AREA == "Z17" & date < z18) | REF_AREA == "Z18") |>
    transmute(date, series = names(v)[match(CES_VARIABLE, v)], value = OBS_VALUE) |>
    distinct(date, series, .keep_all = TRUE) |> wide()
})

# Salaires négociés, zone euro (%, sur un an), BCE INW : total et hors
# paiements exceptionnels ; trimestriel.
export("salaires-negocies", function() {
  arrow::open_dataset(file.path(src, "ecb", "INW.parquet")) |>
    filter(REF_AREA == "U2", FREQ == "Q", BCS_CONCEPT %in% c("INWR", "INWX")) |>
    select(BCS_CONCEPT, TIME_PERIOD, OBS_VALUE) |> collect() |>
    transmute(date = period_date(TIME_PERIOD), series = c(INWR = "total", INWX = "excl_oneoff")[BCS_CONCEPT],
              value = OBS_VALUE) |>
    filter(!is.na(value)) |> distinct(date, series, .keep_all = TRUE) |> wide()
})

# IPC et déflateur de la dépense de consommation des ménages (total et hors
# SIFIM), moyennes annuelles, depuis 1996 : tableau de pouvoir-achat.qmd.
export("prix-ipc-deflateur", function() {
  ipc <- insee_idbanks("IPC-2025.parquet", c(ipc = "011814639"))
  defl <- arrow::open_dataset(file.path(src, "insee", "T_CONSO_EFF_FONCTION.parquet")) |>
    filter(sheet == "IPRIX2020", code %in% c("CPDEP", "CPDEPHSI")) |>
    select(year, code, value) |> collect() |>
    transmute(date = as.Date(paste0(year, "-01-01")),
              series = c(CPDEP = "deflateur", CPDEPHSI = "deflateur_hors_sifim")[code],
              value = as.numeric(value)) |>
    distinct(date, series, .keep_all = TRUE)
  bind_rows(ipc, defl) |> wide() |> filter(!is.na(ipc), !is.na(deflateur))
})

# Séries annuelles des articles, pour pouvoir-achat.qmd : salaire net à structure constante (« poste donné »)
# et salaire net moyen, déflatés par l'IPCH (base 100 en 1995) ; pouvoir d'achat par UC avec et sans revenus
# de la propriété (base 100 en 2019).
articles <- path.expand("~/Dropbox/pouvoir-achat")
export("salaire-poste", function() {
  readr::read_csv(file.path(articles, "mesurer-l-evolution-des-salaires", "salaires-structure-constante-ipc-ipch.csv"), show_col_types = FALSE) |>
    mutate(prive = secteur == "Secteur privé",
           series = case_when(prive & indicateur == "structure_constante" ~ "prive_ipch",
                              prive & indicateur == "salaire_net_moyen" ~ "net_prive_ipch",
                              !prive & indicateur == "structure_constante" ~ "etat_ipch")) |>
    filter(!is.na(series), annee >= 1995, !is.na(indice_ipch_base1995)) |>
    transmute(date = as.Date(paste0(annee, "-01-01")), series, value = indice_ipch_base1995) |> wide()
})
# Même salaire à poste donné en euros courants, pour les chiffres clés (déflaté dans code/theme_cles.R).
# Privé : arrêté à la dernière année publiée ; État : estimé depuis 2021 (cf. tc_estime).
export("cles-salaire-poste", function() {
  readr::read_csv(file.path(articles, "mesurer-l-evolution-des-salaires", "salaires-structure-constante-ipc-ipch.csv"), show_col_types = FALSE) |>
    filter(indicateur == "structure_constante", annee >= 1995) |>
    mutate(series = if_else(secteur == "Secteur privé", "poste_prive", "poste_etat")) |>
    filter(series == "poste_etat" | annee <= max(annee[series == "poste_prive" & statut == "publiée"])) |>
    arrange(series, annee) |>
    group_by(series) |>
    mutate(value = 100 * cumprod(if_else(annee == 1995, 1, 1 + evol_euros_courants / 100))) |>
    ungroup() |>
    transmute(date = as.Date(paste0(annee, "-01-01")), series, value) |> wide()
})
export("pouvoir-achat-hors-propriete", function() {   # depuis 2000, base 100 en 2019
  readr::read_csv(file.path(articles, "pouvoir-achat-2025", "pouvoir-achat-hors-propriete-2000.csv"), show_col_types = FALSE) |>
    transmute(date = as.Date(paste0(annee, "-01-01")),
              tous_revenus = round(100 * officiel_base100_2000 / officiel_base100_2000[annee == 2019], 2),
              hors_propriete = round(100 * hors_propriete_base100_2000 / hors_propriete_base100_2000[annee == 2019], 2))
})

# --- chiffres clés des pages thèmes ------------------------------------------
# Une ligne de _themes_cles.csv par indicateur ; tableau : code/theme_cles.R.
setwd(file.path(src))   # here::here() : ~/iCloud/website, pour data/{bea,dares}/_chiffres_cles.R
source(file.path(dirname(out), "_theme_cles_series.R"))
cles_exporter()

# --- métadonnées --------------------------------------------------------------
m <- do.call(rbind, meta)
f_meta <- file.path(out, "_meta.csv")
if (file.exists(f_meta)) {  # garder les séries non réexportées cette fois-ci
  old <- read.csv(f_meta, colClasses = "character")
  m <- rbind(m, old[!old$name %in% m$name, ])
}
write.csv(m[order(m$name), ], f_meta, row.names = FALSE, na = "")
