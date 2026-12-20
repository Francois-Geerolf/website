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
  df <- df |> filter(if_any(-date, ~ !is.na(.x))) |> arrange(date) |>
    mutate(date = format(date, "%Y-%m-%d"))
  df <- mutate(df, across(where(is.numeric), ~ signif(.x, 7)))
  readr::write_csv(df, file.path(out, paste0(name, ".csv")), na = "")
  cat(sprintf("%-22s %4d dates, %s -> %s, %d séries\n", name, nrow(df),
              df$date[1], df$date[nrow(df)], ncol(df) - 1))
}

export <- function(name, f) {
  r <- tryCatch(f(), error = function(e) { message(name, " : ", conditionMessage(e)); NULL })
  if (!is.null(r) && nrow(r)) write_series(name, r)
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

# IPCH, glissement annuel (%), grands pays de la zone euro (Banque de France).
export("ipch-pays", function() {
  arrow::read_parquet(file.path(src, "bdf", "HICP.parquet"),
                      col_select = c("variable", "date", "value")) |>
    filter(variable %in% sprintf("HICP.M.%s.N.000000.4D0.ANR", c("FR", "DE", "IT", "ES", "U2"))) |>
    transmute(date = as.Date(format(date, "%Y-%m-01")),
              series = sub("HICP.M.(..).*", "\\1", variable), value) |>
    distinct(date, series, .keep_all = TRUE) |>
    pivot_wider(names_from = series, values_from = value) |>
    select(date, any_of(c("FR", "U2", "DE", "IT", "ES")))
})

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

# --- demographie -------------------------------------------------------------

# Naissances et décès par mois, France (inclus Mayotte depuis 2014).
export("naissances-deces", function() {
  bind_rows(insee_idbanks("NAISSANCES-FECONDITE.parquet", c(naissances = "001641601")),
            insee_idbanks("DECES-MORTALITE.parquet", c(deces = "001641603"))) |> wide()
})
