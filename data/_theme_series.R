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
    transmute(date = as.Date(paste0(TIME_PERIOD, "-01")),
              series = names(ids)[match(IDBANK, ids)],
              value = as.numeric(OBS_VALUE))
}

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
