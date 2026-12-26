#!/usr/bin/env Rscript
source(here::here("_rinit.R"))

quiet <- FALSE

# Fonction utilitaire pour formater un temps en minutes + secondes
formater_temps <- function(secondes) {
  minutes <- floor(secondes / 60)
  sec <- round(secondes %% 60)
  sprintf("%dm %02ds", minutes, sec)
}

# Aller à la racine du dépôt GitHub
# setwd(Sys.getenv("GITHUB_WORKSPACE"))

# Fonction pour compiler un fichier .qmd, s’il existe, avec mesure du temps
compiler_qmd <- function(fichier) {
  if (file.exists(fichier)) {
    message("📄 Compilation de ", fichier)
    start <- Sys.time()
    ok <- tryCatch({
      quarto::quarto_render(input = fichier, quiet = quiet)
      TRUE
    }, error = function(e) {
      message("❌ Erreur compilation : ", e$message)
      FALSE
    })
    end <- Sys.time()
    elapsed_sec <- as.numeric(difftime(end, start, units = "secs"))
    if (ok) {
      message("✅ Succès (", formater_temps(elapsed_sec), ")")
      return(list(success = TRUE, time = elapsed_sec))
    } else {
      return(list(success = FALSE, time = NA))
    }
  } else {
    message("❌ Fichier ", fichier, " introuvable")
    return(list(success = FALSE, time = NA))
  }
}

# Trouver tous les fichiers .qmd dans le dossier "data" et ses sous-dossiers
# setwd("data")
fichiers <- list.files(
  path = "data",
  pattern = "\\.qmd$", 
  recursive = T, 
  full.names = T
)

# Calendrier agrégé après data/insee/calendrier.qmd, qui complète l'historique Insee qu'il lit
# (et sa version anglaise juste après : elle relit data/_calendrier.rds, qu'il écrit)
fichiers <- c(setdiff(fichiers, c("data/calendrier.qmd", "data/release-calendar.qmd")),
              "data/calendrier.qmd", "data/release-calendar.qmd")

# Move "./themes.qmd" to last
fichiers <- c(setdiff(fichiers, c("data/themes.qmd", "data/themes_en.qmd")),
              "data/themes.qmd", "data/themes_en.qmd")
fichiers <- c(setdiff(fichiers, c("data/index.qmd", "data/index_en.qmd")),
              "data/index.qmd", "data/index_en.qmd")

# Morceaux inclus dans d'autres pages (X_body.qmd, _X.qmd) : pas des pages
fichiers <- fichiers[!str_detect(basename(fichiers), "^_|_body\\.qmd$")]

# Remove oecd
fichiers <- fichiers[!str_detect(fichiers, "^data/oecd")]

# Mesure du temps total
debut_total <- Sys.time()
resultats <- lapply(fichiers, compiler_qmd)
fin_total <- Sys.time()

# Versions anglaises de /data/ et /data/themes.html : data/X_en.html -> en/data/X.html,
# soit https://fgeerolf.com/en/data/ (même rangement que data/bdf, cf. _split_lang.sh
# sur iCloud). en/ n'est pas versionné : il part avec le reste au déploiement.
for (p in c("index", "themes")) {
  de <- sprintf("data/%s_en", p)
  if (!file.exists(paste0(de, ".html"))) next
  dir.create("en/data", recursive = TRUE, showWarnings = FALSE)
  unlink(sprintf("en/data/%s_files", p), recursive = TRUE)
  if (dir.exists(paste0(de, "_files"))) file.rename(paste0(de, "_files"), sprintf("en/data/%s_files", p))
  html <- readLines(paste0(de, ".html"), warn = FALSE, encoding = "UTF-8")
  writeLines(gsub(paste0(p, "_en_files/"), paste0(p, "_files/"), html, fixed = TRUE),
             sprintf("en/data/%s.html", p), useBytes = TRUE)
  unlink(paste0(de, ".html"))
  message("🌐 ", de, ".html -> en/data/", p, ".html")
}

# Calcul du temps total
temps_total_sec <- as.numeric(difftime(fin_total, debut_total, units = "secs"))

# Résumé final
message("\n📋 Résumé des temps de compilation :")
for (i in seq_along(fichiers)) {
  nom <- fichiers[[i]]
  res <- resultats[[i]]
  if (res$success) {
    message(" - ✅ ", nom, " : ", formater_temps(res$time))
  } else {
    message(" - ❌ ", nom, " : Erreur / fichier manquant")
  }
}
message("\n🕒 Temps total de compilation : ", formater_temps(temps_total_sec))
