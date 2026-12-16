# lire_html(url) : remplace rvest::read_html(url) pour les pages qui lisent insee.fr.
#
# insee.fr refuse parfois la connexion (« cannot open the connection »), surtout
# quand un build enchaîne des dizaines de requêtes : la page échoue alors et
# l'ancienne version reste en ligne. lire_html() :
#   - met chaque adresse en cache sur disque (sans le #fragment) : une seule
#     requête par page Insee. En CI le cache est dans RUNNER_TEMP, donc partagé
#     par toutes les pages d'un même build (et vide au build suivant) ; en local,
#     dans le répertoire temporaire de la session R ;
#   - réessaie en cas d'échec, avec une pause croissante (10 s, 20 s, 30 s...).
# Si toutes les tentatives échouent, l'erreur est renvoyée comme avant.
lire_html <- function(url, essais = 5, pause = 10) {
  url <- sub("#.*$", "", url)
  dossier <- file.path(Sys.getenv("RUNNER_TEMP", tempdir()), "lire_html_cache")
  dir.create(dossier, showWarnings = FALSE, recursive = TRUE)
  fichier <- file.path(dossier, paste0(gsub("[^A-Za-z0-9]+", "_", sub("^https?://", "", url)), ".html"))
  if (!file.exists(fichier)) {
    for (i in seq_len(essais)) {
      tmp <- paste0(fichier, ".part")
      erreur <- tryCatch({ curl::curl_download(url, tmp, quiet = TRUE); NULL },
                         error = function(e) conditionMessage(e))
      if (is.null(erreur) && file.exists(tmp) && file.size(tmp) > 0) {
        file.rename(tmp, fichier)
        break
      }
      unlink(tmp)
      message("lire_html : ", url, " - tentative ", i, "/", essais, " échouée (", erreur, ")")
      if (i == essais) stop("lire_html : ", url, " injoignable après ", essais, " tentatives : ", erreur)
      Sys.sleep(pause * i)
    }
  }
  xml2::read_html(fichier)
}
