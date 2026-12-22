# Illustrations cliquables du service statistique public (blog Insee, août 2025) :
#   ssp_map_logos()  planche des logos   (/data/, /en/data/, /data/insee/)
#   ssp_map_fleur()  fleur des domaines  (/data/insee/)
# À appeler dans un chunk `output: asis`. Une zone cliquable par service dont le
# dossier data/<source> a des pages ; `datasets` vient de data/_datasets.RData.

# x, y, w, h : zone sur la planche des logos, en pourcentage de l'image (2560 x 1707),
# qui peut donc changer de taille. angle : pétale de la fleur, en degrés depuis le
# haut, sens horaire (NA : disque central).
.ssp <- tibble::tribble(
  ~name, ~name_fr, ~src, ~x, ~y, ~w, ~h,
  "S2E (defence)", "S2E (armées)", "s2e", 27.50, 2.81, 10.94, 10.78,
  "SSMSI (internal security)", "SSMSI (sécurité intérieure)", "ssmsi", 59.06, 2.81, 16.25, 10.78,
  "Dares (labour)", "Dares (travail)", "dares", 11.25, 15.00, 15.31, 10.31,
  "Agreste (agriculture)", "Agreste (agriculture)", "agreste", 40.31, 16.87, 19.69, 14.53,
  "DESL (local authorities)", "DESL (collectivités locales)", "desl", 75.31, 15.00, 13.75, 10.78,
  "MEDES (youth and sports)", "MEDES (jeunesse et sports)", "medes", 17.19, 29.05, 18.12, 12.65,
  "SSER (justice)", "SSER (justice)", "sser", 69.38, 29.05, 14.06, 10.78,
  "Drees (health and social affairs)", "Drees (santé et solidarités)", "drees", 1.88, 44.24, 15.31, 10.59,
  "Insee", "Insee", "insee", 39.25, 43.30, 22.00, 12.00,
  "DSED (immigration)", "DSED (immigration)", "dsed", 82.81, 44.24, 15.31, 11.06,
  "SDES (energy, transport, housing, environment)", "SDES (énergie, transports, logement, environnement)", "sdes", 17.38, 57.36, 17.31, 12.75,
  "SDessi (civil service)", "SDessi (fonction publique)", "dgafp", 66.12, 57.17, 17.31, 10.50,
  "DEPS (culture)", "DEPS (culture)", "deps", 11.25, 73.29, 14.69, 11.06,
  "DESF (taxation)", "DESF (fiscalité)", "desf", 43.00, 70.48, 14.19, 11.06,
  "DSECE (foreign trade)", "DSECE (commerce extérieur)", "douanes", 71.56, 73.29, 17.50, 10.87,
  "DEPP (education)", "DEPP (éducation)", "depp", 27.69, 86.41, 14.50, 12.18,
  "SIES (higher education and research)", "SIES (enseignement supérieur et recherche)", "sies", 59.88, 86.41, 14.19, 12.18
)
.ssp$angle <- c(s2e = -22.5, ssmsi = 24, dares = 247.5, agreste = -66, desl = -45,
                medes = 90, sser = 0, drees = 157.5, insee = NA, dsed = 45, sdes = -90,
                dgafp = 204, deps = 135, desf = 225, douanes = 180, depp = 67.5,
                sies = 114)[.ssp$src]

.SSP_IMG <- "https://fgeerolf.com/bib/insee/blogInsee_2025_08_l_insee_et_les_services_statistiques_ministeriels_"

# Ajoute à .ssp le nombre de pages (n) et l'infobulle (lab)
.ssp_labels <- function(datasets, lang) {
  fr <- lang == "fr"
  d <- .ssp
  n <- table(datasets$source)
  d$n <- ifelse(d$src %in% names(n), as.integer(n[d$src]), 0L)
  nom <- if (fr) d$name_fr else d$name
  d$lab <- ifelse(d$n > 0,
                  sprintf(if (fr) "%s : %s pages de données" else "%s: %s dataset pages", nom, d$n),
                  sprintf(if (fr) "%s : pas encore de page" else "%s: no pages yet", nom))
  d
}

ssp_map_logos <- function(datasets, lang = "fr", data_url = "https://fgeerolf.com/data/") {
  d <- .ssp_labels(datasets, lang)
  cat('<style>
.ssp-map { position: relative; max-width: 960px; margin: .5rem auto 1.5rem; }
.ssp-map img { width: 100%; height: auto; display: block; }
.ssp-map a, .ssp-map span { position: absolute; border-radius: 8px; }
.ssp-map a { transition: background .15s, box-shadow .15s; }
.ssp-map a:hover, .ssp-map a:focus { background: rgba(122, 87, 255, .08); box-shadow: 0 0 0 2px #7A57FF; outline: none; }
.ssp-map span { background: rgba(255, 255, 255, .72); cursor: default; }
</style>
<div class="ssp-map">
<img src="', .SSP_IMG, 'fig1-1-scaled.png" alt="',
      if (lang == "fr") "L\'Insee et les services statistiques ministériels" else
        "Insee and the French ministerial statistical offices", '">\n', sep = "")
  pos <- sprintf("left:%.2f%%;top:%.2f%%;width:%.2f%%;height:%.2f%%", d$x, d$y, d$w, d$h)
  cat(ifelse(d$n > 0,
             sprintf('<a href="%s%s/" style="%s" title="%s" aria-label="%s"></a>\n',
                     data_url, d$src, pos, d$lab, d$lab),
             sprintf('<span style="%s" title="%s"></span>\n', pos, d$lab)), sep = "")
  cat("</div>\n")
}

# Fleur : calque SVG aux dimensions 1600 x 1340 de l'image. Chaque pétale est une
# demi-ellipse (603 x 69) centrée en (838, 667), coupée au bord du disque (rayon 178) et
# tournée de `angle`. Les pétales intermédiaires (ni droits ni à 45°) sont dessinés devant
# les autres et le disque de l'Insee devant tous : même ordre ici, pour que le clic tombe
# sur la forme visible.
ssp_map_fleur <- function(datasets, lang = "fr", data_url = "https://fgeerolf.com/data/") {
  d <- .ssp_labels(datasets, lang)
  d <- d[d$n > 0, ]
  devant <- ifelse(is.na(d$angle), 2, as.integer(d$angle %% 45 != 0))
  d <- d[order(devant, d$angle %% 360), ]
  forme <- ifelse(is.na(d$angle),
                  '<circle cx="838" cy="667" r="178"/>',
                  sprintf('<path d="M771.7 501.8A69 603 0 0 1 904.3 501.8A178 178 0 0 0 771.7 501.8Z" transform="rotate(%s 838 667)"/>', d$angle))
  alt <- if (lang == "fr") "Domaines couverts par l'Insee et les services statistiques ministériels" else
    "Domains covered by Insee and the French ministerial statistical offices"
  # Bloc HTML brut : sinon Pandoc lit le SVG comme du Markdown et en sort le disque
  cat('\n```{=html}
<style>
.ssp-fleur { position: relative; max-width: 960px; margin: .5rem auto 1.5rem; }
.ssp-fleur img { width: 100%; height: auto; display: block; }
.ssp-fleur svg { position: absolute; inset: 0; width: 100%; height: 100%; }
.ssp-fleur path, .ssp-fleur circle { fill: transparent; stroke: transparent; stroke-width: 5; transition: fill .15s, stroke .15s; }
.ssp-fleur a:hover *, .ssp-fleur a:focus * { fill: rgba(122, 87, 255, .12); stroke: #7A57FF; }
.ssp-fleur a:focus { outline: none; }
</style>
<div class="ssp-fleur">
<img src="', .SSP_IMG, 'fig2-scaled.png" alt="', alt, '">
<svg viewBox="0 0 1600 1340" role="group" aria-label="', alt, '">\n', sep = "")
  cat(sprintf('<a href="%s%s/" aria-label="%s"><title>%s</title>%s</a>\n',
              data_url, d$src, d$lab, d$lab, forme), sep = "")
  cat("</svg>\n</div>\n```\n")
}
