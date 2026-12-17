#!/usr/bin/env Rscript
# ---------------------------------------------------------------------------
# code/_seo_search.R  ->  data/search.json
# ---------------------------------------------------------------------------
# One flat JSON index of the whole catalog (every source, dataset and theme)
# for the client-side search box in data/index.qmd (data/search.js). Static
# file, no server: regenerated whenever the catalog changes.
#
# Run standalone            :  Rscript code/_seo_search.R
# or let data/_datasets.R source() it after it rewrites _datasets.RData.
#
# Record shape (keys kept short, the file ships to every visitor):
#   k  kind        "s" source | "d" dataset | "t" theme
#   s  source/theme slug
#   d  dataset slug           (kind "d" only)
#   t  title / label
#   u  absolute URL
#   m  last-modified date "YYYY-MM-DD"  (omitted when unknown)
#   r  rank_score (audience, GoatCounter) rounded 3dp  (omitted when 0 / NA)
#   f  number of chart images on the page (page "richness")  (omitted when 0)
#   i  theme rows only: Bootstrap Icons name from data/_theme_icons.csv,
#      shown by search.js in place of the source logo (omitted if none)
# search.js turns r + f into gentle log-scaled ranking bonuses.
# ---------------------------------------------------------------------------

suppressWarnings(suppressMessages(library(dplyr)))

root      <- here::here()
data_dir  <- file.path(root, "data")
out_file  <- file.path(data_dir, "search.json")
source(file.path(root, "code", "_seo_common.R"))
BASE      <- SEO_BASE
as_day    <- seo_as_day
clean_title <- function(title, slug) seo_clean_title(title, slug)

if (!exists("datasets")) load(file.path(data_dir, "_datasets.RData"))
if (!exists("themes"))   load(file.path(data_dir, "_themes.RData"))

# audience score for sources & theme pages (datasets already carry rank_score
# via _datasets.R). pageviews_source keys on the /data/<x>/ or /data/<x>.html
# path stem, so it covers both.
pv_src <- local({
  f <- file.path(data_dir, "_pageviews.RData")
  if (!file.exists(f)) return(setNames(numeric(0), character(0)))
  e <- new.env(); try(load(f, e), silent = TRUE)
  if (!exists("pageviews_source", e)) return(setNames(numeric(0), character(0)))
  s <- e$pageviews_source
  setNames(s$rank_score, s$source)
})

# chart count on a page = .png files under <render_root>/<...>_files/figure-html/.
# render_root is the local build tree; on CI (no tree) f is simply omitted and
# the committed search.json keeps the counts from the last local run.
render_root <- path.expand("~/iCloud/website/data")
n_figs <- function(stub) {   # stub = "insee/CHOMAGE..." or "chomage"
  d <- file.path(render_root, paste0(stub, "_files"), "figure-html")
  if (dir.exists(d)) length(list.files(d, pattern = "\\.png$")) else 0L
}
rk <- function(x) ifelse(is.na(x) | x == 0, NA_real_, round(x, 3))

# Country / language hints so "german inflation", "french gdp", "uk debt"…
# match even though the titles say "Germany" / nothing / "United Kingdom".
SRC_KW <- c(
  acoss = "france french", acpr = "france french", ademe = "france french",
  aft = "france french", bdf = "france french banque de france",
  insee = "france french", ipp = "france french", ined = "france french",
  dares = "france french", drees = "france french", dvf = "france french",
  cre = "france french", mtes = "france french", sdes = "france french",
  olap = "france french paris", rei = "france french", citepa = "france french",
  douanes = "france french", dgafp = "france french", notaires = "france french",
  bea = "united states us usa american", bls = "united states us usa american",
  frb = "united states us usa american federal reserve",
  "frb-ny" = "united states us usa american",
  fred = "united states us usa american", census = "united states us usa american",
  cbp = "united states us usa american", fhfa = "united states us usa american",
  freddie = "united states us usa american", zillow = "united states us usa american",
  shiller = "united states us usa american", "fama-french" = "united states us usa american",
  us = "united states us usa american", "dallas-fed" = "united states us usa american",
  "john-fernald-tfp" = "united states us usa american",
  buba = "germany german deutschland", destatis = "germany german deutschland",
  ons = "united kingdom uk britain british", boe = "united kingdom uk britain british",
  ecb = "euro area eurozone europe european", eurostat = "european union europe eu european",
  ec = "european union europe eu european", ameco = "european union europe eu european",
  statjp = "japan japanese", rba = "australia australian")

# --- datasets --------------------------------------------------------------
ds <- datasets %>%
  filter(!is.na(source), nzchar(source), source != ".",
         !is.na(dataset), nzchar(dataset)) %>%
  transmute(
    k = "d",
    s = source,
    d = dataset,
    t = clean_title(Title, dataset),
    c = unname(SRC_KW[source]),
    u = sprintf("%s/data/%s/%s.html", BASE, source, dataset),
    m = as_day(pmax(as.Date(data_updated), as.Date(`.html`), na.rm = TRUE)),
    r = rk(rank_score),
    f = mapply(function(s, d) n_figs(file.path(s, d)), source, dataset, USE.NAMES = FALSE)
  )

curated <- seo_curated_sources(data_dir)

src_n <- datasets %>%
  filter(!is.na(source), nzchar(source), source != ".") %>%
  group_by(s = source) %>%
  summarise(n = dplyr::n(),
            m = as_day(max(pmax(as.Date(data_updated), as.Date(`.html`),
                                na.rm = TRUE), na.rm = TRUE)),
            .groups = "drop")

all_src <- union(src_n$s, curated$id)
lbl <- setNames(curated$label, curated$id)
src <- tibble(s = all_src) %>%
  left_join(src_n, by = "s") %>%
  transmute(
    k = "s", s, d = NA_character_,
    t = {
      base <- ifelse(s %in% names(lbl), unname(lbl[s]), s)
      ifelse(!is.na(n), sprintf("%s — %d dataset%s", base, n, ifelse(n == 1, "", "s")), base)
    },
    c = unname(SRC_KW[s]),
    u = sprintf("%s/data/%s/", BASE, s),
    m, r = rk(unname(pv_src[s])), f = 0L
  )

# --- themes ---------------------------------------------------------------
theme_icons <- local({
  f <- file.path(data_dir, "_theme_icons.csv")
  m <- if (file.exists(f)) utils::read.csv(f, stringsAsFactors = FALSE) else
    data.frame(theme = character(), icon = character())
  stats::setNames(m$icon, m$theme)
})
th <- themes %>%
  transmute(
    k = "t", s = theme, d = NA_character_,
    t = clean_title(Title, theme),
    u = sprintf("%s/data/%s.html", BASE, theme),
    m = as_day(suppressWarnings(
          as.Date(file.info(file.path(data_dir, paste0(theme, ".qmd")))$mtime))),
    r = rk(unname(pv_src[theme])),
    f = vapply(theme, n_figs, 0L, USE.NAMES = FALSE),
    i = unname(theme_icons[theme])
  )

idx <- bind_rows(src, th, ds)

# Drop NA / empty / zero optional keys row-by-row so the payload stays small.
records <- lapply(seq_len(nrow(idx)), function(i) {
  row <- as.list(idx[i, ])
  row <- row[!vapply(row, function(v)
      is.na(v) || (is.character(v) && !nzchar(v)) || (is.numeric(v) && v == 0),
      logical(1))]
  row
})

# Source slugs that have a logo at /data/logos/<slug>.png — the widget shows
# it next to the result so you can tell insee / eurostat / oecd apart at a
# glance. Shipped once as a top-level list, not per record.
# The PNGs live only in ~/iCloud (not in git); data/logos/logos.txt is the
# committed manifest -- read it, fall back to a directory scan if absent.
logo_mf <- file.path(data_dir, "logos", "logos.txt")
logos <- if (file.exists(logo_mf)) trimws(readLines(logo_mf, warn = FALSE)) else
  sub("\\.png$", "", list.files(file.path(data_dir, "logos"), pattern = "\\.png$"))
logos <- sort(logos[logos %in% unique(idx$s)])

json  <- jsonlite::toJSON(records, auto_unbox = TRUE, null = "null")
lgj   <- jsonlite::toJSON(logos, auto_unbox = FALSE)
writeLines(paste0("{\"generated\":\"", format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                  "\",\"n\":", length(records),
                  ",\"logos\":", lgj,
                  ",\"items\":", json, "}"),
           out_file, useBytes = TRUE)

message(sprintf(paste("[_seo_search] %d items (%d sources, %d themes, %d datasets),",
                      "%d logos, %d with chart counts, %d with audience -> %s"),
                length(records), nrow(src), nrow(th), nrow(ds), length(logos),
                sum(idx$f > 0, na.rm = TRUE), sum(!is.na(idx$r)),
                sub(paste0("^", root, "/?"), "", out_file)))
