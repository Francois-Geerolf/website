# Pages d'accueil des sources (data/<source>/index.qmd) : graphiques clés,
# cartes par thème, tableau complet filtrable par thème.
#
# Versionné dans github (code/source_index.R) et lié dans iCloud
# (~/iCloud/website/code/source_index.R -> ici), car les pages Insee se
# compilent en CI (github) et Eurostat / OCDE / FRED en local (iCloud).
# S'appuie sur `datasets` (_datasets.RData) et ig_d(), chargés par _rinit.R.
#
#   source(here::here("code", "source_index.R"))
#   d <- si_prepare("eurostat", si_rules$eurostat)
#   si_css(); si_tiles("eurostat", tiles); si_cards(d, si_info$eurostat, "en"); si_table(d, "en")

# ---------------------------------------------------------------------------
# Classement
# ---------------------------------------------------------------------------

# rules : list(levels = <thèmes dans l'ordre d'affichage>,
#              rules  = list(c(thème, motif identifiant, motif intitulé), ...))
# Première règle qui correspond l'emporte ; NA = pas de motif ; le motif sur
# l'identifiant est sensible à la casse, celui sur l'intitulé non.
si_classify <- function(dataset, Title, rules, other = NULL) {
  Title <- dplyr::coalesce(Title, "")
  out <- rep(NA_character_, length(dataset))
  for (r in rules$rules) {
    hit <- is.na(out) & (
      (if (!is.na(r[2])) grepl(r[2], dataset, perl = TRUE) else FALSE) |
      (if (!is.na(r[3])) grepl(r[3], Title, ignore.case = TRUE, perl = TRUE) else FALSE))
    out[hit] <- r[1]
  }
  other <- other %||% utils::tail(rules$levels, 1)
  factor(dplyr::coalesce(out, other), levels = rules$levels)
}
`%||%` <- function(a, b) if (is.null(a)) b else a

# Catalogue du site, chargé dans un environnement privé : certaines pages
# (oecd/index.qmd) écrasent la variable globale `datasets` avec leur propre table.
si_catalog <- function() {
  f <- c(path.expand("~/github/website/data/_datasets.RData"),
         here::here("data", "_datasets.RData"))
  f <- f[file.exists(f)][1]
  e <- new.env()
  load(f, envir = e)
  e$datasets
}

si_prepare <- function(source_name, rules, catalog = si_catalog()) {
  catalog |>
    dplyr::filter(source == source_name) |>
    dplyr::mutate(
      theme  = si_classify(dataset, Title, rules),
      titre  = dplyr::coalesce(Title, dataset),
      titre  = ifelse(endsWith(titre, paste0(" - ", dataset)),
                      substr(titre, 1, nchar(titre) - nchar(dataset) - 3), titre),
      titre  = trimws(gsub("\\s+", " ", gsub('^"|"$', "", titre))),
      titre  = ifelse(titre %in% c("", "NA") | titre == dataset, dataset, titre),
      updated = suppressWarnings(pmin(as.Date(data_updated), as.Date(.html), na.rm = TRUE)),
      .rank  = dplyr::coalesce(rank_score, -Inf)) |>
    dplyr::arrange(dplyr::desc(.rank), dplyr::desc(updated))
}

si_check <- function(source_name, rules, n = 14) {
  d <- si_prepare(source_name, rules)
  print(table(d$theme))
  for (th in levels(d$theme)) {
    x <- d[d$theme == th, ]
    if (nrow(x)) cat("\n##", th, nrow(x), ":", paste(utils::head(x$dataset, n), collapse = " | "), "\n")
  }
  invisible(d)
}

# ---------------------------------------------------------------------------
# Rendu
# ---------------------------------------------------------------------------

si_txt <- list(
  fr = list(n = "jeux de données", more = "Voir les %s autres", theme = "Thème",
            title = "Intitulé", updated = "Mise à jour"),
  en = list(n = "datasets", more = "See the %s others", theme = "Topic",
            title = "Title", updated = "Updated"))

si_css <- function() {
  cat('<style>
.si-grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(340px, 1fr)); gap: 1.4rem 1.6rem; margin: 1rem 0 2rem; }
.si-tile h4 { font-size: 1rem; margin: 0 0 .3rem; font-weight: 600; }
.si-tile h4 a { text-decoration: none; }
.si-tile .fg-fig { margin: 0; }
.si-themes { display: grid; grid-template-columns: repeat(auto-fill, minmax(300px, 1fr)); gap: 1rem; margin: 1rem 0 2rem; }
.si-card { border: 1px solid #e3e6ea; border-left: 4px solid var(--c, #7A57FF); border-radius: 8px; padding: .75rem 1rem .6rem; background: #fff; }
.si-card h3 { font-size: 1.02rem; margin: 0 0 .15rem; border: 0; padding: 0; }
.si-card .meta { font-size: .78rem; color: #6c757d; margin-bottom: .45rem; }
.si-card .meta a { color: inherit; text-decoration: underline; text-decoration-color: #c9ced4; }
.si-card ul { list-style: none; padding: 0; margin: 0; font-size: .86rem; line-height: 1.35; }
.si-card li { padding: .18rem 0; border-top: 1px dotted #eceef1; }
.si-card li:first-child { border-top: 0; }
.si-card li code { font-size: .72rem; color: #8a929b; background: none; padding: 0; margin-left: .25rem; }
.si-card details { margin-top: .4rem; font-size: .82rem; }
.si-card details summary { cursor: pointer; color: #7A57FF; }
.si-card details ul { max-height: 22rem; overflow-y: auto; margin-top: .3rem; }
.si-tile img.figure-img { cursor: zoom-in; }
.si-zoom { position: fixed; inset: 0; z-index: 2000; display: none; align-items: center; justify-content: center;
           background: rgba(20, 22, 26, .82); cursor: zoom-out; padding: 2vh 2vw; }
.si-zoom.on { display: flex; }
.si-zoom img { max-width: 96vw; max-height: 92vh; background: #fff; border-radius: 4px; box-shadow: 0 8px 40px rgba(0,0,0,.45); }
.si-zoom .cap { position: absolute; top: .8rem; left: 1rem; right: 3rem; color: #fff; font-size: 1rem; }
.si-zoom .x { position: absolute; top: .4rem; right: 1rem; color: #fff; font-size: 2rem; line-height: 1; }
</style>
<div class="si-zoom" role="dialog" aria-modal="true" aria-label="Chart"><div class="cap"></div><span class="x" aria-hidden="true">&times;</span><img alt=""></div>
<script>
(function () {
  var box = document.currentScript.previousElementSibling;
  document.body.appendChild(box);
  var big = box.querySelector("img"), cap = box.querySelector(".cap");
  function close() { box.classList.remove("on"); big.removeAttribute("src"); document.body.style.overflow = ""; }
  document.addEventListener("click", function (e) {
    var img = e.target.closest && e.target.closest(".si-tile img.figure-img");
    if (img) {
      var h = img.closest(".si-tile").querySelector("h4");
      big.src = img.currentSrc || img.src;
      cap.textContent = h ? h.textContent.trim() : "";
      box.classList.add("on"); document.body.style.overflow = "hidden";
    } else if (box.classList.contains("on") && box.contains(e.target)) close();
  });
  document.addEventListener("keydown", function (e) { if (e.key === "Escape" && box.classList.contains("on")) close(); });
})();
</script>\n')
}

# tiles : tibble(titre, dataset, chunk, page) ; page = NA -> pas de lien.
si_tiles <- function(source_name, tiles) {
  cat('<div class="si-grid">\n')
  for (i in seq_len(nrow(tiles))) {
    t <- tiles[i, ]
    h <- if (is.na(t$page)) t$titre else sprintf('<a href="%s">%s</a>', t$page, t$titre)
    cat(sprintf('<div class="si-tile"><h4>%s</h4>\n', h))
    cat(as.character(ig_d(source_name, t$dataset, t$chunk)))
    cat('</div>\n')
  }
  cat('</div>\n')
}

# info : list(<thème> = list(c = couleur, pages = c(libellé = url), d = description))
# Les thèmes absents de info (ex. « Autres ») n'ont pas de carte : ils restent
# dans le tableau complet.
si_cards <- function(d, info, lang = "fr", top_n = 6) {
  tx <- si_txt[[lang]]
  esc <- htmltools::htmlEscape
  li <- function(x) sprintf('<li><a href="%s.html">%s</a><code>%s</code></li>',
                            x$dataset, esc(x$titre), esc(x$dataset))
  cat('<div class="si-themes">\n')
  for (th in names(info)) {
    x <- dplyr::filter(d, theme == th)
    if (nrow(x) == 0) next
    inf <- info[[th]]
    pg <- if (length(inf$pages))
      paste0(" · ", paste(sprintf('<a href="%s">%s</a>', inf$pages, names(inf$pages)), collapse = ", ")) else ""
    # Diversité : une seule base / un seul millésime par famille dans le haut
    # de carte (IPC-2025, IPC-2015 -> IPC ; prc_hicp_manr, prc_hicp_midx gardés).
    fam <- toupper(gsub("[-_]?(19|20)[0-9]{2}(T[1-4]|Q[1-4])?", "", x$dataset))
    fam <- sub("_(ARCHIVE|SNA93|OLD|NEW)$", "", fam)
    top <- utils::head(x[!duplicated(fam), ], top_n)
    rest <- x[!x$dataset %in% top$dataset, ]
    cat(sprintf('<div class="si-card" style="--c:%s"><h3>%s</h3><div class="meta">%s %s%s</div>',
                inf$c, esc(th), nrow(x), tx$n, pg))
    if (!is.null(inf$d)) cat(sprintf('<div class="meta">%s</div>', esc(inf$d)))
    cat('<ul>', paste(vapply(seq_len(nrow(top)), function(i) li(top[i, ]), ""), collapse = ""), '</ul>')
    if (nrow(rest)) cat(sprintf('<details><summary>%s</summary><ul>%s</ul></details>',
                                sprintf(tx$more, nrow(rest)),
                                paste(vapply(seq_len(nrow(rest)), function(i) li(rest[i, ]), ""), collapse = "")))
    cat('</div>\n')
  }
  cat('</div>\n')
}

si_table <- function(d, lang = "fr") {
  tx <- si_txt[[lang]]
  d |>
    dplyr::transmute(
      theme = as.character(theme),
      dataset = sprintf('<a href="https://fgeerolf.com/data/%s/%s.html">%s</a>', source, dataset, dataset),
      titre, updated, Nobs) |>
    reactable::reactable(
      searchable = TRUE, filterable = TRUE,
      pagination = TRUE, defaultPageSize = 10,
      showPageSizeOptions = TRUE, pageSizeOptions = c(10, 25, 50, 100),
      compact = TRUE, resizable = TRUE, highlight = TRUE, wrap = TRUE,
      defaultColDef = reactable::colDef(
        align = "left", headerStyle = list(fontWeight = "bold"),
        style = list(whiteSpace = "normal", wordBreak = "break-word")),
      columns = list(
        theme   = reactable::colDef(name = tx$theme, minWidth = 110, maxWidth = 170),
        dataset = reactable::colDef(html = TRUE, minWidth = 80, maxWidth = 170),
        titre   = reactable::colDef(name = tx$title, minWidth = 160),
        updated = reactable::colDef(name = tx$updated, minWidth = 80, maxWidth = 110, filterable = FALSE),
        Nobs    = reactable::colDef(minWidth = 45, maxWidth = 80, align = "right", filterable = FALSE)))
}

# ---------------------------------------------------------------------------
# Règles et cartes par source
# ---------------------------------------------------------------------------

si_rules <- list()
si_info  <- list()

# --- Eurostat ---------------------------------------------------------------
si_rules$eurostat <- list(
  levels = c("Economy and national accounts", "Business cycle", "Prices and inflation",
             "Labour market", "Earnings and labour costs", "Income, living conditions and wealth",
             "Government finance", "Trade and balance of payments", "Money, interest and exchange rates",
             "Industry, business and innovation", "Energy and environment",
             "Population, migration and health", "Education", "Transport and tourism",
             "Regions and cities", "Other"),
  rules = list(
    c("Regions and cities", "^(nama_10r|lfst_r|met_|tgs|urb_|reg_|demo_r)", "NUTS|metropolitan|by regions"),
    c("Earnings and labour costs", "^(earn_|lc_|nama_10_fte|ei_lmlc|teilm)", "wage|salary|earnings|labour cost"),
    c("Business cycle", "^(ei_bs|ei_bssi|sts_|ei_is|teiis|ei_lmjv)", "sentiment|confidence|business survey|production in industry|production in construction|turnover and volume"),
    c("Energy and environment", "^(nrg_|env_|enpe|sdg_07|sdg_12|sdg_13|ten00|cei_)", "energy|electricity|natural gas|emission|environment|renewable"),
    c("Prices and inflation", "^(prc_|ei_cp|coicop|tec00118|teicp)", "price|HICP|inflation|purchasing power parit"),
    c("Government finance", "^(gov_|tipsgo|spr_|ei_gov|teina2)", "government|tax revenue|social protection"),
    c("Trade and balance of payments", "^(ext_|bop_|tipsbp|tipser|tin00|tipsii|ei_bpm|ei_eteu)", "trade|balance of payments|exports|imports|investment position|current account"),
    c("Money, interest and exchange rates", "^(irt_|ert_|tipspd|ei_mf|tipsps|tipslm)", "interest rate|exchange rate|yield|private sector debt|liabilities"),
    c("Labour market", "^(lfs|une_|jvs_|yth_|ei_lm|tipsun|tesem)", "unemployment|employment|labour|job vacanc|NEET"),
    c("Education", "^(edat|educ|trng)", "education|school|training"),
    c("Industry, business and innovation", "^(sbs_|htec_|rd_|pat_|isoc_|bd_)", "enterprise|R&D|patent|high-tech|business|research"),
    c("Population, migration and health", "^(demo_|cens|migr_|hlth_|proj_|tps000)", "population|migra|health|death|birth|fertility|census|asylum"),
    c("Transport and tourism", "^(mar_|road_|tran_|tour_|avia_|rail_)", "transport|port|tourism|road|rail|container"),
    c("Economy and national accounts", "^(nama_|namq_|nasa_|nasq_|naio_|tec0|tipsau|ei_na|tipsna|eurostat)", "GDP|national accounts|gross domestic|value added|productivity|input-output"),
    c("Income, living conditions and wealth", "^(ilc_|icw_|hbs_)", "income distribution|disposable income|poverty|living conditions|household budget|wealth")))

si_info$eurostat <- list(
  "Economy and national accounts"        = list(c = "#7A57FF", pages = c("Macro" = "../macro.html", "Europe" = "../europe.html"),
                                                d = "GDP and its components, quarterly and annual accounts, sectors, productivity."),
  "Business cycle"                       = list(c = "#E4572E", pages = c("Industry" = "../industry.html"),
                                                d = "Industrial production, construction, retail trade, economic sentiment."),
  "Prices and inflation"                 = list(c = "#F0A202", pages = c("Inflation in Europe" = "../inflation-europe.html"),
                                                d = "HICP, item weights, purchasing power parities, house prices."),
  "Labour market"                        = list(c = "#1B998B", pages = c("Employment" = "../employment.html", "Unemployment" = "../unemployment.html"),
                                                d = "Unemployment, employment rates, labour force survey, NEET."),
  "Earnings and labour costs"            = list(c = "#2E86AB", pages = c("Wages" = "../wages.html"),
                                                d = "Minimum wages, average salaries, labour cost indices."),
  "Income, living conditions and wealth" = list(c = "#A23B72", pages = c("Wealth" = "../wealth.html"),
                                                d = "Income distribution, poverty, household budgets, consumption and wealth."),
  "Government finance"                   = list(c = "#D1495B", pages = c("Public debt" = "../public-debt.html"),
                                                d = "Deficit, debt, revenue and spending by function, taxes."),
  "Trade and balance of payments"        = list(c = "#00798C", pages = c("Trade" = "../trade.html"),
                                                d = "Extra- and intra-EU trade, current account, investment positions."),
  "Money, interest and exchange rates"   = list(c = "#3B8EA5", pages = c("Interest rates" = "../interest-rates.html", "Exchange rates" = "../xrates.html"),
                                                d = "Euro yield curves, long-term rates, exchange rates, private debt."),
  "Industry, business and innovation"    = list(c = "#5C6F7B", pages = c("Productivity" = "../productivity.html"),
                                                d = "Structural business statistics, high-tech, R&D, patents."),
  "Energy and environment"               = list(c = "#66A182", pages = c("Energy" = "../energy.html"),
                                                d = "Energy balances, electricity and gas prices, renewables, environmental taxes."),
  "Population, migration and health"     = list(c = "#8D6A9F", pages = c("Demography" = "../demography.html"),
                                                d = "Population, births and deaths, migration, health spending."),
  "Education"                            = list(c = "#C73E1D", pages = c(),
                                                d = "Educational attainment, early leavers, training."),
  "Transport and tourism"                = list(c = "#6C757D", pages = c(),
                                                d = "Ports and containers, road, tourism."),
  "Regions and cities"                   = list(c = "#ADB5BD", pages = c(),
                                                d = "NUTS 2 and NUTS 3 regions, metropolitan areas."))

# --- OECD -------------------------------------------------------------------
si_rules$oecd <- list(
  levels = c("Outlook and national accounts", "Prices", "Labour market", "Wages, hours and productivity",
             "Taxes and government", "Social spending, pensions and inequality", "Housing",
             "Trade and balance of payments", "Money and finance", "Innovation and R&D",
             "Population, health and education", "Environment and energy",
             "Multi-topic and tools", "Other"),
  rules = list(
    c("Multi-topic and tools", "^(api|OECDDatasetsCorrespondence|DP_LIVE|DP_STAGING|dataset|codelist)", "OECD's API|correspondence|Data Live"),
    c("Taxes and government", "^(REV|TABLE_|CTS|vat|TAX|GOV|GFS|EO_GOV)", "tax|revenue statistics|general government|government expenditure"),
    c("Social spending, pensions and inequality", "^(SOCX|PNNI|PAG|IDD|WEALTH|FAMILY|PENSION|TISP|IDD_)", "social expenditure|pension|income distribution|poverty|wealth|family|inequal"),
    c("Housing", "^(HOUSE|RHPI)", "house price|housing"),
    c("Wages, hours and productivity", "^(AV_AN_WAGE|EAR|RMW|MIN2AVE|MW_|PDB|PDBI|ANHRS|ULC|LEVEL|PROD)", "wage|productivity|hours|unit labour cost|earnings"),
    c("Prices", "^(PRICES|MEI_PRICES|PPP|CPI|PPI)", "price|inflation|purchasing power"),
    c("Labour market", "^(ALFS|IALFS|LFS|EO_NAIRU|STLABOUR|DUR|EMP|UNE|LAB)", "employment|unemployment|labour|workers|part time|collective bargaining"),
    c("Trade and balance of payments", "^(BOP|MEI_TRD|QITS|TIVA|ITCS|BTD|FDI|MEI_BOP|IIP|TOURISM|MTC)", "trade|balance of payments|export|import|current account|direct investment|investment position|tourism|transport costs"),
    c("Money and finance", "^(MEI_FIN|SNA_TABLE6|QASA_TABLE6|FIN|KEI_FIN)", "(?<!non-)financial (accounts|balance)|interest rate|monetary|exchange rate|share price"),
    c("Innovation and R&D", "^(ANBERD|MSTI|GBARD|RD_|PAT|ICT|STAN|BERD)", "R&D|research|patent|innovation|science|venture capital"),
    c("Population, health and education", "^(POP|HEALTH|EAG|EDU|MIG|PISA|REGION|CITIES)", "population|health|education|migration|life expectancy|PISA|student|regional|metropolitan"),
    c("Environment and energy", "^(AIR|GREEN|ENV|ENERGY|IEA)", "environment|emission|energy|green growth"),
    c("Outlook and national accounts", "^(EO|NAAG|SNA_|QNA|QASA|KEI|MEI|CLI|HHDASH|phillips)", "national accounts|GDP|economic outlook|household|disposable income|non-financial accounts|leading indicator|key economic|industrial production|balance sheet|income statement")))

si_info$oecd <- list(
  "Outlook and national accounts"            = list(c = "#7A57FF", pages = c("Macro" = "../macro.html"),
                                                    d = "Economic Outlook, quarterly and annual national accounts, key indicators."),
  "Prices"                                   = list(c = "#F0A202", pages = c("Inflation" = "../inflation.html"),
                                                    d = "Consumer and producer prices, purchasing power parities."),
  "Labour market"                            = list(c = "#1B998B", pages = c("Employment" = "../employment.html", "Unemployment" = "../unemployment.html"),
                                                    d = "Unemployment, employment rates, labour force statistics, NAIRU."),
  "Wages, hours and productivity"            = list(c = "#2E86AB", pages = c("Productivity" = "../productivity.html", "Wages" = "../wages.html"),
                                                    d = "Average wages, hours worked, GDP per hour, productivity by industry."),
  "Taxes and government"                     = list(c = "#D1495B", pages = c("Public debt" = "../public-debt.html"),
                                                    d = "Revenue statistics, income and corporate tax rates, VAT."),
  "Social spending, pensions and inequality" = list(c = "#A23B72", pages = c("Pensions" = "../pensions.html", "Wealth" = "../wealth.html"),
                                                    d = "Social expenditure, pensions at a glance, income and wealth distribution."),
  "Housing"                                  = list(c = "#3B8EA5", pages = c("Housing" = "../housing.html"),
                                                    d = "Nominal and real house prices, price-to-income and price-to-rent ratios."),
  "Trade and balance of payments"            = list(c = "#00798C", pages = c("Trade" = "../trade.html"),
                                                    d = "Current accounts, merchandise and services trade."),
  "Money and finance"                        = list(c = "#5C6F7B", pages = c("Finance" = "../finance.html"),
                                                    d = "Interest rates, monetary aggregates, financial accounts."),
  "Innovation and R&D"                       = list(c = "#66A182", pages = c(),
                                                    d = "Business R&D, government R&D budgets, science and technology indicators."),
  "Population, health and education"         = list(c = "#8D6A9F", pages = c("Demography" = "../demography.html"),
                                                    d = "Population projections, old-age dependency, health, education."),
  "Environment and energy"                   = list(c = "#C73E1D", pages = c(),
                                                    d = "Emissions, green growth, energy."),
  "Multi-topic and tools"                    = list(c = "#ADB5BD", pages = c(),
                                                    d = "Data Live, API, dataset correspondence tables."))

# --- FRED -------------------------------------------------------------------
si_rules$fred <- list(
  levels = c("Output and business cycle", "Prices and inflation", "Labour market and wages",
             "Interest rates, money and exchange rates", "Housing, saving, debt and wealth",
             "Energy", "International", "Other"),
  rules = list(
    c("Output and business cycle", "^(gdp|industry|industrie|recessions|fred_MD)$", NA),
    c("Prices and inflation", "^(inflation|cpi|phillips)$", NA),
    c("Labour market and wages", "^(unr|wage|minimum_wage)$", NA),
    c("Interest rates, money and exchange rates", "^(r|money|xrates)$", NA),
    c("Housing, saving, debt and wealth", "^(housing|saving|wealth|debt)$", NA),
    c("Energy", "^energy$", NA),
    c("International", "^japan$", NA)))

si_info$fred <- list(
  "Output and business cycle"                = list(c = "#7A57FF", pages = c("US macro" = "../macro-us.html"),
                                                    d = "GDP, industrial production and manufacturing, recessions."),
  "Prices and inflation"                     = list(c = "#F0A202", pages = c("Inflation" = "../inflation.html"),
                                                    d = "CPI, PCE, US vs euro area, Phillips curves, inflation expectations."),
  "Labour market and wages"                  = list(c = "#1B998B", pages = c("Unemployment" = "../unemployment.html", "Wages" = "../wages.html"),
                                                    d = "Unemployment, wages and the employment cost index, state minimum wages."),
  "Interest rates, money and exchange rates" = list(c = "#3B8EA5", pages = c("Interest rates" = "../interest-rates.html", "Money" = "../money.html"),
                                                    d = "Fed funds, Treasuries, mortgages, central bank balance sheets, the dollar."),
  "Housing, saving, debt and wealth"         = list(c = "#A23B72", pages = c("Housing" = "../housing.html", "Saving" = "../saving.html"),
                                                    d = "House prices and rents, saving rates, debt, distribution of wealth."),
  "Energy"                                   = list(c = "#66A182", pages = c("Energy" = "../energy.html"),
                                                    d = "Oil and natural gas prices, gasoline."),
  "International"                            = list(c = "#5C6F7B", pages = c(),
                                                    d = "Japan: interventions, rates and stock market."))
