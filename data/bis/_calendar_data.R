# BIS release calendar, read from the JSON API behind data.bis.org/release-calendar
# (the full calendar, past releases included). Shared by data/bis/calendar.qmd (built by
# the CI, GitHub repo) and data/bis/index.qmd (rendered locally, Dropbox): keep both
# copies of this file identical.

# Theme of each statistical domain (category_id), for the colours of the calendar
bis_theme_of <- c(CBPOL = "Policy rates and central banks", CBTA = "Policy rates and central banks",
                  CPI = "Prices", RPP = "Prices", CPP = "Prices",
                  EER = "Exchange rates", XRU = "Exchange rates",
                  CBS = "Banking and credit", LBS = "Banking and credit", GLI = "Banking and credit",
                  TOTAL_CREDIT = "Banking and credit", CREDIT_GAPS = "Banking and credit", DSR = "Banking and credit",
                  IDS = "Securities and derivatives", DSS = "Securities and derivatives", XTD_DER = "Securities and derivatives",
                  OTC_DER = "Securities and derivatives", DER = "Securities and derivatives")
# Local page of each domain on this site (data/bis/*.qmd)
bis_page_of <- c(CBPOL = "CBPOL", CBTA = "CBTA", CPI = "CPI", EER = "EER", XRU = "XRU", CBS = "CBS", LBS = "LBS_D",
                 GLI = "GLI", TOTAL_CREDIT = "TOTAL_CREDIT", CREDIT_GAPS = "CREDIT_GAP", DSR = "DSR", IDS = "DEBTSEC",
                 DSS = "NA_SEC_DSS", XTD_DER = "XTD", OTC_DER = "OTC", DER = "DER", RPP = "SELECTED_PP",
                 CPP = "CPP", CPMI_CT = "CPMI_CT1", CPMI_FMI = "CPMI_CT2")

# Data frame with Date, Theme, page and the API columns (category_id, category_name,
# release_type, time_period); NULL if the API stays unreachable after `tries` attempts.
bis_calendar <- function(tries = 4) {
  url <- "https://data.bis.org/api/v0/releasecalendar"
  raw <- NULL
  for (i in seq_len(tries)) {
    raw <- tryCatch({
      r <- httr::GET(url, httr::user_agent("Mozilla/5.0 (compatible; fgeerolf.com)"), httr::timeout(60))
      httr::stop_for_status(r)
      jsonlite::fromJSON(httr::content(r, "text", encoding = "UTF-8"))
    }, error = function(e) { message("BIS, try ", i, "/", tries, ": ", conditionMessage(e)); NULL })
    if (!is.null(raw) && NROW(raw) > 0) break
    if (i < tries) Sys.sleep(10 * i)
  }
  if (is.null(raw) || !NROW(raw)) return(NULL)
  raw |>
    dplyr::mutate(Date = as.Date(release_date, format = "%Y/%m/%d"),
                  Theme = dplyr::coalesce(unname(bis_theme_of[category_id]), "Other"),
                  page = unname(bis_page_of[category_id]),
                  page = ifelse(category_id == "RPP" & grepl("^Detailed", release_type), "DPP", page)) |>
    dplyr::filter(!is.na(Date)) |>
    dplyr::arrange(Date)
}

# Types (legend and colours) and events in the format of code/calendar_widget.R
bis_types <- function(calendar) {
  themes <- c("Policy rates and central banks", "Prices", "Exchange rates", "Banking and credit",
              "Securities and derivatives", "Other")
  types <- data.frame(k = themes, label = themes,
                      short = c("Policy rates", "Prices", "Exchange rates", "Banking", "Securities", "Other"),
                      color = c("#1f4e79", "#e76f51", "#2a9d8f", "#7a57ff", "#e9a23b", "#8d99ae"))
  types[types$k %in% calendar$Theme, ]
}
bis_events <- function(calendar, from) {
  calendar |>
    dplyr::filter(Date >= from) |>
    dplyr::transmute(d = Date, t = category_name, c = time_period, k = Theme,
                     f = paste0(category_id, " · ", release_type), u = ifelse(is.na(page), NA, paste0(page, ".html")))
}
