# Graphiques interactifs (ggiraph) des pages thèmes compilées en CI, nourris
# par theme_series() (_rinit.R). Survoler un mois affiche toutes les séries
# de ce mois dans une bulle ; survoler une courbe la met en avant.
#
#   source(here::here("code", "theme_hover.R"))
#   hover_lines(df, colors, ylab = "Glissement annuel", unit = "%")
#   hover_bars(df, colors, total = "PIB")   # barres empilées + total
#   # df : date, series (libellé), value ; mensuel, trimestriel ou annuel
#
# En sortie non HTML (PDF), renvoie le ggplot statique.
#
# Langue : options(hc.lang = "en") dans le chunk de configuration d'une page en
# anglais (mois, trimestres « Q3 2026 », point décimal).

hover_en <- function() identical(getOption("hc.lang", "fr"), "en")
if (!exists("page_en")) source(here::here("code", "pages_en.R"))  # libellés français des pages anglaises

hover_girafe <- function(p, width = 9, height = 4.8) {
  if (exists("theme_series_seen") && length(theme_series_seen$names)) {
    theme_series_seen$last <- theme_series_seen$names; theme_series_seen$names <- NULL
  }
  if (!knitr::is_html_output()) return(p)
  ggiraph::girafe(
    ggobj = p, width_svg = width, height_svg = height,
    options = list(
      ggiraph::opts_tooltip(css = paste(
        "background:#ffffff; color:#191919; border:1px solid #d9d9d9; border-radius:6px;",
        "padding:6px 9px; font-family:system-ui,sans-serif; font-size:12px; line-height:1.45;",
        "box-shadow:0 2px 6px rgba(0,0,0,.15);"), opacity = 1, use_fill = FALSE),
      ggiraph::opts_hover(css = "fill:#2c3e50; fill-opacity:.07; stroke:none;"),
      ggiraph::opts_hover_key(css = "stroke-width:2.6px;"),
      ggiraph::opts_toolbar(saveaspng = FALSE),
      ggiraph::opts_sizing(rescale = TRUE)))
}

hover_num <- function(x, digits = 1, unit = "", sign = FALSE) {
  x <- round(x, digits) + 0  # + 0 : pas de « -0,0 »
  s <- formatC(x, format = "f", digits = digits, decimal.mark = if (hover_en()) "." else ",",
               big.mark = if (hover_en()) "," else " ")
  if (sign) s <- ifelse(!is.na(x) & x > 0, paste0("+", s), s)
  ifelse(is.na(x), "–", paste0(s, unit))
}

hover_month <- function(d) {
  m <- if (hover_en()) month.abb else c("janv.", "févr.", "mars", "avr.", "mai", "juin", "juil.", "août",
                                         "sept.", "oct.", "nov.", "déc.")
  paste(m[as.integer(format(d, "%m"))], format(d, "%Y"))
}

# Étiquettes d'axe : juste assez de décimales pour distinguer les graduations.
hover_axis <- function(unit, digits = NULL) function(x) {
  v <- x[!is.na(x)]
  d <- if (!is.null(digits)) digits else if (all(abs(v - round(v)) < 1e-9)) 0 else
    if (all(abs(10 * v - round(10 * v)) < 1e-9)) 1 else 2
  hover_num(x, d, unit)
}

# Libellé de la période selon la fréquence (pas en jours entre deux dates).
hover_period <- function(d, step = 30) {
  if (step > 300) return(format(d, "%Y"))
  if (step > 80) return(paste0(if (hover_en()) "Q" else "T", (as.integer(format(d, "%m")) + 2) %/% 3, " ", format(d, "%Y")))
  hover_month(d)
}

hover_step <- function(dates) { s <- as.numeric(stats::median(diff(sort(unique(dates))))); if (is.na(s)) 30 else s }

# Une bande verticale invisible par période : survol -> bulle avec tous les chiffres.
hover_tips <- function(df, colors, digits, unit, sign) {
  step <- hover_step(df$date)
  df |>
    dplyr::arrange(date, series) |>
    dplyr::group_by(date) |>
    dplyr::summarise(tip = paste0(
      "<b>", hover_period(date[1], step), "</b><br>",
      paste0('<span style="color:', colors[as.character(series)], '">&#9644;</span> ',
             series, if (hover_en()) ": <b>" else " : <b>", hover_num(value, digits, if (length(unit) > 1) unit[as.character(series)] else unit, sign),
             "</b>", collapse = "<br>")),
      .groups = "drop") |>
    dplyr::mutate(xmin = date - step / 2, xmax = date + step / 2)
}

# Date du jour au format court (« 18 déc. 2026 » / « 18 Dec 2026 »).
hover_day <- function(d) paste(as.integer(format(d, "%d")), hover_month(d))

# Ligne d'information sous le titre : dernier point (par série si les dates
# diffèrent) et date de mise à jour des données (data/_series/_meta.csv, pour
# les séries lues par theme_series() depuis le graphique précédent).
hover_info <- function(df) {
  step <- hover_step(df$date)
  last <- df |> dplyr::group_by(series) |> dplyr::summarise(d = max(date), .groups = "drop")
  dmax <- max(last$d)
  late <- last[last$d < dmax, ]
  txt <- paste0(if (hover_en()) "Latest: " else "Dernier point : ", hover_period(dmax, step))
  if (nrow(late)) {
    and <- if (hover_en()) " and " else " et "
    g <- split(as.character(late$series), late$d)
    parts <- vapply(names(g), function(d) paste0(hover_period(as.Date(d), step), if (hover_en()) " for " else " pour ",
                                                 paste(g[[d]], collapse = and)), "")
    txt <- paste0(txt, " (", paste(parts, collapse = "; "), ")")
  }
  seen <- if (exists("theme_series_seen")) (if (length(theme_series_seen$names)) theme_series_seen$names else theme_series_seen$last)
  f <- here::here("data", "_series", "_meta.csv")
  if (length(seen) && file.exists(f)) {
    m <- utils::read.csv(f, colClasses = "character")
    u <- suppressWarnings(max(as.Date(m$updated[m$name %in% seen]), na.rm = TRUE))
    if (is.finite(u)) txt <- paste0(txt, if (hover_en()) " · data updated " else " · données mises à jour le ", hover_day(u))
  }
  txt
}

# Étiquettes des dernières valeurs, au bout des courbes (écartées si elles se chevauchent).
hover_end_labels <- function(last, digits, unit, sign, colors) {
  xr <- as.numeric(max(last$date))
  ggrepel::geom_text_repel(
    data = last, ggplot2::aes(date, value, label = hover_num(value, digits, unit, sign), color = series),
    hjust = 0, direction = "y", nudge_x = 0, xlim = c(xr, NA), size = 4, fontface = "bold",
    segment.color = NA, box.padding = .15, min.segment.length = Inf, seed = 1, show.legend = FALSE)
}

hover_theme <- function()
  ggplot2::theme_minimal(base_size = 14) +
  ggplot2::theme(legend.position = "top", legend.justification = "left",
                 panel.grid.minor = ggplot2::element_blank(),
                 plot.subtitle = ggplot2::element_text(color = "#2c3e50", size = 11.5, margin = ggplot2::margin(b = 4)),
                 plot.caption = ggplot2::element_text(color = "#6c757d", size = 10))

# Courbes (mensuelles, trimestrielles ou annuelles). colors : vecteur nommé (libellé -> couleur), dans l'ordre
# de la légende et de la bulle. ref : ligne horizontale (ex. 2 pour la cible).
hover_lines <- function(df, colors, ylab = NULL, unit = "%", digits = 1, sign = TRUE,
                        ref = NULL, ref_label = NULL, caption = NULL, axis_digits = NULL,
                        zero = TRUE, log = FALSE, width = 9, height = 4.8) {
  if (hover_en()) {   # libellés écrits en français dans theme_charts.R
    df$series <- page_en(df$series); names(colors) <- page_en(names(colors))
    ylab <- page_en(ylab); caption <- page_en(caption); unit <- sub("^ (%|pt)$", "\\1", unit)
    unit <- c(pt = " pp", ` Md€` = "bn")[unit] |> dplyr::coalesce(unit) |> unname()
    ref_label <- page_en(ref_label)
  }
  df <- df |>
    dplyr::filter(!is.na(value), series %in% names(colors)) |>
    dplyr::mutate(series = factor(series, levels = names(colors)))
  info <- hover_info(df)
  tips <- hover_tips(df, colors, digits, unit, sign)
  last <- df |> dplyr::group_by(series) |> dplyr::filter(date == max(date)) |> dplyr::ungroup()
  # Place à droite pour les étiquettes : ~12 % de la période affichée.
  span <- as.numeric(diff(range(df$date)))
  lab_x <- max(df$date) + span * .012
  last_lab <- dplyr::mutate(last, date = lab_x)
  p <- ggplot2::ggplot(df) +
    { if (!is.null(ref)) ggplot2::geom_hline(yintercept = ref, linetype = "dashed", color = "#9aa5b1", linewidth = .4) } +
    { if (zero) ggplot2::geom_hline(yintercept = if (log) 1 else 0, color = "#7f8c8d", linewidth = .3) } +
    ggiraph::geom_rect_interactive(
      data = tips, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf,
                                tooltip = tip, data_id = as.character(date)),
      fill = "white", alpha = 0, inherit.aes = FALSE) +
    ggiraph::geom_line_interactive(
      ggplot2::aes(date, value, color = series, data_id = series, tooltip = series),
      linewidth = .9) +
    ggplot2::geom_point(data = last, ggplot2::aes(date, value, color = series), size = 1.6) +
    hover_end_labels(last_lab, digits, unit, sign, colors) +
    ggplot2::scale_color_manual(values = colors, name = NULL) +
    ggplot2::scale_x_date(expand = ggplot2::expansion(mult = c(.01, .13)),
                          breaks = function(l) { b <- scales::breaks_pretty()(l); b[b <= max(df$date) + 31] },
                          date_labels = "%Y") +
    { if (log) ggplot2::scale_y_log10(labels = hover_axis(unit, axis_digits))
      else ggplot2::scale_y_continuous(labels = hover_axis(unit, axis_digits)) } +
    ggplot2::labs(x = NULL, y = ylab, subtitle = info, caption = caption) +
    hover_theme()
  if (!is.null(ref) && !is.null(ref_label))
    p <- p + ggplot2::annotate("text", x = min(df$date), y = ref, label = ref_label,
                               vjust = -.5, hjust = 0, size = 3.6, color = "#6c757d")
  hover_girafe(p, width, height)
}

# Glissement annuel (%) d'un indice mensuel.
yoy <- function(x, lag = 12) 100 * (x / dplyr::lag(x, lag) - 1)

# Barres empilées (contributions) et, si total est donné, le total en points
# noirs reliés. colors : composantes (libellé -> couleur) ; total : libellé de
# la série totale dans df (en tête de bulle).
hover_bars <- function(df, colors, total = NULL, ylab = NULL, unit = if (hover_en()) " pp" else " pt",
                       total_unit = if (hover_en()) "%" else " %", digits = 1,
                       sign = TRUE, caption = NULL, total_color = "#191919",
                       width = 9, height = 4.8) {
  if (hover_en()) {   # libellés écrits en français dans theme_charts.R
    df$series <- page_en(df$series); names(colors) <- page_en(names(colors))
    ylab <- page_en(ylab); caption <- page_en(caption); unit <- sub("^ (%|pt)$", "\\1", unit)
    unit <- c(pt = " pp", ` Md€` = "bn")[unit] |> dplyr::coalesce(unit) |> unname()
    total <- page_en(total)
  }
  all_cols <- c(if (!is.null(total)) stats::setNames(total_color, total), colors)
  units <- c(if (!is.null(total)) stats::setNames(total_unit, total),
             stats::setNames(rep(unit, length(colors)), names(colors)))
  df <- df |> dplyr::filter(!is.na(value), series %in% names(all_cols)) |>
    dplyr::mutate(series = factor(series, levels = names(all_cols)))
  info <- hover_info(df)
  tips <- hover_tips(df, all_cols, digits, units, sign)
  lab_s <- if (!is.null(total)) total else names(colors)[1]
  lab_d <- df |> dplyr::filter(series == lab_s) |> dplyr::filter(date == max(date))
  comp <- df |> dplyr::filter(series %in% names(colors)) |>
    dplyr::mutate(series = factor(as.character(series), levels = rev(names(colors))))
  step <- hover_step(df$date)
  p <- ggplot2::ggplot() +
    ggplot2::geom_col(data = comp, ggplot2::aes(date, value, fill = series),
                      width = step * .8, position = "stack") +
    ggplot2::geom_hline(yintercept = 0, color = "#7f8c8d", linewidth = .3) +
    { if (!is.null(total)) list(
        ggplot2::geom_line(data = dplyr::filter(df, series == total), ggplot2::aes(date, value),
                           color = total_color, linewidth = .5),
        ggplot2::geom_point(data = dplyr::filter(df, series == total), ggplot2::aes(date, value),
                            color = total_color, size = 1.4)) } +
    ggiraph::geom_rect_interactive(
      data = tips, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf,
                                tooltip = tip, data_id = as.character(date)),
      fill = "white", alpha = 0, inherit.aes = FALSE) +
    ggplot2::geom_text(data = lab_d, ggplot2::aes(date, value, label = hover_num(value, digits, units[[lab_s]], sign)),
                       vjust = ifelse(lab_d$value >= 0, -.6, 1.6), size = 4, fontface = "bold",
                       color = all_cols[[lab_s]]) +
    ggplot2::scale_fill_manual(values = colors, breaks = names(colors), name = NULL) +
    ggplot2::scale_x_date(expand = ggplot2::expansion(mult = c(.01, .03))) +
    ggplot2::scale_y_continuous(labels = hover_axis(unit), expand = ggplot2::expansion(mult = c(.06, .1))) +
    ggplot2::labs(x = NULL, y = ylab, subtitle = info, caption = caption) +
    hover_theme()
  hover_girafe(p, width, height)
}

# Glissement sur 4 trimestres (indice trimestriel).
yoy_q <- function(x) yoy(x, 4)
# Cumul d'évolutions trimestrielles (%) sur 4 trimestres.
cum4 <- function(g) 100 * (exp(zoo::rollsumr(log(1 + g / 100), 4, fill = NA)) - 1)
# Moyenne / somme mobile sur k périodes.
roll_sum <- function(x, k = 12) as.numeric(stats::filter(x, rep(1, k), sides = 1))
# Base 100 à la date d0.
rebase <- function(x, date, d0) 100 * x / x[date == as.Date(d0)][1]
# Premier jour du trimestre.
quarter_start <- function(d) as.Date(paste0(format(d, "%Y-"), sprintf("%02d", (as.integer(format(d, "%m")) - 1) %/% 3 * 3 + 1), "-01"))
