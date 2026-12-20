# Graphiques interactifs (ggiraph) des pages thèmes compilées en CI, nourris
# par theme_series() (_rinit.R). Survoler un mois affiche toutes les séries
# de ce mois dans une bulle ; survoler une courbe la met en avant.
#
#   source(here::here("code", "theme_hover.R"))
#   hover_lines(df, ylab = "Glissement annuel", unit = "%")
#   # df : date, series (libellé), value
#
# En sortie non HTML (PDF), renvoie le ggplot statique.

hover_girafe <- function(p, width = 9, height = 4.8) {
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
  s <- formatC(x, format = "f", digits = digits, decimal.mark = ",", big.mark = " ")
  if (sign) s <- ifelse(!is.na(x) & x > 0, paste0("+", s), s)
  ifelse(is.na(x), "–", paste0(s, unit))
}

hover_month <- function(d) {
  m <- c("janv.", "févr.", "mars", "avr.", "mai", "juin", "juil.", "août",
         "sept.", "oct.", "nov.", "déc.")
  paste(m[as.integer(format(d, "%m"))], format(d, "%Y"))
}

# Courbes mensuelles. colors : vecteur nommé (libellé -> couleur), dans l'ordre
# de la légende et de la bulle. ref : ligne horizontale (ex. 2 pour la cible).
hover_lines <- function(df, colors, ylab = NULL, unit = "%", digits = 1, sign = TRUE,
                        ref = NULL, ref_label = NULL, caption = NULL,
                        width = 9, height = 4.8) {
  df <- df |>
    dplyr::filter(!is.na(value), series %in% names(colors)) |>
    dplyr::mutate(series = factor(series, levels = names(colors)))
  # Une bande verticale invisible par mois : survol -> bulle avec tous les chiffres.
  step <- as.numeric(stats::median(diff(sort(unique(df$date)))))
  tips <- df |>
    dplyr::arrange(date, series) |>
    dplyr::group_by(date) |>
    dplyr::summarise(tip = paste0(
      "<b>", hover_month(date[1]), "</b><br>",
      paste0('<span style="color:', colors[as.character(series)], '">&#9644;</span> ',
             series, " : <b>", hover_num(value, digits, unit, sign), "</b>", collapse = "<br>")),
      .groups = "drop") |>
    dplyr::mutate(xmin = date - step / 2, xmax = date + step / 2)
  last <- df |> dplyr::group_by(series) |> dplyr::filter(date == max(date)) |> dplyr::ungroup()
  p <- ggplot2::ggplot(df) +
    { if (!is.null(ref)) ggplot2::geom_hline(yintercept = ref, linetype = "dashed", color = "#9aa5b1", linewidth = .4) } +
    ggplot2::geom_hline(yintercept = 0, color = "#7f8c8d", linewidth = .3) +
    ggiraph::geom_rect_interactive(
      data = tips, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf,
                                tooltip = tip, data_id = as.character(date)),
      fill = "white", alpha = 0, inherit.aes = FALSE) +
    ggiraph::geom_line_interactive(
      ggplot2::aes(date, value, color = series, data_id = series, tooltip = series),
      linewidth = .9) +
    ggplot2::geom_point(data = last, ggplot2::aes(date, value, color = series), size = 1.6) +
    ggplot2::scale_color_manual(values = colors, name = NULL) +
    ggplot2::scale_x_date(expand = ggplot2::expansion(mult = c(.01, .02))) +
    ggplot2::scale_y_continuous(labels = function(x) hover_num(x, 0, unit)) +
    ggplot2::labs(x = NULL, y = ylab, caption = caption) +
    ggplot2::theme_minimal(base_size = 14) +
    ggplot2::theme(legend.position = "top", legend.justification = "left",
                   panel.grid.minor = ggplot2::element_blank(),
                   plot.caption = ggplot2::element_text(color = "#6c757d", size = 10))
  if (!is.null(ref) && !is.null(ref_label))
    p <- p + ggplot2::annotate("text", x = min(df$date), y = ref, label = ref_label,
                               vjust = -.5, hjust = 0, size = 3.6, color = "#6c757d")
  hover_girafe(p, width, height)
}

# Glissement annuel (%) d'un indice mensuel.
yoy <- function(x, lag = 12) 100 * (x / dplyr::lag(x, lag) - 1)
