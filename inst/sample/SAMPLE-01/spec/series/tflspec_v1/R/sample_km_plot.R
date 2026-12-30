#' KM curves (a sample content function)
#'
#' A sample of a series function and its definition (tflspec_v1/R/): any R
#' function of the series becomes a card once its roxygen has a
#' `@section tflspec:` (its dictionary entry, below).  It is a content function: it takes the
#' fit and returns the whole figure.  tflspec_v1's
#' templates build this with cards (f_km's content cards), the template to use; this
#' sample shows how a company defines a function of its own, and may be
#' deleted from its copy of the series.
#'
#' @param fit The fit (ggsurvfit::survfit2()).
#' @param type `"survival"` or `"risk"`.
#' @param time_unit The time's unit (days, weeks, months, years): the x
#'   axis's title when `x_label` is empty.
#' @param colours A colour a group; empty for the study's palette.
#' @param linetypes A line type a group; empty for solid lines.
#' @param censor_mark Whether the censored times are marked.
#' @param median_line Whether the median is drawn.
#' @param conf_band `"none"` or `"pointwise"`.
#' @param x_breaks The x axis's breaks (and the risk table's times); none: every 3 months, 4 weeks, 1 year or 7 days by `time_unit`, a longer step when there would be more than 12 steps.
#' @param x_label,y_label The axes' titles; empty for the unit's and the
#'   type's.
#' @param legend_position bottom, right, top, inside or none.
#' @param legend_inside The corner of an inside legend.
#' @param legend_title The legend's title; empty for none.
#' @param risktable Whether the number at risk is shown under the curves.
#' @param risktable_stats,risktable_labels The risk table's statistics and
#'   their headings.
#' @param linewidth,censor_shape,censor_size,risk_text_size The look (the
#'   series' values).
#' @return A ggplot.
#' @section tflspec:
#' ```yaml
#' # label: the card's title in the card editor and the dictionary (en, ja).
#' label: {en: "KM curves", ja: "KM \u66f2\u7dda"}
#' # description: one line saying what the function does (the editor's
#' # help, the AI kit's dictionary).
#' description: "Kaplan-Meier curves of a fit, with the censor marks, the median and the number at risk as asked."
#' # figure: for a figure's function, what it adds: plot (it starts the
#' # figure), layer, scale, theme ...; a table's function has none.
#' figure: plot
#' # stage: where its card goes in the content: mapping (it makes the
#' # table's plan or the plot), finishing (it changes them), output.
#' stage: mapping
#' # rank: its place in the recommended order of the cards (lower first).
#' rank: 10
#' # args: an argument's type (the card's widget and the check).  The
#' # names and defaults come from the function's formals, the help from
#' # @param: write only what they cannot say.
#' args:
#'   fit: {type: object}
#'   type: {type: "enum[survival|risk]"}
#'   time_unit: {type: "enum[days|weeks|months|years]"}
#'   colours: {type: "map<string,colour>"}
#'   linetypes: {type: "map<string,string>"}
#'   censor_mark: {type: logical}
#'   median_line: {type: logical}
#'   conf_band: {type: "enum[none|pointwise]"}
#'   x_breaks: {type: "list<number>"}
#'   x_label: {type: string}
#'   y_label: {type: string}
#'   legend_position: {type: "enum[bottom|right|top|inside|none]"}
#'   legend_inside: {type: "enum[top_right|top_left|bottom_right|bottom_left]"}
#'   legend_title: {type: string}
#'   risktable: {type: logical}
#'   risktable_stats: {type: "list<enum[n.risk|cum.event|cum.censor|n.event|n.censor]>"}
#'   risktable_labels: {type: "map<enum[n.risk|cum.event|cum.censor|n.event|n.censor],string>"}
#'   linewidth: {type: number}
#'   censor_shape: {type: number}
#'   censor_size: {type: number}
#'   risk_text_size: {type: number}
#' ```
sample_km_plot <- function(fit, type = "survival", time_unit = NULL, colours = NULL, linetypes = NULL,
                    censor_mark = TRUE, median_line = FALSE, conf_band = "none",
                    x_breaks = NULL, x_label = NULL, y_label = NULL,
                    legend_position = "bottom", legend_inside = "top_right", legend_title = NULL,
                    risktable = TRUE, risktable_stats = "n.risk", risktable_labels = NULL,
                    linewidth = 0.3, censor_shape = 3, censor_size = 3, risk_text_size = 3.5) {
  # each group's colour, fill and line type: the arguments', else the code list's
  env <- parent.frame()
  by <- if (!is.null(fit$strata)) sub("=.*$", "", names(fit$strata)[[1L]])
  # (in the curves' own order)
  lv <- if (!is.null(fit$strata)) sub("^[^=]*=", "", names(fit$strata))
  lv <- factor(lv, unique(lv))
  fills <- tfl_group_keys(unlist(colours), lv, by, "colours", env = env, fill = TRUE)
  colours <- tfl_group_keys(unlist(colours), lv, by, "colours", env = env)
  linetypes <- tfl_group_keys(unlist(linetypes), lv, by, "linetypes", env = env)
  p <- if (length(linetypes)) {
    ggsurvfit::ggsurvfit(x = fit, type = type, linewidth = linewidth, linetype_aes = TRUE)
  } else ggsurvfit::ggsurvfit(x = fit, type = type, linewidth = linewidth)
  if (identical(conf_band, "pointwise")) {
    p <- p + ggsurvfit::add_confidence_interval(type = "ribbon", alpha = 0.2)
  }
  if (isTRUE(censor_mark)) {
    # (no mark in the groups' legend keys: it hid their line patterns)
    p <- p + ggsurvfit::add_censor_mark(shape = censor_shape, size = censor_size, stroke = 0.6,
                                        show.legend = FALSE)
  }
  if (isTRUE(median_line)) {
    p <- p + ggsurvfit::add_quantile(y_value = 0.5, linetype = "dashed", colour = "grey50",
                                     linewidth = 0.3)
  }
  if (length(colours)) {
    p <- p + ggplot2::scale_colour_manual(values = unlist(colours)) +
      ggplot2::scale_fill_manual(values = unlist(fills))
  } else {
    p <- p + scale_colour_tfl(palette = "treatment") + scale_fill_tfl(palette = "treatment")
  }
  if (length(linetypes)) p <- p + ggplot2::scale_linetype_manual(values = unlist(linetypes))
  # (the time axis takes in the last break shown today, within 5% of the data's end: the
  # number at risk's last column is not cut in half)
  # (no x_breaks: the ticks follow the time unit, time_breaks() (SR1392), as numbers like x_breaks
  # are: the axis, its limits and the number at risk are given the same ones)
  xb <- if (length(x_breaks)) unlist(x_breaks) else time_breaks(time_unit, max(fit$time, na.rm = TRUE))
  xr <- function(x, b = xb) {
    if (inherits(b, "waiver")) range(x, na.rm = TRUE) else range(x, b[b <= x[2] + 0.05 * diff(x)], na.rm = TRUE)
  }
  p <- p + ggplot2::scale_x_continuous(breaks = xb, limits = xr)
  p <- p + ggplot2::scale_y_continuous(breaks = seq(0, 1, by = 0.2)) +
    ggplot2::coord_cartesian(ylim = c(0, 1))
  units <- c(days = "Time (Days)", weeks = "Time (Weeks)", months = "Time (Months)",
             years = "Time (Years)")
  x_title <- if (length(x_label)) x_label else if (length(time_unit)) units[[time_unit]]
  y_title <- if (length(y_label)) y_label else
    c(survival = "Survival Probability", risk = "Cumulative Probability")[[type]]
  labs <- list(x = x_title, y = y_title)
  if (length(legend_title)) labs <- c(labs, list(colour = legend_title, fill = legend_title))
  p <- p + do.call(ggplot2::labs, labs) + theme_tfl()
  th <- list(legend.position = legend_position)
  if (identical(legend_position, "inside")) {
    corner <- list(top_right = c(0.98, 0.98, 1, 1), top_left = c(0.02, 0.98, 0, 1),
                   bottom_right = c(0.98, 0.02, 1, 0), bottom_left = c(0.02, 0.02, 0, 0))[[legend_inside]]
    th <- c(th, list(legend.position.inside = corner[1:2], legend.justification = corner[3:4],
                     legend.background = ggplot2::element_rect(colour = "black", fill = "white",
                                                               linewidth = 0.3)))
  }
  # (a key long enough for two and a half repeats of the longest line pattern, a little room
  # below the legend)
  th$legend.key.width <- grid::unit(30 * linewidth * ggplot2::.pt / 96, "in")
  th$legend.margin <- ggplot2::margin(t = 2, b = 2)
  th$legend.box.margin <- ggplot2::margin(b = 12)
  th$legend.title <- if (length(legend_title)) ggplot2::element_text() else ggplot2::element_blank()
  p <- p + do.call(ggplot2::theme, th)
  if (isTRUE(risktable)) {
    p <- p + ggsurvfit::add_risktable(risktable_stats = unlist(risktable_stats),
                                      stats_label = as.list(risktable_labels),
                                      times = unlist(x_breaks), size = risk_text_size)
  }
  p
}
