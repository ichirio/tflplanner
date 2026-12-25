# ============================================================================
#  The figure style standard and the helpers of the figure programs
#  (theme_tfl, scale_colour_tfl, tfl_marker, tfl_save, tfl_check).
#  Generated  : tflspec 0.0.24.9239, 2026-12-25
#  Checksum   : 5b01098f47d653d502a470fe5bdd1887
# ============================================================================

# the study's setup: the company's, the study's folders and id, your own
source("programs/study_setup.R")

# the packages the figures' code uses
library(ggplot2)
library(patchwork)
library(dplyr)

tfl_settings <- data.frame(
  type = c(NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, "km", "km", "km", "km", "km", "km", "km", "km", "km", "km", "km", "km", "forest", "forest", "forest", "forest", "forest", "trend", "trend", "box", "box", "box", "waterfall", "waterfall", "waterfall", "waterfall", "waterfall", "waterfall", "waterfall", "waterfall", "waterfall", "swimmer", "swimmer", "swimmer", "swimmer", "swimmer", "swimmer", "swimmer", "swimmer", "swimmer", "swimmer", "swimmer", "swimmer", "swimmer", "swimmer", "swimmer"),
  key = c("base_size", "axis_title_size", "axis_title_width", "axis_text_size", "legend_text_size", "legend_key_size", "legend_ncol", "legend_height", "text_size", "theme", "panel_border_width", "axis_line_width", "tick_width", "tick_length", "line_width", "zero_line_colour", "zero_line_width", "ref_line_colour", "ref_linetype", "ref_line_width", "month_days", "width", "height", "units", "dpi", "treatment_shapes", "treatment_linetypes", "censor_shape", "censor_size", "censor_stroke", "median_linetype", "median_colour", "median_line_width", "y_by", "risk_title", "risk_height", "risk_text_size", "width", "height", "point_shape", "point_size", "errorbar_width", "line_width", "ref_line_colour", "errorbar_width", "band_alpha", "mean_shape", "point_size", "point_alpha", "bar_width", "ref_lines", "ref_label_size", "ref_label_hjust", "right_margin", "y_min", "y_max", "y_by", "x_label", "theme", "bar_width", "marker_size", "marker_palette", "event_size", "visit_linetype", "visit_colour", "visit_label", "bar_legend_prefix", "legend_ncol", "legend_height", "legend_point_size", "legend_label_size", "width", "height"),
  value = c("10", "10", "50", "8", "9", "0.7", "3", "0.2", "3", "boxed", "0.5", "0.2", "0.4", "2", "0.3", "black", "0.5", "grey", "dashed", "0.5", "30.4375", "7.3", "4.2", "in", "300", NA, NA, "plus", "3", "0.6", "dashed", "grey50", "0.3", "0.2", "Number of Patients at Risk", "0.167", "3.5", "8.33", "4.79", "solid_square", "2.5", "0.25", "0.5", "grey50", "0.2", "0.2", "5", "1", "0.4", "0.8", "20,-30", "3.7", "-0.3", "50", "-100", "100", "20", "Patients", "L_axis", "1.2", "1.5", "response_assessment", "1.2", "dotted", "gray", "Month", "Best response", "3", "0.2", "2.2", "2.2", "7.71", "4.17"),
  stringsAsFactors = FALSE)

tfl_palettes <- list(
  `treatment` = c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9"),
  `response` = c("CR" = "#008000", "PR" = "#0000FF", "SD" = "#FFA500", "PD" = "#800080", "NE" = "#A0A0A0", "NON-CR/NON-PD" = "#20B2AA"),
  `response_assessment` = c("CR" = "#008000", "PR" = "#0000CD", "SD" = "#FF8C00", "PD" = "#9400D3", "NE" = "gray"),
  `response_light` = c("CR" = "#99CC99", "PR" = "#9999FF", "SD" = "#FFCC99", "PD" = "#CC99FF", "NE" = "#D9D9D9", "NON-CR/NON-PD" = "#99D8D3"),
  `okabe_ito` = c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7", "#000000"),
  `grey` = c("#000000", "#555555", "#999999", "#CCCCCC")
)

tfl_markers <- data.frame(
  marker = c("Death", "Subsequent anti-cancer therapy", "Discontinued", "assessment", "best_response", "censor"),
  shape = c("25", "21", "24", "23", "15", "4"),
  fill = c("black", "#FF00FF", "black", NA, NA, NA),
  colour = c("transparent", "transparent", "transparent", "transparent", NA, NA),
  size = c("1.2", "1.2", "1.2", "1.5", "2.2", "3"),
  stringsAsFactors = FALSE)

# km_curves() and forest_hr() read the style from this option: the same tables
options(tflspec.fig_style = list(
  settings = tfl_settings,
  colors = data.frame(
    palette = rep(names(tfl_palettes), lengths(tfl_palettes)),
    value = unlist(lapply(tfl_palettes, function(p)
      if (is.null(names(p))) rep(NA_character_, length(p)) else names(p)),
      use.names = FALSE),
    colour = unlist(tfl_palettes, use.names = FALSE),
    stringsAsFactors = FALSE),
  markers = tfl_markers))

# the days in a week, a month, a year (the study's setup may set them)
if (!exists("days_per_week")) days_per_week <- 7
if (!exists("days_per_month")) days_per_month <- 30.4375
if (!exists("days_per_year")) days_per_year <- 365.25

# ---- helpers ---------------------------------------------------------------
# (tflspec writes the style above from the figure style standard; this part
# is the same for every study)

# One setting: the figure type's own value, else the value for every type.
tfl_setting <- function(key, type = NA) {
  s <- tfl_settings
  v <- s$value[s$key %in% key & s$type %in% type]
  if (!length(v) || is.na(v[1])) v <- s$value[s$key %in% key & is.na(s$type)]
  if (!length(v)) return(NA_character_)
  v[1]
}
tfl_num <- function(key, type = NA) as.numeric(tfl_setting(key, type))

# The theme of the standard: "boxed" (panel border) or "L_axis" (left and
# bottom axis lines), with its font sizes, line widths and ticks.
theme_tfl <- function(type = NA, theme = tfl_setting("theme", type)) {
  n <- function(k) tfl_num(k, type)
  sizes <- ggplot2::theme(
    axis.title      = ggplot2::element_text(size = n("axis_title_size")),
    axis.text       = ggplot2::element_text(size = n("axis_text_size")),
    legend.text     = ggplot2::element_text(size = n("legend_text_size")),
    legend.key.size = ggplot2::unit(n("legend_key_size"), "lines"),
    panel.grid      = ggplot2::element_blank())
  base <- ggplot2::theme_minimal(base_size = n("base_size"))
  switch(theme,
    boxed = base + sizes + ggplot2::theme(
      panel.border = ggplot2::element_rect(colour = "black", fill = NA,
                                           linewidth = n("panel_border_width")),
      axis.ticks = ggplot2::element_line(linewidth = n("tick_width")),
      axis.ticks.length = ggplot2::unit(n("tick_length"), "mm")),
    L_axis = base + sizes + ggplot2::theme(
      axis.line = ggplot2::element_line(colour = "black",
                                        linewidth = n("axis_line_width")),
      axis.ticks = ggplot2::element_line(linewidth = n("axis_line_width"))),
    classic = ggplot2::theme_classic(base_size = n("base_size")) + sizes,
    base + sizes)
}

# The colours of a palette of the standard.  A named palette (response:
# CR, PR ...) colours the values it names; an ordered one (treatment) is
# given the values in order -- its rows' order in the standard is the
# groups' -- tfl_colours("treatment", levels(adsl$TRT01A)).  More values
# than colours: the colours repeat, with a warning.
tfl_colours <- function(palette, values = NULL) {
  pal <- tfl_palettes[[palette]]
  if (is.null(pal)) stop("No palette '", palette, "' in the figure style.")
  if (is.null(names(pal)) && !is.null(values)) {
    pal <- tfl_in_order(pal, values, sprintf("palette '%s'", palette), "colours")
  }
  pal
}

# An ordered list of the standard (a palette, the treatment shapes or line
# types) given the values in order; more values than it has: it repeats,
# with a warning
tfl_in_order <- function(x, values, what, things) {
  if (length(values) > length(x)) {
    warning(sprintf(
      "The figure style's %s has %d %s for %d groups: they repeat (%s). Add rows to the standard.",
      what, length(x), things, length(values),
      paste(values[-seq_along(x)], collapse = ", ")), call. = FALSE)
  }
  stats::setNames(rep_len(x, length(values)), values)
}

# The treatment groups' shapes and line types of the standard
# (treatment_shapes, treatment_linetypes: blank = not used, NULL), given
# the groups in order: tfl_shapes(levels(adsl$TRT01A)).
tfl_treatment_values <- function(key, values, things) {
  v <- tfl_setting(key)
  if (is.na(v) || !nzchar(trimws(v))) return(NULL)
  v <- trimws(strsplit(v, ",", fixed = TRUE)[[1]])
  if (key == "treatment_shapes") v <- as.numeric(v)
  tfl_in_order(v, values, key, things)
}
tfl_shapes <- function(values) tfl_treatment_values("treatment_shapes", values, "shapes")
tfl_linetypes <- function(values) tfl_treatment_values("treatment_linetypes", values, "line types")
scale_colour_tfl <- function(palette, values = NULL, ...) {
  pal <- tfl_colours(palette, values)
  if (is.null(names(pal))) ggplot2::scale_colour_manual(values = pal, ...)
  else ggplot2::scale_colour_manual(values = pal, breaks = names(pal), ...)
}
scale_fill_tfl <- function(palette, values = NULL, ...) {
  pal <- tfl_colours(palette, values)
  if (is.null(names(pal))) ggplot2::scale_fill_manual(values = pal, ...)
  else ggplot2::scale_fill_manual(values = pal, breaks = names(pal), ...)
}

# A marker of the standard (Death, Discontinued ..., censor, assessment).
tfl_marker <- function(marker) {
  m <- tfl_markers[tolower(tfl_markers$marker) %in% tolower(marker), ,
                   drop = FALSE]
  if (!nrow(m)) stop("No marker '", marker, "' in the figure style.")
  list(shape = as.numeric(m$shape[1]), fill = m$fill[1],
       colour = m$colour[1], size = as.numeric(m$size[1]))
}

# Save at the standard's size (a type's own size, else the common one).
tfl_save <- function(plot, file, type = NA,
                     width = tfl_num("width", type),
                     height = tfl_num("height", type),
                     dpi = tfl_num("dpi", type),
                     units = tfl_setting("units", type)) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(file, plot, width = width, height = height, dpi = dpi,
                  units = units)
  invisible(file)
}

# Checks a figure before it goes out:
#   - rows ggplot2 dropped (missing or out-of-scale values)
#   - data beyond the visible axes (a note: often deliberate, e.g. an axis
#     cut at 12 months)
#   - legend colours against the standard: two values drawn the same colour
#     (more groups than colours), and a value a named palette of the
#     standard colours (CR, PR ...) must be drawn in that colour
#   - `levels`: the legend shows these values, in this order
# A problem is a warning starting "Figure check:", so the run's log counts
# it; the result (problems, notes, a fingerprint of the drawn data) is
# returned invisibly.
tfl_check <- function(plot, levels = NULL, quiet = FALSE) {
  plots <- list(plot)
  if (inherits(plot, "patchwork")) {
    main <- plot
    main$patches <- NULL
    class(main) <- setdiff(class(main), "patchwork")
    plots <- c(plot$patches$plots, list(main))
  }
  problems <- character()
  notes <- character()
  drawn <- list()
  named <- tfl_palettes[vapply(tfl_palettes, function(p) !is.null(names(p)),
                               logical(1))]
  same_colour <- function(a, b) {
    ok <- !is.na(a) & !is.na(b)
    out <- rep(TRUE, length(a))
    out[ok] <- vapply(which(ok), function(i)
      isTRUE(all(grDevices::col2rgb(a[i], alpha = TRUE) ==
                   grDevices::col2rgb(b[i], alpha = TRUE))), logical(1))
    out
  }
  for (k in seq_along(plots)) {
    p <- plots[[k]]
    if (!inherits(p, "ggplot")) next
    msgs <- character()
    # built and drawn (ggplot2 drops rows with missing values when it draws),
    # on a null device so no Rplots.pdf is left behind
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    b <- withCallingHandlers({
      bb <- ggplot2::ggplot_build(p)
      ggplot2::ggplot_gtable(bb)
      bb
    }, warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
    for (m in grep("Removed [0-9]+ rows?", msgs, value = TRUE)) {
      problems <- c(problems, paste0("panel ", k, ": ", sub("\\s+$", "", m)))
    }
    # beyond the visible axes
    pp <- b$layout$panel_params[[1]]
    for (i in seq_along(b$data)) {
      d <- b$data[[i]]
      for (ax in intersect(c("x", "xend", "y", "yend", "ymin", "ymax"),
                           names(d))) {
        r <- if (startsWith(ax, "x")) pp$x.range else pp$y.range
        v <- suppressWarnings(as.numeric(d[[ax]]))
        v <- v[is.finite(v)]
        if (is.null(r) || !length(v)) next
        eps <- diff(r) * 1e-6
        n_out <- sum(v < r[1] - eps | v > r[2] + eps)
        if (n_out) {
          notes <- c(notes, sprintf("panel %d, layer %d: %d %s value(s) beyond the visible axis",
                                    k, i, n_out, ax))
        }
      }
      keep <- vapply(d, function(v) is.atomic(v), logical(1))
      drawn[[length(drawn) + 1L]] <- d[keep]
    }
    # legend colours against the standard, and the legend's values
    for (aes in c("colour", "fill")) {
      sc <- b$plot$scales$get_scales(aes)
      if (is.null(sc) || !sc$is_discrete()) next
      br <- sc$get_breaks()
      br <- br[!is.na(br)]
      if (!length(br)) next
      got <- sc$map(br)
      # two values drawn the same colour: a palette shorter than the groups
      same <- !is.na(got) & (duplicated(got) | duplicated(got, fromLast = TRUE))
      if (any(same)) {
        problems <- c(problems, sprintf(
          "panel %d: the %s legend has %d values and %d colours (%s share one)",
          k, aes, length(br), length(unique(got)), paste(br[same], collapse = ", ")))
      }
      # a value some named palette colours must be drawn in one of the
      # colours the standard gives it (response, response_light ...)
      for (j in seq_along(br)) {
        std <- unlist(lapply(names(named), function(pn) {
          pal <- named[[pn]]
          if (br[j] %in% names(pal)) stats::setNames(pal[[br[j]]], pn)
        }))
        if (!length(std)) next
        if (!any(same_colour(rep(got[j], length(std)), unname(std)))) {
          problems <- c(problems, sprintf(
            "panel %d: %s '%s' is drawn %s; the standard has %s",
            k, aes, br[j], got[j],
            paste(sprintf("%s (%s)", std, names(std)), collapse = ", ")))
        }
      }
      if (!is.null(levels) && any(br %in% levels) &&
          !identical(as.character(br), as.character(levels))) {
        problems <- c(problems, sprintf(
          "panel %d: the %s legend shows %s; expected %s", k, aes,
          paste(br, collapse = ", "), paste(levels, collapse = ", ")))
      }
    }
  }
  f <- tempfile()
  saveRDS(drawn, f, version = 2)
  fingerprint <- unname(tools::md5sum(f))
  unlink(f)
  for (x in problems) warning("Figure check: ", x, call. = FALSE)
  if (!quiet) {
    for (x in notes) message("Figure check (note): ", x)
    message(sprintf("Figure check: %d problem(s), %d note(s); drawn data %s",
                    length(problems), length(notes), fingerprint))
  }
  invisible(list(problems = problems, notes = notes,
                 fingerprint = fingerprint))
}

# The number at risk of a KM figure, from the KM table's ARD
# (cardx::ard_survival_survfit(times = ) -- e.g. its rows of the study ARD),
# so the figure and the table agree.  With `fit`, the curve's own count at
# the same times is checked against it (a warning when they differ).
# The ARD's times are in the analysis data's unit; `divisor` turns them into
# the axis's (1 when they already are, e.g. when the table's data was
# converted by tte_time()).  A data frame: time, strata, n_risk.
tfl_km_risk <- function(ard, fit = NULL, divisor = 1) {
  a <- ard[ard$variable == "time" & ard$stat_name == "n.risk", , drop = FALSE]
  strata <- if ("group1_level" %in% names(a)) {
    vapply(a$group1_level, function(v) if (length(v)) as.character(v[[1]]) else NA_character_,
           character(1))
  } else rep("All", nrow(a))
  risk <- data.frame(time = as.numeric(unlist(a$variable_level)) / divisor,
                     strata = strata, n_risk = as.numeric(unlist(a$stat)),
                     stringsAsFactors = FALSE)
  if (!is.null(fit)) {
    sr <- summary(fit, times = sort(unique(risk$time)), extend = TRUE)
    curve <- data.frame(time = sr$time, n = sr$n.risk,
                        strata = if (is.null(sr$strata)) "All" else
                          sub("^[^=]*=", "", as.character(sr$strata)),
                        stringsAsFactors = FALSE)
    chk <- merge(risk, curve, by = c("strata", "time"))
    n_bad <- sum(chk$n_risk != chk$n) + nrow(risk) - nrow(chk)
    if (n_bad) {
      warning("Figure check: the number at risk of the ARD differs from the curve's (",
              n_bad, " cell(s))", call. = FALSE)
    }
  }
  risk
}

# ---- tflspec's functions the programs call: km_curves(), forest_hr(), tfl_km_summary(), tfl_legend_n(), tfl_code_labels()
# (tflspec's own, written here: the programs run without tflspec)
km_curves <- function (km_fit, ard = NULL, params = list(), codelists = NULL) 
{
    .fig_fn_need(c("ggsurvfit", "survival"), "km_curves")
    if (!inherits(km_fit, "survfit")) 
        stop("km_curves(): `km_fit` is a survfit object (survfit2()).", call. = FALSE)
    p <- .fig_fn_params(params, list(time_unit = .km_time_unit_default, x_label = "Time ({time_unit})", 
        y_label = "Survival Probability", axis_title_width = .fig_title_width_default, legend = "inside"), 
        "km_curves")
    w <- .fig_fn_width(params, p)
    o <- pp_default_options("km")
    opt <- function(k, d) {
        x <- o[[k]]
        if (is.null(x) || identical(x, "")) 
            d
        else x
    }
    lv <- if (is.null(km_fit$strata)) 
        "All"
    else sub("^[^=]*=", "", names(km_fit$strata))
    pal <- stats::setNames(rep_len(unname(tfl_fig_palettes()[["treatment"]]), length(lv)), lv)
    by <- if (is.null(km_fit$strata)) 
        NULL
    else sub("=.*$", "", names(km_fit$strata)[[1L]])
    txt <- if (is.null(by)) 
        lv
    else tfl_code_labels(by, codelists[[by]], parent.frame())(lv)
    lab <- stats::setNames(.km_legend_labels(lv, ard, by, text = txt), lv)
    shape <- opt("censor_shape", "x")
    shape <- if (shape %in% names(pp_shape_names)) 
        pp_shape_names[[shape]]
    else shape
    x_label <- gsub("{time_unit}", tools::toTitleCase(as.character(p$time_unit)), p$x_label, fixed = TRUE)
    x_label <- .fig_wrap_title(x_label, w)
    ggsurvfit::ggsurvfit(km_fit, linewidth = as.numeric(opt("line_width", 0.3))) + ggsurvfit::add_censor_mark(shape = shape, 
        size = as.numeric(opt("censor_size", 3)), stroke = as.numeric(opt("censor_stroke", 0.6))) + ggplot2::scale_colour_manual(values = pal, 
        breaks = lv, labels = lab) + ggplot2::scale_x_continuous(limits = c(0, NA), expand = ggplot2::expansion(mult = c(0, 
        0.03))) + ggplot2::scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, as.numeric(opt("y_by", 
        0.2))), expand = ggplot2::expansion(mult = c(0, 0.02))) + ggplot2::labs(x = x_label, y = .fig_wrap_title(p$y_label, 
        w)) + .fig_fn_theme(opt("theme", "boxed"), as.numeric(opt("base_size", 10))) + .fig_fn_legend(p$legend)
}

forest_hr <- function (ard, params = list(), codelists = NULL) 
{
    p <- .fig_fn_params(params, list(comparison = NULL, subgroup_labels = NULL, overall_label = "All subjects", 
        heading = NULL, favours = NULL, x_label = NULL, x_breaks = NULL, x_min = NULL, x_max = NULL, 
        size_by_n = FALSE, bold_headings = FALSE, n_text = TRUE, n_by_arm = NULL, hr_header = NULL, hr_cell = .forest_hr_cell_default, 
        min_events = NULL, conf_level = 0.95, axis_title_width = .fig_title_width_default), "forest_hr")
    w <- .fig_fn_width(params, p)
    m <- .forest_hr_check(p)
    if (!is.null(m)) 
        stop("forest_hr(): ", m, call. = FALSE)
    est <- .forest_hr_rows(ard, p$comparison, p$n_by_arm, p$hr_cell, p$min_events)
    env <- parent.frame()
    est <- .forest_code_labels(est, codelists, env)
    by <- .forest_by(ard)
    arms <- if (length(p$n_by_arm)) 
        tfl_code_labels(by, codelists[[by %||% ""]], env)(p$n_by_arm)
    ci <- sprintf("(%s%% CI)", .ci_pct(p$conf_level))
    rows <- .forest_hr_layout(est, p$subgroup_labels, arms, p$hr_header %||% paste("HR", ci), n_text = isTRUE(p$n_text), 
        overall_label = p$overall_label)
    pts <- rows[!rows$head, , drop = FALSE]
    y_labels <- if (isTRUE(p$bold_headings)) {
        as.expression(Map(function(l, h) {
            if (h) 
                bquote(bold(.(l)))
            else if (startsWith(l, " ")) 
                bquote(phantom("MM") * .(trimws(l)))
            else l
        }, rows$label, rows$head))
    }
    else rows$label
    top <- max(rows$y) + 1
    y_labels <- c(y_labels, p$heading %||% "")
    o <- pp_default_options("forest")
    opt <- function(k, d) {
        x <- o[[k]]
        if (is.null(x) || identical(x, "")) 
            d
        else x
    }
    base_size <- as.numeric(opt("base_size", 10))
    shape <- pp_shape_code(opt("point_shape", "solid_square"))
    line_width <- as.numeric(opt("line_width", 0.5))
    g <- ggplot2::ggplot(pts, ggplot2::aes(x = .data$estimate, y = .data$y)) + ggplot2::geom_vline(xintercept = 1, 
        linetype = opt("ref_linetype", "dashed"), colour = opt("ref_line_colour", "grey50"), linewidth = as.numeric(opt("ref_line_width", 
            0.5))) + ggplot2::geom_errorbar(ggplot2::aes(xmin = .data$conf.low, xmax = .data$conf.high), 
        orientation = "y", width = as.numeric(opt("errorbar_width", 0.25)), linewidth = line_width, na.rm = TRUE)
    g <- g + if (isTRUE(p$size_by_n)) {
        ggplot2::geom_point(ggplot2::aes(size = .data$n_obs), shape = shape, na.rm = TRUE)
    }
    else {
        ggplot2::geom_point(shape = shape, size = as.numeric(opt("point_size", 2.5)), na.rm = TRUE)
    }
    if (isTRUE(p$size_by_n)) 
        g <- g + ggplot2::scale_size_area(max_size = 4, guide = "none")
    if (!is.null(p$favours)) {
        g <- g + ggplot2::annotate("text", x = c(1, 1), y = 0, label = paste0(c("", "  "), p$favours, 
            c("  ", "")), hjust = c(1, 0), size = base_size/ggplot2::.pt * 0.8)
    }
    m <- max(abs(log(c(pts$conf.low, pts$conf.high, p$x_breaks, 0.5, 2))), na.rm = TRUE) * 1.05
    given <- .forest_hr_limits(p$x_min, p$x_max)
    lim <- given %||% exp(c(-m, m))
    ends <- .forest_hr_arrows(pts, lim)
    if (nrow(ends)) {
        g <- g + ggplot2::geom_segment(ggplot2::aes(x = .data$x, xend = .data$xend, y = .data$y, yend = .data$y), 
            data = ends, inherit.aes = FALSE, linewidth = line_width, arrow = grid::arrow(length = grid::unit(2, 
                "mm")))
    }
    g + ggplot2::scale_x_log10(breaks = p$x_breaks %||% ggplot2::waiver(), limits = lim, oob = function(x, 
        ...) x, expand = if (length(given)) 
        ggplot2::expansion()
    else ggplot2::waiver()) + ggplot2::scale_y_continuous(breaks = c(rows$y, top), labels = y_labels, 
        limits = c(if (is.null(p$favours)) 0.5 else -0.2, top + 0.3), expand = ggplot2::expansion(add = 0.1), 
        sec.axis = ggplot2::dup_axis(breaks = c(rows$y, top), labels = c(rows$txt, attr(rows, "heading")), 
            name = NULL)) + ggplot2::labs(x = .fig_wrap_title(p$x_label %||% paste("Hazard Ratio", ci), 
        w), y = NULL) + .fig_fn_theme(opt("theme", "boxed"), base_size) + ggplot2::theme(axis.text.y.left = ggplot2::element_text(hjust = 0), 
        axis.text.y.right = ggplot2::element_text(hjust = 0, family = "mono"), legend.position = "none")
}

tfl_km_summary <- function (ard, stats = c("n", "events", "median_ci"), labels = NULL, conf_level = 0.95, formats = NULL, 
    position = c("bottom_left", "bottom_right", "top_left", "top_right"), size = 3, ids = c(km = "KM", 
        events = "EVENTS", cox = "COX", logrank = "LOGRANK"), group_labels = NULL) 
{
    position <- match.arg(position)
    stats <- as.character(unlist(stats))
    bad <- setdiff(stats, c(.kms_group_stats, .kms_compare_stats))
    if (length(bad)) {
        stop("tfl_km_summary(): `stats` takes n, events, median, median_ci, hr, hr_ci, pvalue (not ", 
            paste(bad, collapse = ", "), ").", call. = FALSE)
    }
    if (!is.data.frame(ard) || !"analysis_id" %in% names(ard)) {
        stop("tfl_km_summary(): `ard` is the report's ARD, with its analysis_id column.", call. = FALSE)
    }
    ids <- utils::modifyList(as.list(c(km = "KM", events = "EVENTS", cox = "COX", logrank = "LOGRANK")), 
        as.list(ids))
    if (!is.numeric(conf_level) || length(conf_level) != 1L || is.na(conf_level) || conf_level <= 0 || 
        conf_level >= 1) {
        stop("tfl_km_summary(): `conf_level` is a number between 0 and 1.", call. = FALSE)
    }
    labs <- utils::modifyList(.kms_labels_for(conf_level), as.list(labels %||% list()))
    gl <- if (is.function(group_labels)) 
        group_labels
    else tfl_code_labels(NULL, group_labels)
    rows <- .kms_rows(ard, stats, ids, labs, .kms_digits_for(formats), gl)
    layer_grob <- .kms_grob(rows, position, size)
    ggplot2::annotation_custom(layer_grob, xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf)
}

tfl_legend_n <- function (ard, by, id = "BIGN", codelist = NULL, env = parent.frame()) 
{
    if (!is.data.frame(ard) || !id %in% .fig_fn_chr(ard$analysis_id)) {
        stop("tfl_legend_n(): the ARD has no analysis ", id, " (the groups' numbers of subjects).", call. = FALSE)
    }
    lab <- tfl_code_labels(by, codelist, env)
    function(x) unname(.km_legend_labels(as.character(x), ard, by, id, text = lab(x)))
}

tfl_code_labels <- function (var, codelist = NULL, env = parent.frame()) 
{
    codelist <- .fig_codelist(var, codelist, env)
    function(x) {
        x <- as.character(x)
        if (is.null(codelist)) 
            return(x)
        lab <- unname(codelist)[match(x, names(codelist))]
        ifelse(is.na(lab), x, lab)
    }
}

.fig_fn_need <- function (pkgs, fn) 
{
    miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
    if (length(miss)) {
        stop(sprintf("%s() needs the package(s) %s.", fn, paste(miss, collapse = ", ")), call. = FALSE)
    }
}

.fig_fn_params <- function (params, defaults, fn) 
{
    params <- as.list(params %||% list())
    bad <- setdiff(names(params), names(defaults))
    if (length(params) && (is.null(names(params)) || any(!nzchar(names(params))))) {
        stop(sprintf("%s(): `params` is a named list.", fn), call. = FALSE)
    }
    if (length(bad)) {
        stop(sprintf("%s(): unknown params %s; it takes %s.", fn, paste(bad, collapse = ", "), paste(names(defaults), 
            collapse = ", ")), call. = FALSE)
    }
    for (k in names(params)) if (!is.null(params[[k]])) 
        defaults[[k]] <- params[[k]]
    defaults
}

.km_time_unit_default <- "days"

.fig_title_width_default <- 50

.fig_fn_width <- function (params, p) 
{
    if ("axis_title_width" %in% names(params) && is.null(params[["axis_title_width"]])) 
        return(NULL)
    p$axis_title_width
}

pp_default_options <- function (type = NA) 
{
    base <- lapply(.fs_all(type), function(v) if (is.na(v)) 
        ""
    else v)
    if (is.null(base$axis_title_width)) 
        base$axis_title_width <- ""
    base
}

tfl_fig_palettes <- function () 
.fs_palettes()

.km_legend_labels <- function (lv, ard, by = NULL, id = "BIGN", text = lv) 
{
    if (is.null(ard) || !NROW(ard)) 
        return(text)
    b <- .fig_fn_rows(ard, id)
    if (!all(c("variable_level", "stat_name", "stat") %in% names(b))) 
        return(text)
    keep <- .fig_fn_chr(b$stat_name) == "n"
    if (!is.null(by) && "variable" %in% names(b)) 
        keep <- keep & .fig_fn_chr(b$variable) == by
    b <- b[keep, , drop = FALSE]
    n <- stats::setNames(.fig_fn_num(b$stat), .fig_fn_chr(b$variable_level))
    n <- n[!duplicated(names(n))]
    ifelse(lv %in% names(n), sprintf("%s (N=%s)", text, format(n[lv], trim = TRUE, scientific = FALSE)), 
        text)
}

pp_shape_names <- c(circle = 21, square = 22, diamond = 23, triangle = 24, triangle_down = 25, x = 4, plus = 3, dot = 16, 
solid_square = 15, solid_triangle = 17, star = 8, open_circle = 1)

.fig_wrap_title <- function (text, width, fill = NULL) 
{
    if (.fig_no_wrap(width)) 
        return(text)
    w <- if (is.character(width)) 
        suppressWarnings(as.numeric(width))
    else width
    if (!is.numeric(w) || length(w) != 1L || is.na(w) || w < 1 || w != round(w)) {
        stop(sprintf(paste0("axis_title_width: the number of characters after which an axis title ", 
            "wraps, a positive whole number (50); `!unset` for no wrap. Got %s."), paste(format(width), 
            collapse = " ")), call. = FALSE)
    }
    if (is.null(text) || is.object(text) || !is.character(text) || length(text) != 1L || is.na(text) || 
        !nzchar(text)) {
        return(text)
    }
    lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
    if (endsWith(text, "\n")) 
        lines <- c(lines, "")
    len <- function(x) {
        for (k in names(fill)) x <- gsub(k, fill[[k]], x, fixed = TRUE)
        nchar(x)
    }
    long <- len(lines) > w & !grepl("  ", lines, fixed = TRUE)
    if (!any(long)) 
        return(text)
    lines[long] <- vapply(lines[long], .fig_wrap_line, "", width = w, len = len, USE.NAMES = FALSE)
    paste(lines, collapse = "\n")
}

.fig_fn_theme <- function (theme = "boxed", base_size = NULL) 
{
    terms <- lapply(pp_theme_lines(theme, base_size), function(s) eval(str2lang(s), envir = asNamespace("ggplot2")))
    Reduce(`+`, terms[-1L], terms[[1L]])
}

.fig_fn_legend <- function (legend) 
{
    legend <- match.arg(legend, c("inside", "bottom", "none"))
    switch(legend, inside = ggplot2::theme(legend.position = "inside", legend.position.inside = c(0.98, 
        0.98), legend.justification.inside = c(1, 1), legend.title = ggplot2::element_blank()), bottom = ggplot2::theme(legend.position = "bottom", 
        legend.title = ggplot2::element_blank()), none = ggplot2::theme(legend.position = "none"))
}

.forest_hr_cell_default <- "{estimate:.2f} ({conf.low:.2f}, {conf.high:.2f})"

.forest_hr_check <- function (p) 
{
    n <- length(p$favours)
    if (!is.null(p$favours) && n != 2L) {
        return(sprintf("favours is two labels, left and right of 1; %d given.", n))
    }
    cl <- p$conf_level
    if (!is.null(cl) && (!is.numeric(cl) || length(cl) != 1L || is.na(cl) || cl <= 0 || cl >= 1)) {
        return("conf_level is a number between 0 and 1 (0.95: 95%).")
    }
    one <- function(v) is.numeric(v) && length(v) == 1L && !is.na(v)
    for (k in c("x_min", "x_max")) if (!is.null(p[[k]]) && !(one(p[[k]]) && p[[k]] > 0)) {
        return(sprintf("%s is a number above 0 (the hazard ratio axis is a log axis).", k))
    }
    lim <- .forest_hr_limits(p$x_min, p$x_max)
    if (!is.null(lim) && lim[[1L]] >= lim[[2L]]) {
        mirror <- function(v) if (is.null(v)) 
            " (not given: the other end's mirror about 1)"
        else ""
        return(sprintf("x_min, %s%s, is not below x_max, %s%s.", format(lim[[1L]]), mirror(p$x_min), 
            format(lim[[2L]]), mirror(p$x_max)))
    }
    if (!is.null(p$min_events) && !(one(p$min_events) && p$min_events >= 1 && p$min_events == round(p$min_events))) {
        return("min_events is a whole number of events, 1 or more.")
    }
    if (!is.null(p$hr_cell)) {
        bad <- tryCatch({
            .forest_hr_cell_code(p$hr_cell)
            NULL
        }, error = conditionMessage)
        if (!is.null(bad)) 
            return(bad)
    }
    NULL
}

.forest_hr_rows <- function (ard, comparison = NULL, n_by_arm = NULL, cell = .forest_hr_cell_default, min_events = NULL) 
{
    a <- .fig_fn_rows(ard, "HR")
    need <- c("variable_level", "stat_name", "stat")
    if (!NROW(a) || !all(need %in% names(a))) {
        stop("forest_hr(): the ARD has no HR rows (variable_level, stat_name, stat).", call. = FALSE)
    }
    sub <- if ("group1_level" %in% names(a)) 
        .fig_fn_chr(a$group1_level)
    else rep(NA_character_, nrow(a))
    lvl <- if ("group2_level" %in% names(a)) 
        .fig_fn_chr(a$group2_level)
    else rep(NA_character_, nrow(a))
    sub[is.na(sub)] <- "ALL"
    lvl[is.na(lvl)] <- "ALL"
    cond <- paste(sub, lvl, sep = "\r")
    conds <- unique(cond)
    arm <- .fig_fn_chr(a$variable_level)
    sn <- .fig_fn_chr(a$stat_name)
    val <- .fig_fn_num(a$stat)
    get <- function(cnd, a_lv, s) {
        v <- val[cond == cnd & arm %in% a_lv & sn == s]
        if (length(v)) 
            v[[1L]]
        else NA_real_
    }
    arms <- unique(arm[!is.na(arm) & sn == "conf.low" & !is.na(val)])
    if (is.null(comparison)) {
        if (!length(arms)) 
            stop("forest_hr(): the HR rows have no arm with an interval.", call. = FALSE)
        comparison <- arms[[1L]]
    }
    else if (!comparison %in% arms) {
        stop(sprintf("forest_hr(): `comparison` (%s) is the reference arm or not an arm of the HR rows; one of %s.", 
            comparison, paste(arms, collapse = ", ")), call. = FALSE)
    }
    out <- data.frame(subgroup = sub[match(conds, cond)], level = lvl[match(conds, cond)], estimate = vapply(conds, 
        get, 0, a_lv = comparison, s = "estimate", USE.NAMES = FALSE), conf.low = vapply(conds, get, 
        0, a_lv = comparison, s = "conf.low", USE.NAMES = FALSE), conf.high = vapply(conds, get, 0, a_lv = comparison, 
        s = "conf.high", USE.NAMES = FALSE), n_obs = vapply(conds, function(cnd) {
        v <- val[cond == cnd & !is.na(arm) & sn == "n_obs"]
        if (!length(v)) 
            v <- val[cond == cnd & sn == "n_obs"]
        if (length(v)) 
            sum(v)
        else NA_real_
    }, 0, USE.NAMES = FALSE), stringsAsFactors = FALSE)
    for (i in seq_along(n_by_arm)) {
        ev <- vapply(conds, get, 0, a_lv = n_by_arm[[i]], s = "n_event", USE.NAMES = FALSE)
        n <- vapply(conds, get, 0, a_lv = n_by_arm[[i]], s = "n_obs", USE.NAMES = FALSE)
        out[[paste0("n_arm", i)]] <- ifelse(is.na(n), "", sprintf("%s/%s", ev, n))
    }
    ok <- is.finite(out$estimate) & is.finite(out$conf.low) & is.finite(out$conf.high) & out$conf.high < 
        1000
    txt <- eval(str2lang(.forest_hr_cell_code(cell)), c(as.list(out), list(fmt_num = .fmt_num)), baseenv())
    out$txt <- ifelse(ok, txt, "NE")
    if (!is.null(min_events)) {
        two <- c(comparison, setdiff(arm[!is.na(arm) & sn == "n_event"], arms))
        ev <- vapply(conds, function(cnd) {
            v <- val[cond == cnd & arm %in% two & sn == "n_event"]
            if (length(v)) 
                sum(v)
            else NA_real_
        }, 0, USE.NAMES = FALSE)
        if (all(is.na(ev))) 
            stop("forest_hr(): `min_events` needs the HR rows' n_event.", call. = FALSE)
        few <- !is.na(ev) & ev < min_events
        out$txt[few] <- "NC"
        ok <- ok & !few
    }
    out[!ok, c("estimate", "conf.low", "conf.high")] <- NA_real_
    attr(out, "comparison") <- comparison
    out
}

.forest_code_labels <- function (est, codelists, env) 
{
    for (s in setdiff(unique(est$subgroup), "ALL")) {
        cl <- .fig_codelist(s, codelists[[s]], env)
        if (is.null(cl)) 
            next
        i <- which(est$subgroup == s)
        est[i, ] <- est[i[order(match(est$level[i], names(cl)), seq_along(i))], , drop = FALSE]
        est$level[i] <- tfl_code_labels(s, cl)(est$level[i])
    }
    est
}

.forest_by <- function (ard) 
{
    v <- .fig_fn_chr(.fig_fn_rows(ard, "HR")$variable)
    v <- unique(v[!is.na(v)])
    if (length(v)) 
        v[[1L]]
}

`%||%` <- function (a, b) 
if (is.null(a)) b else a

.ci_pct <- function (conf_level) 
format(round(100 * conf_level, 2), trim = TRUE)

.forest_hr_layout <- function (est, subgroup_labels = NULL, n_by_arm = NULL, hr_header = "HR (95% CI)", n_text = TRUE, overall_label = "All subjects") 
{
    all <- est$subgroup == "ALL"
    subs <- unique(est$subgroup[!all])
    lab <- .forest_sub_labels(subs, subgroup_labels)
    heading <- function(s) if (s %in% names(lab)) 
        lab[[s]]
    else s
    arm_cols <- if (length(n_by_arm)) 
        paste0("n_arm", seq_along(n_by_arm))
    pieces <- list()
    for (i in seq_len(nrow(est))) {
        r <- est[i, , drop = FALSE]
        is_all <- r$subgroup == "ALL"
        first <- !is_all && !any(est$subgroup[seq_len(i - 1L)] == r$subgroup)
        if (first) {
            h <- r
            h[, c("estimate", "conf.low", "conf.high", "n_obs")] <- NA
            h$label <- heading(r$subgroup)
            h$txt <- ""
            h$head <- TRUE
            pieces[[length(pieces) + 1L]] <- h
        }
        r$label <- if (is_all) 
            overall_label
        else paste0("    ", r$level)
        r$head <- FALSE
        pieces[[length(pieces) + 1L]] <- r
    }
    rows <- do.call(rbind, pieces)
    rows$y <- rev(seq_len(nrow(rows)))
    rownames(rows) <- NULL
    cols <- c(if (n_text) list(N = ifelse(is.na(rows$n_obs), "", format(rows$n_obs, trim = TRUE))), stats::setNames(lapply(arm_cols, 
        function(k) ifelse(rows$head, "", rows[[k]])), if (length(n_by_arm)) paste(n_by_arm, "E/N") else character()), 
        stats::setNames(list(rows$txt), hr_header))
    pad <- function(x, w) formatC(x, width = -w)
    w <- vapply(names(cols), function(k) max(nchar(c(k, cols[[k]]))), 0)
    rows$txt <- do.call(paste, c(Map(pad, cols, w), sep = "  "))
    attr(rows, "heading") <- paste(unlist(Map(pad, names(cols), w)), collapse = "  ")
    rows
}

pp_shape_code <- function (x, default) 
{
    if (is.null(x) || is.na(x) || x == "") 
        x <- default
    if (is_num_string(x)) 
        return(as.numeric(x))
    if (!x %in% names(pp_shape_names)) 
        stop("Unknown shape: ", x, call. = FALSE)
    unname(pp_shape_names[x])
}

.forest_hr_limits <- function (x_min, x_max) 
{
    if (is.null(x_min) && is.null(x_max)) 
        return(NULL)
    c(x_min %||% (1/x_max), x_max %||% (1/x_min))
}

.forest_hr_arrows <- function (rows, lim) 
{
    d <- (log(lim[[2L]]) - log(lim[[1L]])) * 0.04
    low <- which(rows$conf.low < lim[[1L]])
    high <- which(rows$conf.high > lim[[2L]])
    data.frame(y = rows$y[c(low, high)], x = rep(c(lim[[1L]] * exp(d), lim[[2L]] * exp(-d)), c(length(low), 
        length(high))), xend = rep(lim, c(length(low), length(high))))
}

.kms_group_stats <- c("n", "events", "median", "median_ci")

.kms_compare_stats <- c("hr", "hr_ci", "pvalue")

.kms_labels_for <- function (conf_level = 0.95) 
{
    pct <- .ci_pct(conf_level)
    list(n = "N", events = "Events", median = "Median", median_ci = sprintf("Median (%s%% CI)", pct), 
        hr = "HR", hr_ci = sprintf("HR (%s%% CI)", pct), pvalue = "p-value")
}

.kms_rows <- function (ard, stats, ids, labs, digits = .kms_digits, group_labels = identity) 
{
    gstats <- intersect(stats, .kms_group_stats)
    cstats <- stats[stats %in% .kms_compare_stats]
    km <- .kms_part(ard, ids$km)
    ev <- .kms_part(ard, ids$events)
    if (any(c("median", "median_ci") %in% gstats)) 
        .kms_need(km, ids$km, "the median")
    if (any(c("n", "events") %in% gstats)) 
        .kms_need(ev, ids$events, "the subjects and events")
    groups <- character()
    for (src in list(ev, km)) {
        if (is.null(src) || length(groups)) 
            next
        glev <- .kms_chr(src$group1_level)
        groups <- unique(glev[!is.na(glev)])
    }
    if (!length(groups) && is.null(ev) && is.null(km)) {
        .kms_need(NULL, paste(ids$km, "or", ids$events), "the groups")
    }
    km_of <- function(g) {
        if (!is.null(km) && all(is.na(.kms_chr(km$group1_level)))) 
            return(km)
        km[.kms_chr(km$group1_level) %in% g, , drop = FALSE]
    }
    has_n <- vapply(groups, function(g) {
        n <- if (is.null(ev)) 
            NA_real_
        else .kms_num(ev[.kms_chr(ev$group1_level) %in% g, ], "N")
        is.na(n) || n > 0
    }, NA)
    full <- groups[has_n]
    asked <- intersect(cstats, .kms_compare_stats)
    if (length(asked) && length(full) < 2L) 
        .kms_one_group_stop(asked, full)
    out <- list()
    if (length(gstats)) {
        out[[1L]] <- unname(c("", vapply(gstats, function(s) labs[[s]], "")))
        for (g in groups) {
            cells <- vapply(gstats, function(s) {
                switch(s, n = .kms_fmt(.kms_num(ev[.kms_chr(ev$group1_level) %in% g, ], "N"), 0), events = .kms_fmt(.kms_num(ev[.kms_chr(ev$group1_level) %in% 
                  g, ], "n"), 0), median = .kms_fmt(.kms_num(km_of(g), "estimate"), digits$median), median_ci = {
                  k <- km_of(g)
                  .kms_ci(.kms_num(k, "estimate"), .kms_num(k, "conf.low"), .kms_num(k, "conf.high"), 
                    digits$median_ci)
                })
            }, "")
            out[[length(out) + 1L]] <- unname(c(group_labels(g), cells))
        }
    }
    compare <- function(x) structure(x, compare = TRUE)
    for (s in cstats) {
        if (s %in% c("hr", "hr_ci")) {
            cox <- .kms_need(.kms_part(ard, ids$cox), ids$cox, "the hazard ratio")
            lev <- .kms_chr(cox$variable_level)
            ref <- .kms_ref(cox, full)
            for (g in setdiff(full, ref)) {
                d <- cox[lev %in% g, , drop = FALSE]
                txt <- if (s == "hr") 
                  .kms_fmt(.kms_num(d, "estimate"), digits$hr)
                else .kms_ci(.kms_num(d, "estimate"), .kms_num(d, "conf.low"), .kms_num(d, "conf.high"), 
                  digits$hr_ci)
                out[[length(out) + 1L]] <- compare(c(sprintf("%s, %s vs %s", labs[[s]], group_labels(g), 
                  group_labels(ref)), txt))
            }
        }
        else {
            lr <- .kms_need(.kms_part(ard, ids$logrank), ids$logrank, "the log-rank p-value")
            err <- unlist(lr$error %||% list())
            if (length(err) && any(!is.na(err) & nzchar(err))) {
                stop("tfl_km_summary(): the log-rank test of the ARD stopped: ", err[!is.na(err)][1L], 
                  ".", call. = FALSE)
            }
            out[[length(out) + 1L]] <- compare(c(labs[[s]], .kms_p(.kms_num(lr, "p.value"), digits$pvalue)))
        }
    }
    out
}

.kms_digits_for <- function (formats) 
{
    formats <- as.list(formats %||% list())
    ok <- vapply(formats, function(d) is.numeric(d) && length(d) == 1L && !is.na(d) && d >= 0 && d == 
        round(d), NA)
    if (length(formats) && (is.null(names(formats)) || !all(names(formats) %in% names(.kms_digits)) || 
        !all(ok))) {
        stop("tfl_km_summary(): `formats` gives the decimals (0, 1, 2 ...) of ", paste(names(.kms_digits), 
            collapse = ", "), " by name.", call. = FALSE)
    }
    utils::modifyList(.kms_digits, formats)
}

.kms_grob <- function (rows, position, size) 
{
    gp <- grid::gpar(fontsize = size * ggplot2::.pt)
    compare <- vapply(rows, function(r) isTRUE(attr(r, "compare")), NA)
    parts <- lapply(Filter(length, list(rows[!compare], rows[compare])), .kms_frame, gp = gp)
    w <- do.call(grid::unit.pmax, lapply(parts, grid::grobWidth))
    h <- lapply(parts, grid::grobHeight)
    placed <- lapply(seq_along(parts), function(i) {
        grid::gTree(children = grid::gList(parts[[i]]), vp = grid::viewport(x = 0, y = if (i == 1L) 
            1
        else 0, width = grid::grobWidth(parts[[i]]), height = h[[i]], just = c("left", if (i == 1L) "top" else "bottom")))
    })
    right <- position %in% c("top_right", "bottom_right")
    top <- position %in% c("top_right", "top_left")
    vp <- grid::viewport(x = if (right) 
        0.98
    else 0.02, y = if (top) 
        0.98
    else 0.02, width = w, height = Reduce(`+`, h), just = c(if (right) "right" else "left", if (top) "top" else "bottom"))
    table <- grid::gTree(children = do.call(grid::gList, c(list(grid::rectGrob(gp = grid::gpar(fill = "white", 
        col = NA))), placed)), vp = vp, name = "tfl_km_summary_table")
    grid::gTree(children = grid::gList(table), name = "tfl_km_summary")
}

.fig_fn_chr <- function (x) 
{
    if (!is.list(x)) 
        return(as.character(x))
    vapply(x, function(v) if (length(v) && !is.null(v[[1L]])) 
        as.character(v[[1L]])
    else NA_character_, "")
}

.fig_codelist <- function (var, codelist = NULL, env = parent.frame()) 
{
    if (is.null(codelist) && is.character(var) && length(var) == 1L && !is.na(var)) {
        codelist <- get0(paste0("cl_", gsub("[^a-z0-9]+", "_", tolower(var))), envir = env)
    }
    if (is.character(codelist) && !is.null(names(codelist))) 
        codelist
}

.fs_all <- function (type = NA, style = tfl_fig_style()) 
{
    s <- style$settings
    keys <- unique(s$key)
    stats::setNames(lapply(keys, function(k) .fs_get(k, type, style)), keys)
}

.fs_palettes <- function (style = tfl_fig_style()) 
{
    cl <- style$colors
    cl <- cl[!is.na(cl$palette) & !is.na(cl$colour), , drop = FALSE]
    out <- lapply(split(cl, factor(cl$palette, levels = unique(cl$palette))), function(d) {
        if (all(is.na(d$value))) 
            d$colour
        else stats::setNames(d$colour, d$value)
    })
    out
}

.fig_fn_rows <- function (ard, id) 
{
    ard <- as.data.frame(ard, stringsAsFactors = FALSE)
    if ("analysis_id" %in% names(ard)) 
        ard <- ard[.fig_fn_chr(ard$analysis_id) %in% id, , drop = FALSE]
    ard
}

.fig_fn_num <- function (x) 
{
    if (!is.list(x)) 
        return(suppressWarnings(as.numeric(x)))
    vapply(x, function(v) {
        if (length(v) && !is.null(v[[1L]])) 
            suppressWarnings(as.numeric(v[[1L]]))
        else NA_real_
    }, 0)
}

.fig_no_wrap <- function (width) 
{
    is.null(width) || inherits(width, "tfl_unset") || (length(width) == 1L && !is.object(width) && (is.na(width) || 
        identical(toupper(trimws(as.character(width))), "NA")))
}

.fig_wrap_line <- function (line, width, len = nchar) 
{
    out <- character()
    cur <- NULL
    for (tok in strsplit(line, " ", fixed = TRUE)[[1L]]) {
        if (is.null(cur)) {
            if (nzchar(tok)) 
                cur <- tok
        }
        else if (len(cur) + 1L + len(tok) <= width) {
            cur <- paste0(cur, " ", tok)
        }
        else {
            out <- c(out, sub(" +$", "", cur))
            cur <- if (nzchar(tok)) 
                tok
        }
    }
    if (!is.null(cur)) 
        out <- c(out, sub(" +$", "", cur))
    paste(out, collapse = "\n")
}

pp_theme_lines <- function (theme = "boxed", base_size = NULL, opt = NULL) 
{
    if (is.null(opt)) {
        d <- pp_default_options()
        opt <- function(k) d[[k]]
    }
    o <- opt
    bs <- base_size %||% o("base_size")
    text_sizes <- paste0("  axis.title        = element_text(size = ", o("axis_title_size"), "),\n", 
        "  axis.text         = element_text(size = ", o("axis_text_size"), "),\n", "  legend.text       = element_text(size = ", 
        o("legend_text_size"), "),\n", "  legend.key.size   = unit(", o("legend_key_size"), ", \"lines\"),\n")
    switch(theme, boxed = c(sprintf("theme_minimal(base_size = %s)", bs), paste0("theme(\n", text_sizes, 
        "  panel.border      = element_rect(colour = \"black\", fill = NA, linewidth = ", o("panel_border_width"), 
        "),\n", "  panel.grid        = element_blank(),\n", "  axis.ticks        = element_line(linewidth = ", 
        o("tick_width"), "),\n", "  axis.ticks.length = unit(", o("tick_length"), ", \"mm\")\n)")), L_axis = c(sprintf("theme_minimal(base_size = %s)", 
        bs), paste0("theme(\n", text_sizes, "  panel.grid = element_blank(),\n", "  axis.line  = element_line(colour = \"black\", linewidth = ", 
        o("axis_line_width"), "),\n", "  axis.ticks = element_line(linewidth = ", o("axis_line_width"), 
        ")\n)")), minimal = sprintf("theme_minimal(base_size = %s)", bs), classic = sprintf("theme_classic(base_size = %s)", 
        bs), stop("Unknown theme: ", theme, call. = FALSE))
}

.forest_hr_cell_code <- function (cell) 
{
    .cell_template_code(cell, c("estimate", "conf.low", "conf.high"), "the forest plot", "hr_cell")
}

.fmt_num <- function (x, digits) 
{
    sprintf(paste0("%.", digits, "f"), round_num(as.numeric(x), digits))
}

.forest_sub_labels <- function (subgroups, given = NULL) 
{
    lab <- .forest_labels[intersect(names(.forest_labels), subgroups)]
    given <- unlist(given)
    if (length(given)) {
        if (is.null(names(given)) || !all(nzchar(names(given)))) {
            stop("`subgroup_labels` is named by the subgroup variable: c(SEX = \"Sex\").", call. = FALSE)
        }
        lab[intersect(names(given), subgroups)] <- as.character(given[intersect(names(given), subgroups)])
    }
    lab[!is.na(lab) & lab != names(lab)]
}

is_num_string <- function (x) 
!is.na(suppressWarnings(as.numeric(x)))

.kms_part <- function (ard, id, stats) 
{
    d <- ard[ard$analysis_id %in% id, , drop = FALSE]
    if (!nrow(d)) 
        return(NULL)
    d
}

.kms_need <- function (d, id, what) 
{
    if (is.null(d)) {
        stop("tfl_km_summary(): the ARD has no analysis ", id, " (", what, ").", call. = FALSE)
    }
    d
}

.kms_chr <- function (x) 
{
    if (!is.list(x)) 
        return(as.character(x))
    vapply(x, function(v) if (is.null(v) || !length(v)) 
        NA_character_
    else as.character(v[[1L]]), "")
}

.kms_num <- function (d, stat) 
{
    v <- suppressWarnings(as.numeric(.kms_chr(d$stat)[.kms_chr(d$stat_name) %in% stat]))
    if (length(v)) 
        v[[1L]]
    else NA_real_
}

.kms_one_group_stop <- function (asked, groups) 
{
    stop("tfl_km_summary(): ", paste(asked, collapse = ", "), " compare the groups, and the data have ", 
        length(groups), " group", if (length(groups) != 1L) 
            "s", " (", paste(groups, collapse = ", "), "): take ", paste(asked, collapse = ", "), " out of summary_stats.", 
        call. = FALSE)
}

.kms_fmt <- function (x, digits) 
{
    if (is.na(x)) 
        "NE"
    else formatC(round(x, digits), format = "f", digits = digits)
}

.kms_ci <- function (est, lo, hi, digits) 
{
    sprintf("%s (%s, %s)", .kms_fmt(est, digits), .kms_fmt(lo, digits), .kms_fmt(hi, digits))
}

.kms_ref <- function (cox, full) 
{
    is_ref <- .kms_chr(cox$stat_name) %in% "reference_row" & .kms_chr(cox$stat) %in% "TRUE"
    ref <- intersect(.kms_chr(cox$variable_level)[is_ref], full)
    if (length(ref)) 
        ref[[1L]]
    else full[[1L]]
}

.kms_p <- function (p, digits = 4) 
{
    least <- 10^-digits
    if (is.na(p)) 
        "NE"
    else if (p < least) 
        paste0("<", formatC(least, format = "f", digits = digits))
    else .kms_fmt(p, digits)
}

.kms_digits <- list(median = 1L, median_ci = 1L, hr = 2L, hr_ci = 2L, pvalue = 4L)

.kms_frame <- function (rows, gp) 
{
    fr <- grid::frameGrob()
    pad <- grid::unit(c(0.1, 0.4, 0.1, 0.4), "char")
    for (i in seq_along(rows)) {
        for (j in seq_along(rows[[i]])) {
            x <- rows[[i]][[j]]
            left <- j == 1L
            tg <- grid::textGrob(x, x = if (left) 
                0
            else 1, hjust = if (left) 
                0
            else 1, gp = gp)
            fr <- grid::packGrob(fr, tg, row = i, col = j, border = pad)
        }
    }
    fr
}

.fs_get <- function (key, type = NA, style = tfl_fig_style()) 
{
    s <- style$settings
    v <- s$value[s$key %in% key & s$type %in% type]
    if (!length(v) || is.na(v[1])) 
        v <- s$value[s$key %in% key & is.na(s$type)]
    if (length(v)) 
        v[1]
    else NA_character_
}

tfl_fig_style <- function() list(
  settings = tfl_settings,
  colors = data.frame(
    palette = rep(names(tfl_palettes), lengths(tfl_palettes)),
    value = unlist(lapply(tfl_palettes, function(p)
      if (is.null(names(p))) rep(NA_character_, length(p)) else names(p)),
      use.names = FALSE),
    colour = unlist(tfl_palettes, use.names = FALSE),
    stringsAsFactors = FALSE),
  markers = tfl_markers)

.cell_template_code <- function (tpl, known, what, key = "label_cell") 
{
    tpl <- gsub("\\n", "\n", as.character(tpl), fixed = TRUE)
    re <- "[{][^{}]+[}]"
    toks <- .cell_tokens(tpl)
    lits <- regmatches(tpl, gregexpr(re, tpl), invert = TRUE)[[1L]]
    nms <- vapply(toks, `[[`, "", "name")
    bad <- setdiff(nms, known)
    if (length(bad)) {
        stop(sprintf("%s of %s: %s is not one of its columns; write %s (a format as {%s:.1f}).", key, 
            what, paste0("{", bad, "}", collapse = ", "), paste0("{", known, "}", collapse = ", "), known[1L]), 
            call. = FALSE)
    }
    parts <- character()
    for (i in seq_along(toks)) {
        if (nzchar(lits[i])) 
            parts <- c(parts, q(lits[i]))
        sp <- toks[[i]]$spec
        if (is.null(sp)) {
            parts <- c(parts, nms[i])
        }
        else {
            d <- regmatches(sp, regexec("^[.]([0-9]{1,2})f$", sp))[[1L]]
            if (!length(d)) {
                stop(sprintf("%s of %s: {%s:%s} -- a format is .<decimals>f ({%s:.1f}).", key, what, 
                  nms[i], sp, nms[i]), call. = FALSE)
            }
            parts <- c(parts, sprintf("fmt_num(%s, %s)", nms[i], as.integer(d[2L])))
        }
    }
    if (length(lits) > length(toks) && nzchar(lits[length(lits)])) 
        parts <- c(parts, q(lits[length(lits)]))
    if (!length(parts)) 
        return(q(""))
    if (length(parts) == 1L && (startsWith(parts, "\"") || startsWith(parts, "fmt_num("))) 
        return(parts)
    sprintf("paste0(%s)", paste(parts, collapse = ", "))
}

.forest_labels <- c(SEX = "Sex", AGEGR1 = "Age group", AGEGR2 = "Age group", RACE = "Race", ETHNIC = "Ethnicity", REGION1 = "Region", 
COUNTRY = "Country", ECOGBL = "ECOG")

.cell_tokens <- function (txt) 
{
    tok <- regmatches(txt, gregexpr("[{][^{}]+[}]", txt))[[1L]]
    lapply(tok, function(t) {
        inner <- substr(t, 2L, nchar(t) - 1L)
        at <- regexpr(":", inner, fixed = TRUE)
        if (at < 0L) 
            list(token = t, name = inner, spec = NULL)
        else list(token = t, name = substr(inner, 1L, at - 1L), spec = substr(inner, at + 1L, nchar(inner)))
    })
}

q <- function (x) 
{
    x <- enc2utf8(as.character(x))
    out <- encodeString(x, quote = "\"")
    if (isTRUE(l10n_info()[["UTF-8"]])) 
        return(out)
    wide <- which(!is.na(x) & grepl("[^ -~\t\n\r]", x, useBytes = TRUE))
    out[wide] <- vapply(x[wide], .q_ascii, "", USE.NAMES = FALSE)
    out
}

.q_ascii <- function (s) 
{
    one <- vapply(utf8ToInt(s), function(k) {
        if (k > 65535) 
            return(sprintf("\\U%08x", k))
        if (k > 127L) 
            return(sprintf("\\u%04x", k))
        e <- encodeString(intToUtf8(k), quote = "\"")
        substr(e, 2L, nchar(e) - 1L)
    }, "")
    paste0("\"", paste(one, collapse = ""), "\"")
}

# ---- (the end of tflspec's functions)

# ---- a figure at its size on the page (the report's, step 3): drawn so,
# its text the size its theme says (a ggplot; anything else as it is)
fig_sized <- function(x, width_in, height_in, dpi = 300) {
  one <- function(p) if (inherits(p, "ggplot")) rtfplot(p,
    width_twips = round(width_in * 1440), height_twips = round(height_in * 1440),
    render_width = width_in, render_height = height_in, render_dpi = dpi) else p
  if (inherits(x, "ggplot") || !is.list(x) || is.data.frame(x)) one(x) else lapply(x, one)
}
