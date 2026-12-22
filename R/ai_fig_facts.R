# ============================================================================
#  A built figure, said in words: what the agent checks against the shell
# ----------------------------------------------------------------------------
#  tfl_ai_run() writes, beside a figure's PNG, <id>-facts.txt: its labels,
#  its axes (range and tick labels), its legends, its layers (the geom and
#  how many rows each draws), its facets and its panels.  An agent that can
#  open the PNG looks at it; one that cannot (an editor's agent that reads
#  text only) reads this file -- and both compare it with the shell.
#  A figure that shows single subjects (.ai_fig_shows()): its picture is not
#  sent, and its ticks and legends are said without the subjects' ids
#  (6-6-4-3-2).
# ============================================================================

# The plots of a patchwork, or the one plot
.ai_plots <- function(p) {
  if (inherits(p, "patchwork") && length(p$patches$plots)) c(p$patches$plots, list(p)) else list(p)
}

# Does a figure show single subjects?  A tick, a legend entry, a facet's
# label or a drawn text is a subject's id (`ids`), or a layer that draws its
# data as they are has a column that identifies.  One that cannot be read
# counts.
.ai_fig_shows <- function(p, ids) {
  any(vapply(.ai_plots(p), function(q) {
    if (!inherits(q, "ggplot")) return(FALSE)
    tryCatch(.ai_plot_shows(q, ids$subject), error = function(e) TRUE)
  }, NA))
}

# `ids`: the subjects' ids
.ai_plot_shows <- function(p, ids) {
  b <- suppressMessages(suppressWarnings(ggplot2::ggplot_build(p)))
  # (a number on a continuous scale or drawn is a value or a count, not an id)
  text_ids <- ids[!.ai_plain_number(ids)]
  shown <- function(s) {
    v <- tryCatch(as.character(unlist(s$get_labels())), error = function(e) character())
    v <- v[!is.na(v)]
    if (isTRUE(tryCatch(s$is_discrete(), error = function(e) FALSE))) any(.ai_ids_among(v, ids)) else
      .ai_holds_id(v, ids)
  }
  axes <- c(b$layout$panel_scales_x, b$layout$panel_scales_y)
  legends <- lapply(c("colour", "fill", "linetype", "shape", "size", "alpha"), function(a) {
    b$plot$scales$get_scales(a)
  })
  if (any(vapply(c(axes, Filter(Negate(is.null), legends)), shown, NA))) return(TRUE)
  lay <- b$layout$layout
  facets <- lay[setdiff(names(lay), c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y", "COORD"))]
  if (any(vapply(facets, function(x) any(.ai_ids_among(unique(as.character(x)), ids)), NA)) ||
      .ai_holds_id(unlist(b$plot$labels[vapply(b$plot$labels, is.character, NA)]), ids)) return(TRUE)
  drawn <- unlist(lapply(b$data, function(d) as.character(d[["label"]])))
  if (any(drawn %in% text_ids) || .ai_holds_id(drawn, ids)) return(TRUE)
  any(vapply(p$layers, function(l) {
    if (!inherits(l$stat, "StatIdentity")) return(FALSE)
    d <- if (is.data.frame(l$data)) l$data else if (is.function(l$data)) l$data(p$data) else p$data
    if (!is.data.frame(d) || !nrow(d)) return(FALSE)
    key <- d[[tflspec::.subject_key()]]
    any(vapply(names(d), function(nm) {
      v <- d[[nm]]
      if (!is.atomic(v) && !is.factor(v)) return(FALSE)
      if (all(is.na(v))) return(FALSE)
      label <- attr(v, "label", exact = TRUE)
      # (a column that names subjects -- not a site, a date or a value that
      # happens to differ --, or one renamed whose values are their ids)
      # (with no subject key beside it, only a name that says subject: a
      # figure's data have ids of their own, analysis_id)
      named <- .ai_names_subject(nm, if (is.character(label)) label[1L] else NA) &&
        (toupper(nm) %in% c("SUBJID", toupper(tflspec::.subject_key())) ||
           if (is.null(key)) grepl("SUBJ", toupper(nm)) else .ai_one_a_subject(v, key))
      named || ((is.character(v) || is.factor(v)) && any(as.character(v) %in% text_ids))
    }, NA))
  }, NA))
}

# The facts' lines of a ggplot (or of each plot of a patchwork)
.ai_fig_facts <- function(p, ids = .ai_no_ids) {
  plots <- .ai_plots(p)
  shows <- .ai_fig_shows(p, ids)
  out <- if (shows) c(.ai_no_picture, "")
  for (k in seq_along(plots)) {
    if (length(plots) > 1L) out <- c(out, sprintf("## panel %d of %d", k, length(plots)))
    out <- c(out, tryCatch(.ai_one_plot_facts(plots[[k]], ids), error = function(e) {
      sprintf("(not read: %s)",
              .ai_no_subjects(tflspec::.ai_one_line(conditionMessage(e)), ids$all, ""))
    }), "")
  }
  out
}

# A scale's labels without the subjects' ids, and how many were left out
.ai_labels_kept <- function(v, ids) {
  v <- as.character(v)
  out <- .ai_ids_among(v, ids$subject)
  list(kept = v[!out], left = if (any(out)) sprintf("%d subjects' ids not shown", sum(out)))
}

.ai_one_plot_facts <- function(p, ids = .ai_no_ids) {
  if (!inherits(p, "ggplot")) return("(not a ggplot)")
  b <- suppressMessages(suppressWarnings(ggplot2::ggplot_build(p)))
  lab <- b$plot$labels
  one <- function(x) if (is.null(x) || !length(x)) NA_character_ else
    gsub("\\s+", " ", paste(as.character(unlist(x)), collapse = " "))
  labels <- unlist(lapply(c("title", "subtitle", "x", "y", "colour", "fill", "linetype", "shape",
                            "caption"), function(k) {
    v <- one(lab[[k]])
    if (!is.na(v) && nzchar(v)) sprintf("- %s: %s", k, .ai_no_subjects(v, ids$all))
  }))
  pp <- b$layout$panel_params[[1L]]
  axis <- function(a) {
    s <- pp[[a]]
    if (is.null(s)) return(NULL)
    rng <- tryCatch(s$continuous_range %||% s$dimension(), error = function(e) NULL)
    got <- .ai_labels_kept(tryCatch(stats::na.omit(s$get_labels()), error = function(e) character()), ids)
    tl <- got$kept
    # (many ticks: the first and the last few, and how many)
    if (length(tl) > 15L) {
      tl <- c(utils::head(tl, 6L), sprintf("... (%d ticks) ...", length(tl)), utils::tail(tl, 3L))
    }
    ticks <- paste0(if (length(tl)) sprintf("; ticks: %s", paste(tl, collapse = ", ")),
                    if (!is.null(got$left)) sprintf("; %s", got$left))
    sprintf("- %s axis: %s%s", a,
            if (is.numeric(rng)) sprintf("from %s to %s", signif(rng[1L], 4), signif(rng[2L], 4)) else "",
            ticks)
  }
  legends <- unlist(lapply(c("colour", "fill", "linetype", "shape", "size"), function(a) {
    s <- b$plot$scales$get_scales(a)
    if (is.null(s)) return(NULL)
    v <- tryCatch(stats::na.omit(s$get_labels()), error = function(e) character())
    if (!length(v)) return(NULL)
    got <- .ai_labels_kept(v, ids)
    sprintf("- %s: %s", a, paste(c(if (length(got$kept)) paste(got$kept, collapse = ", "), got$left),
                                 collapse = "; "))
  }))
  layers <- vapply(seq_along(b$plot$layers), function(i) {
    l <- b$plot$layers[[i]]
    geom <- paste0("geom_", tolower(sub("^Geom", "", class(l$geom)[1L])))
    sprintf("- %d. %s: %d row(s)", i, geom, nrow(b$data[[i]]))
  }, "")
  facet <- class(b$plot$facet)[1L]
  c(if (length(labels)) c("Labels:", labels),
    "Axes:", axis("x"), axis("y"),
    if (length(legends)) c("Legends (their entries, in order):", legends),
    "Layers (in the order drawn):", if (length(layers)) layers else "- none",
    if (!identical(facet, "FacetNull")) sprintf("Facets: %s, %d panel(s)", facet,
                                                 nrow(b$layout$layout)))
}

# Writes the facts beside the PNG (<id>-facts.txt); the file's path, or
# NULL when there is no plot
.ai_fig_facts_write <- function(p, png, ids = .ai_no_ids) {
  if (is.null(p) || is.null(png) || is.na(png)) return(NULL)
  f <- sub("[.]png$", "-facts.txt", png)
  tflspec::.ai_write_text(c(sprintf("# %s, as built", sub("[.]png$", "", basename(png))), "",
                   .ai_fig_facts(p, ids)), f)
  f
}
