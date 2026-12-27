# ============================================================================
#  A built figure, said in words: what the agent checks against the shell
# ----------------------------------------------------------------------------
#  tfl_ai_run() writes, beside a figure's PNG, <id>-facts.txt: its labels,
#  its axes (range and tick labels), its legends, its layers (the geom and
#  how many rows each draws), its facets and its panels.  An agent that can
#  open the PNG looks at it; one that cannot (an editor's agent that reads
#  text only) reads this file -- and both compare it with the shell.
#  The picture goes to the AI only when the figure is known to draw summary
#  values (.ai_fig_summary_only()).  Else it is not sent, and the facts give
#  no number of an axis or a legend (a subject's value), only its words
#  (6-6-4-3-2).
# ============================================================================

# The plots of a patchwork, or the one plot
.ai_plots <- function(p) {
  if (inherits(p, "patchwork") && length(p$patches$plots)) c(p$patches$plots, list(p)) else list(p)
}

# Is a figure known to draw summary values only -- the report's ARD, its
# analysis results?  Read from the resolved SPEC (`o`); `datasets`: the
# study's.  The one rule of a figure's picture: what reads a data row, a
# dataset or a fitted model, what takes the records without saying so, what
# shows no use of the ARD and what cannot be told: FALSE, no picture.
# `by_subject`: of a report with an analysis of its own code, whether its ARD
# is a row a subject (.ai_ard_by_subject()); not known: it is
.ai_fig_summary_only <- function(o, datasets = character(), by_subject = TRUE) {
  tryCatch(.ai_fig_from_ard(o, datasets) && !(.ai_has_custom(o) && by_subject), error = function(e) FALSE)
}

# Calls that can reach any data by a name, or read a file
.ai_fig_reach <- paste0("^(read|fread$|get$|get0$|mget$|exists$|eval|source$|load$|sys[.]frame|",
                        "parent[.]frame$|environment$|globalenv$|sym$|syms$|parse$|str2|do[.]call$)")

# Card items that draw the records when they name no `data`
.ai_fig_record_cards <- c("line", "point", "errorbar", "errorbar_h", "pointrange", "col", "text",
                          "label", "step", "ribbon", "segment", "tile", "boxplot", "violin",
                          "histogram", "density", "jitter", "smooth", "sina", "text_repel", "geom",
                          "text_column", "n_table", "risk_table", "km_curve", "km_ci", "censor_mark")

.ai_fig_from_ard <- function(o, datasets) {
  if (!identical(o$kind, "figure") || !is.null(o$plots) || !is.null(o$data$steps)) return(FALSE)
  # (a figure function: only tflspec's forest_hr, which takes the ARD alone)
  if (!is.null(o$figure) && (!identical(as.character(o$figure), "forest_hr") ||
                             "forest_hr" %in% names(attr(o, "series_fns")))) return(FALSE)
  # (an analysis by subject draws a line or a bar a subject: no summary)
  if (.ai_by_subject(o)) return(FALSE)
  analyses <- o$ard$analyses %||% list()
  field <- function(x, k) vapply(x, function(a) as.character(a[[k]] %||% "")[1L], "")
  type <- field(analyses, "type")
  if (any(type == "model")) return(FALSE)
  rows <- c(Filter(is.list, o$data %||% list()), o$ard$analysis_data %||% list())
  records <- tolower(c("data", datasets, field(rows, "id"), field(rows, "from")))
  values <- analyses[type == "value"]
  ids <- field(values, "id")
  ok <- character()
  # one code: does it read no record?  And does it use the ARD?
  # (`self`: a value's own name, which its code may assign)
  read <- function(code, self = NULL) {
    e <- str2expression(as.character(unclass(code)))
    used <- all.vars(e)
    called <- setdiff(all.names(e), used)
    bad <- any(grepl(.ai_fig_reach, called)) ||
      any(tolower(used) %in% setdiff(records, tolower(ok))) || any(used %in% setdiff(ids, c(ok, self)))
    list(clean = !bad, ard = any(used %in% c("ard", ok)))
  }
  # (a value made from the ARD, or from another such value, in their order)
  for (a in values) {
    got <- read(a$code %||% stop("a value with no code"), as.character(a$id))
    if (got$clean && got$ard) ok <- c(ok, as.character(a$id))
  }
  uses <- !is.null(o$figure)
  clean <- TRUE
  walk <- function(x, key = "") {
    if (!clean) return(invisible())
    if (inherits(x, "tfl_r")) {
      got <- read(x)
      clean <<- got$clean
      uses <<- uses || got$ard
    } else if (is.list(x)) {
      fn <- x[["fn"]]
      if (is.character(fn)) {
        if (fn[1L] %in% .ai_fig_record_cards && is.null(x[["args"]][["data"]]) &&
            is.null(x[["items"]])) clean <<- FALSE
        if (fn[1L] == "ard_number") uses <<- TRUE
      }
      nm <- names(x) %||% rep("", length(x))
      for (i in seq_along(x)) walk(x[[i]], nm[i])
    } else if (is.character(x) && identical(key, "data")) {
      if (all(x %in% c("ard", ok))) uses <<- TRUE else clean <<- FALSE
    }
    invisible()
  }
  walk(o$content, "content")
  walk(o$plot, "plot")
  clean && uses
}

# The facts' lines of a ggplot (or of each plot of a patchwork)
.ai_fig_facts <- function(p, ids = .ai_no_ids, summary = FALSE, known = NULL, alone = character()) {
  plots <- .ai_plots(p)
  # (a subject's id on an axis, in a legend, a strip or a title: the picture
  # shows single subjects, whatever its ARD said)
  why <- NULL
  if (summary && (.ai_titles_hold_id(.ai_patchwork_titles(p), ids) ||
                  any(vapply(plots, .ai_plot_shows_ids, NA, ids = ids)))) {
    summary <- FALSE
    why <- "A subject's ID is drawn in it."
  }
  # (so does the name of a category one subject has)
  if (summary && any(vapply(plots, .ai_plot_shows_alone, NA, alone = alone, titles = .ai_patchwork_titles(p)))) {
    summary <- FALSE
    why <- "A value that one subject has is drawn in it (a label of an axis, a legend, a panel or a title)."
  }
  out <- if (!summary) c(.ai_no_picture, why, "")
  for (k in seq_along(plots)) {
    if (length(plots) > 1L) out <- c(out, sprintf("## panel %d of %d", k, length(plots)))
    out <- c(out, tryCatch(.ai_one_plot_facts(plots[[k]], ids, summary, known), error = function(e) {
      sprintf("(not read: %s)",
              .ai_no_subjects(tflspec::.ai_one_line(conditionMessage(e)), ids, ""))
    }), "")
  }
  out
}

# The words a plot draws: its titles, each panel's axes, its panels' strips,
# its legends (whatever they are of) and the text of its layers
.ai_plot_words <- function(p) {
  b <- suppressMessages(suppressWarnings(ggplot2::ggplot_build(p)))
  labels <- function(s) tryCatch(as.character(stats::na.omit(s$get_labels())), error = function(e) character())
  axes <- lapply(b$layout$panel_params, function(pp) lapply(c("x", "y", "x.sec", "y.sec"), function(a) {
    if (!is.null(pp[[a]])) labels(pp[[a]])
  }))
  strips <- b$layout$layout
  strips <- strips[setdiff(names(strips), c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y", "COORD"))]
  drawn <- lapply(b$data, function(d) if (is.data.frame(d) && "label" %in% names(d)) as.character(d$label))
  title <- as.character(unlist(lapply(b$plot$labels, function(x) if (is.character(x) || is.factor(x)) as.character(x))))
  list(title = title,
       lists = lapply(c(unlist(axes, recursive = FALSE), lapply(strips, as.character),
                        lapply(b$plot$scales$scales, labels), drawn), function(v) unique(v[!is.na(v) & nzchar(v)])))
}

# Does a plot show a subject's id?  One that cannot be looked at: it does
.ai_plot_shows_ids <- function(p, ids = .ai_no_ids) {
  if (!length(ids$subject)) return(FALSE)
  if (!inherits(p, "ggplot")) return(TRUE)
  tryCatch({
    w <- .ai_plot_words(p)
    .ai_titles_hold_id(w$title, ids) ||
      any(vapply(w$lists, function(v) length(v) > 0L && (.ai_holds_id(v, ids$subject) || any(.ai_ids_among(v, ids$subject))), NA))
  }, error = function(e) TRUE)
}

# Does a plot show a word one subject alone has (`alone`: .ai_alone_words())?  A
# label as a whole, or a word of a title
.ai_plot_shows_alone <- function(p, alone = character(), titles = character()) {
  if (!length(alone)) return(FALSE)
  tryCatch({
    w <- .ai_plot_words(p)
    said <- unlist(strsplit(as.character(unlist(w$lists)), "\n", fixed = TRUE))
    any(tolower(.ai_label(said)) %in% tolower(alone)) ||
      !identical(.ai_alone_out(c(titles, w$title), alone, within = TRUE), c(titles, w$title))
  }, error = function(e) TRUE)
}

# Does a title name a subject?  "Subject: 1001" too, a plain number after the
# word: as the send would find it (.ai_id_places())
.ai_titles_hold_id <- function(x, ids) {
  x <- as.character(x)
  x <- x[!is.na(x) & nzchar(x)]
  length(x) > 0L && length(ids$subject) > 0L &&
    (.ai_holds_id(x, ids$subject) || length(.ai_id_lines(x, ids$subject)) > 0L)
}

# The titles a patchwork has of its own
.ai_patchwork_titles <- function(p) {
  a <- if (inherits(p, "patchwork")) p$patches$annotation
  as.character(unlist(a[c("title", "subtitle", "caption")], use.names = FALSE))
}

# A scale's labels without the subjects' ids, and how many were left out.
# With no picture the words go only when the AI has them already (`known`:
# .ai_known_words(), the draft, the shell, the ADaM summary): a label made
# from the data (a subject's description) is only counted
.ai_labels_kept <- function(v, ids, summary = TRUE, known = NULL) {
  v <- as.character(v)
  out <- .ai_ids_among(v, ids$subject)
  kept <- v[!out]
  other <- 0L
  if (!summary) {
    # (a number may be a subject's value: the words only)
    kept <- kept[!grepl("^[^[:alpha:]]*$", kept)]
    ok <- .ai_known_label(kept, known)
    other <- sum(!ok)
    kept <- kept[ok]
  }
  left <- c(if (any(out)) sprintf("%d subjects' ids not shown", sum(out)),
            if (other) sprintf("%d labels of the data not shown", other))
  list(kept = kept, left = if (length(left)) paste(left, collapse = "; "))
}

# Which of the labels the AI has been given already (`known`: one text)
.ai_known_label <- function(v, known = NULL) {
  if (!length(v)) return(logical())
  if (is.null(known) || !nzchar(known)) return(rep(FALSE, length(v)))
  vapply(v, function(x) nzchar(x) && .ai_has_word(known, x), NA, USE.NAMES = FALSE)
}

.ai_one_plot_facts <- function(p, ids = .ai_no_ids, summary = FALSE, known = NULL) {
  if (!inherits(p, "ggplot")) return("(not a ggplot)")
  b <- suppressMessages(suppressWarnings(ggplot2::ggplot_build(p)))
  lab <- b$plot$labels
  one <- function(x) if (is.null(x) || !length(x)) NA_character_ else
    gsub("\\s+", " ", paste(as.character(unlist(x)), collapse = " "))
  labels <- unlist(lapply(c("title", "subtitle", "x", "y", "colour", "fill", "linetype", "shape",
                            "caption"), function(k) {
    v <- one(lab[[k]])
    if (is.na(v) || !nzchar(v)) return(NULL)
    # (with no picture, a title or a label made from the data is not told)
    if (!summary && !.ai_known_label(v, known)) return(sprintf("- %s: (made from the data, not shown)", k))
    sprintf("- %s: %s", k, .ai_no_subjects(v, ids))
  }))
  pp <- b$layout$panel_params[[1L]]
  axis <- function(a) {
    s <- pp[[a]]
    if (is.null(s)) return(NULL)
    rng <- tryCatch(s$continuous_range %||% s$dimension(), error = function(e) NULL)
    got <- .ai_labels_kept(tryCatch(stats::na.omit(s$get_labels()), error = function(e) character()),
                           ids, summary, known)
    tl <- got$kept
    # (many ticks: the first and the last few, and how many)
    if (length(tl) > 15L) {
      tl <- c(utils::head(tl, 6L), sprintf("... (%d ticks) ...", length(tl)), utils::tail(tl, 3L))
    }
    ticks <- paste0(if (length(tl)) sprintf("; ticks: %s", paste(tl, collapse = ", ")),
                    if (!is.null(got$left)) sprintf("; %s", got$left), collapse = "")
    sprintf("- %s axis: %s%s", a,
            if (summary && is.numeric(rng)) sprintf("from %s to %s", signif(rng[1L], 4), signif(rng[2L], 4)) else
              if (!summary) "range not given" else "",
            ticks)
  }
  legends <- unlist(lapply(c("colour", "fill", "linetype", "shape", "size"), function(a) {
    s <- b$plot$scales$get_scales(a)
    if (is.null(s)) return(NULL)
    v <- tryCatch(stats::na.omit(s$get_labels()), error = function(e) character())
    if (!length(v)) return(NULL)
    got <- .ai_labels_kept(v, ids, summary, known)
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
.ai_fig_facts_write <- function(p, png, ids = .ai_no_ids, summary = FALSE, known = NULL, alone = character()) {
  if (is.null(p) || is.null(png) || is.na(png)) return(NULL)
  f <- sub("[.]png$", "-facts.txt", png)
  # (none of an earlier build stays to speak for this one)
  unlink(f)
  tflspec::.ai_write_text(c(sprintf("# %s, as built", sub("[.]png$", "", basename(png))), "",
                   .ai_fig_facts(p, ids, summary, known, alone)), f)
  f
}
