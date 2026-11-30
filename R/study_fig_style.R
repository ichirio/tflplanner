# The study's figure style (tflspec#1051 step 1): spec/defaults.yml's
# `figure_style:`, the study's own copy of the company's figure style (the
# figure_settings, figure_colors and figure_markers sheets of the company
# standards).  A new study gets it when it is made (create_study()); a study
# made before, at its first open (open_study(), register_study()).  From
# then on the study's figures read the study's copy -- fig_setup.R's style
# (.fig_setup_code()) and a designed figure's size (.fig_native_size()) --
# and a later change of the company's reaches the study only when the copy
# is taken out of defaults.yml (the study takes the company's again at its
# next open).  tflspec reads the same block (study$figure_style; its
# `figure_style.<key>` references).

# defaults.yml, as the spec's text names it
.fig_style_dflt <- function() file.path(study_layout()[["spec"]], "defaults.yml")

# The company's figure style as defaults.yml `figure_style:` holds it: its
# three tables (settings, colors, markers) as lists of records, a cell with
# no value left out.  The block's lines, two comment lines first.
.fig_style_block <- function(std = company_standards()) {
  b <- .tflspec_fig_style()
  tabs <- list(settings = std$figure_settings %||% b$settings,
               colors = std$figure_colors %||% b$colors,
               markers = std$figure_markers %||% b$markers)
  rows <- function(d) {
    d <- as.data.frame(d, stringsAsFactors = FALSE)
    lapply(seq_len(nrow(d)), function(i) {
      r <- lapply(d[i, , drop = FALSE], as.character)
      r[!vapply(r, function(x) length(x) != 1L || is.na(x) || !nzchar(x), NA)]
    })
  }
  y <- yaml::as.yaml(list(figure_style = lapply(tabs, rows)))
  c("# The study's figure style, copied from the company standards by tflplanner:",
    "# the study's figures take it (programs/tfl/fig_setup.R, their sizes).",
    strsplit(sub("\n$", "", enc2utf8(y)), "\n", fixed = TRUE)[[1L]])
}

# Whether the planner's spec has the study's figure style (defaults.yml
# `figure_style:`)
.has_fig_style <- function(p) {
  length(.study_block_range(p$spec$text[[.fig_style_dflt()]], "figure_style")) > 0L
}

# The planner with the company's figure style in its spec, when it has none:
# defaults.yml `figure_style:` (.fig_style_block()) and study$figure_style as
# tflspec reads it.  `meta`: a new study's fields, as
# .std_codelists_into_spec() takes them (a planner with no spec yet); NULL,
# the spec's own.
.fig_style_into_spec <- function(p, std = company_standards(), meta = NULL) {
  p <- if (is.null(meta)) .spec_ensure(p) else .spec_ensure(.meta_tokens(p, meta), meta)
  if (.has_fig_style(p)) return(p)
  block <- .fig_style_block(std)
  sp <- p$spec
  dflt <- .fig_style_dflt()
  sp$text[[dflt]] <- .set_study_block(sp$text[[dflt]], "figure_style", block)
  sp$text <- sp$text[sort(names(sp$text), method = "radix")]
  sp$study$figure_style <- .defaults_block_read(block)$figure_style
  p$spec <- sp
  p
}

.fig_style_copied_msg <- "The company's figure style was copied into spec/defaults.yml (figure_style:): the study's figures take the study's copy from now on."

# A study opened that has no figure style of its own (one made before
# #1051): the company's copied into its defaults.yml, the file written and
# the state told of it, and said once (the study gets attribute
# `fig_style_copied`, which the app shows).  A study whose definition files were
# changed outside tflplanner (taken in, or not readable) is left as it is:
# its next open copies it.
.fig_style_on_open <- function(s, home = tflplanner_home()) {
  p <- s$planner
  if (is.null(p$spec) || s$spec$status %in% c("invalid", "adopted") || .has_fig_style(p)) {
    return(s)
  }
  p <- .fig_style_into_spec(p, company_standards(home))
  attr(p, "changed") <- NULL
  dflt <- .fig_style_dflt()
  f <- file.path(s$path, dflt)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  writeLines(p$spec$text[[dflt]], f, useBytes = TRUE)
  s$planner <- p
  .write_state(s, home)
  message(.fig_style_copied_msg)
  attr(s, "fig_style_copied") <- TRUE
  s
}

# The study's figure style as tables (settings, colors, markers), as
# tflspec reads its copy: a table the copy gives is the study's whole table,
# one it does not give is tflspec's built-in one.  A planner with no copy (no
# spec, or a study not opened since #1051): the company's (.std_fig_style()).
.study_fig_style <- function(p = NULL) {
  fs <- p$spec$study$figure_style
  if (!length(fs)) return(.std_fig_style())
  out <- .tflspec_fig_style()
  for (k in intersect(names(out), names(fs))) {
    rows <- fs[[k]]
    if (!is.list(rows) || !length(rows)) next
    cols <- names(out[[k]])
    one <- function(r) {
      v <- lapply(cols, function(cn) {
        x <- r[[cn]]
        if (is.null(x) || !length(x)) NA_character_ else as.character(x[[1L]])
      })
      as.data.frame(stats::setNames(v, cols), stringsAsFactors = FALSE)
    }
    out[[k]] <- do.call(rbind, lapply(rows, one))
  }
  out
}
