# A report's own code, its datasets and its figure ARD source, written to
# the report's SPEC object (tflplanner#1513, step 3).  The facts that live in
# the object alone from here on, the rows of the old tables made from it and
# read only:
#
#   the report's R code of a step (the report sheet's data_code, content_code)
#                                     o$data$code (a table's), o$content (!r)
#   a table's or listing's rework     o$data$steps (outputs$process_code)
#   a figure's ARD source             o$page$report$ard_source (report sheet)
#   a report's datasets               its line of toc.yml `datasets:`
#
# Nobody assigns those columns for a report with a SPEC of its own; a planner
# with no SPEC of the report (a script's, a test's) has only the rows, which
# its writers keep setting as before.

# What a refusal says (a classed error: a caller that goes on says it and leaves the report)
.object_refused <- function(msg) {
  stop(structure(class = c("tflplanner_object_refused", "error", "condition"),
                 list(message = msg, call = NULL)))
}

# `f(o)` put into the report `id`'s object: the new planner.  NULL only for a
# planner with no SPEC at all (a script's: the rows alone are its facts).  A
# report in a file shared with others is refused (.object_refused()), and so
# is one that has a template to take its content from when `f` changes the
# content (`content`; its page is the report's own).
.report_object_put <- function(x, id, f, content = TRUE) {
  if (is.null(x$spec)) return(NULL)
  tp <- if (content) .tpl_of(x, id)
  if (!is.null(tp)) {
    .object_refused(sprintf(paste0("%s: its content comes from its template %s: change the template's arguments, ",
                                   "or turn the report into code first."), id, tp$name))
  }
  sp <- .spec_now(x)
  o <- sp$outputs[[id]]
  if (is.null(o)) .object_refused(sprintf("%s: the report has no SPEC.", id))
  rel <- sp$where[[id]]
  if (!is.null(rel) && sum(sp$where == rel) > 1L) {
    .object_refused(sprintf("The report %s shares its file %s with others.", id, rel))
  }
  .spec_set_report(x, id, f(o))
}

# The R code of a step on the object: the content as one `!r`, a table's data
# as code (`source: code`); NA: the step is the definition again (a table's
# data from its ARD, a content with no items yet)
.object_step_code <- function(o, step, code) {
  kind <- o$kind %||% "table"
  if (identical(step, "content")) {
    if (!is.na(code)) o$content <- tflspec::tfl_r(code)
    else if (inherits(o$content, "tfl_r")) o$content <- list()
    return(o)
  }
  if (kind %in% c("figure", "listing")) {
    if (is.na(code)) return(o)
    stop(sprintf(paste0("%s: a %s's data is a list of data rows, not code: the R is a row's `then:` or ",
                        "`code:` on the analysis_data sheet."), o$id, kind), call. = FALSE)
  }
  if (!is.na(code)) {
    o$data$source <- "code"
    o$data$code <- tflspec::tfl_r(code)
  } else if (identical(o$data$source, "code")) {
    o$data$code <- NULL
    o$data$source <- "ard"
  }
  o
}

# A table's or listing's rework (R after the data is read) on the object
.object_process_code <- function(o, code) {
  if (!(o$kind %||% "table") %in% c("table", "listing")) {
    stop(sprintf("%s: a figure has no rework.", o$id), call. = FALSE)
  }
  old <- o$data$steps
  if (length(old) && !all(vapply(old, inherits, NA, "tfl_r"))) {
    stop(sprintf("%s: its data steps are not R; they are changed in the report's file.", o$id), call. = FALSE)
  }
  o$data$steps <- if (is.na(code)) NULL else .tflspec_fn(".steps_from_cell")(code)
  o
}

# `datasets` as the report's line of the TOC says them (a list; none: the
# line's key is taken out) -- and the rows made again from it
.spec_set_toc_datasets <- function(p, output_id, datasets = character()) {
  toc <- p$spec$study$toc
  lines <- toc$outputs %||% list()
  k <- match(output_id, vapply(lines, function(e) as.character(e$id %||% ""), ""))
  if (is.na(k)) stop(sprintf("%s: the report has no line in the TOC.", output_id), call. = FALSE)
  datasets <- as.character(datasets)
  lines[[k]]$datasets <- if (length(datasets)) as.list(datasets)
  toc$outputs <- lines
  p$spec <- .spec_put_toc(p$spec, toc)
  .spec_view_output(p, output_id)
}

# A table's or listing's rework (the report list's process_code): the object's
# data steps; a planner with no SPEC of the report has the column only
set_report_process_code <- function(x, output_id, code) {
  i <- match(output_id, x$outputs$output_id)
  if (is.na(i)) stop("No report ", output_id, ".", call. = FALSE)
  code <- as.character(code %||% NA_character_)[1L]
  if (!is.na(code) && !nzchar(trimws(code))) code <- NA_character_
  y <- .report_object_put(x, output_id, function(o) .object_process_code(o, code))
  if (!is.null(y)) return(y)
  x$outputs$process_code[i] <- code
  x
}
