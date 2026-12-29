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

.rf_template_words <- "%s: its content comes from its template %s: change the template's arguments, or turn the report into code first."
.rf_no_spec_words <- "%s: the report has no SPEC."
.rf_shared_words <- "The report %s shares its file %s with others: it cannot be changed here."
.rf_data_rows_words <- "%s: a %s's data cannot be written as code. Write the R in a row of its analysis data."
.rf_no_rework_words <- "%s: a figure has no rework. Write the R in its analysis data or in its content step."
.rf_steps_not_r_words <- "%s: its data steps are not R code, so they cannot be changed here. Change them in the report's file."

# `f(o)` put into the report `id`'s object: the new planner.  NULL only for a
# planner with no SPEC at all (a script's: the rows alone are its facts).  A
# report in a file shared with others is refused (.stop_said()), and so
# is one that has a template to take its content from when `f` changes the
# content (`content`; its page is the report's own).
.report_object_put <- function(x, id, f, content = TRUE) {
  if (is.null(x$spec)) return(NULL)
  tp <- if (content) .tpl_of(x, id)
  if (!is.null(tp)) {
    .stop_said(.rf_template_words, id, tp$name)
  }
  sp <- .spec_now(x)
  o <- sp$outputs[[id]]
  if (is.null(o)) .stop_said(.rf_no_spec_words, id)
  rel <- sp$where[[id]]
  if (!is.null(rel) && sum(sp$where == rel) > 1L) {
    .stop_said(.rf_shared_words, id, rel)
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
    .stop_said(.rf_data_rows_words, o$id, kind)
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
    .stop_said(.rf_no_rework_words, o$id)
  }
  old <- o$data$steps
  if (length(old) && !all(vapply(old, inherits, NA, "tfl_r"))) {
    .stop_said(.rf_steps_not_r_words, o$id)
  }
  o$data$steps <- if (is.na(code)) NULL else .tflspec_fn(".steps_from_cell")(code)
  o
}

# A table's or listing's rework (the report list's process_code): the object's
# data steps; a planner with no SPEC of the report has the column only
set_report_process_code <- function(x, output_id, code) {
  # safe: only which reports there are is read
  i <- match(output_id, x$outputs$output_id)
  if (is.na(i)) stop("No report ", output_id, ".", call. = FALSE)
  code <- as.character(code %||% NA_character_)[1L]
  if (!is.na(code) && !nzchar(trimws(code))) code <- NA_character_
  y <- .report_object_put(x, output_id, function(o) .object_process_code(o, code))
  if (!is.null(y)) return(y)
  # safe: a planner with no SPEC of the report has this column only
  x$outputs$process_code[i] <- code
  x
}
