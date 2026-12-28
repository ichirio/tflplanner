# Named batches: a study's official run of some of its reports, by a name
# ("Topline", "Interim Analysis", "Final").  A report says which it belongs
# to -- the report list's `batches` column, " | " between several -- so a
# batch needs no list of its own to keep up to date, and the TOC import can
# fill the column (a Topline flag).  The full run (every report) is the
# default and is not a named batch.  programs/batch.R carries them as
# `.batch_sets`; `Rscript programs/autoexec_all.R --batch Topline` runs one.

#' Named batches of a study's reports
#'
#' A named batch is a set of reports an official run can take by name
#' ([run_batch()]`(batch = )`).  A report's batches are the report list's
#' `batches` column (`"Topline | Final"`).
#'
#' * `batch_sets()`: every name and its reports, in the report list's
#'   order.
#' * `set_batch()`: the batch `name` is these reports (and no other): a new
#'   name, or one overwritten.
#' * `rename_batch()`, `remove_batch()`: the name changed, or taken off
#'   every report (the reports stay) and every report the TOC plans.
#'
#' @param x A `tflplanner`.
#' @param name,from,to A batch's name.
#' @param output_ids The reports of the batch.
#' @return `batch_sets()`: a named list of output ids.  `set_batch()`,
#'   `rename_batch()`, `remove_batch()`: the `tflplanner`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: the sample study and its data)
#' p <- create_sample_study(run = FALSE)$planner
#' p <- set_batch(p, "Topline", "14.1.1")
#' p <- set_batch(p, "Final", c("14.1.1", "14.1.2"))
#' batch_sets(p)
#' }
#' options(old)
#' @export
batch_sets <- function(x) {
  b <- x$outputs$batches %||% rep(NA_character_, nrow(x$outputs))
  of <- lapply(b, function(v) if (is.na(v)) character() else .split_bar(v))
  names <- unique(unlist(of))
  stats::setNames(lapply(names, function(n)
    x$outputs$output_id[vapply(of, function(v) n %in% v, NA)]), names)
}

#' @rdname batch_sets
#' @export
set_batch <- function(x, name, output_ids) {
  name <- .check_batch_name(name)
  bad <- setdiff(output_ids, x$outputs$output_id)
  if (length(bad)) {
    stop("No report ", paste(sQuote(bad), collapse = ", "), " on the list.",
         call. = FALSE)
  }
  .batch_change(x, function(sets, id) {
    if (id %in% output_ids) union(sets, name) else
      if (id %in% x$outputs$output_id) setdiff(sets, name) else sets
  })
}

#' @rdname batch_sets
#' @export
rename_batch <- function(x, from, to) {
  to <- .check_batch_name(to)
  x <- .spec_in_step(x)
  names <- unlist(lapply(.toc_entries(x), .entry_sets))
  if (!from %in% names) stop("No batch ", sQuote(from), ".", call. = FALSE)
  if (to %in% names && !identical(to, from)) {
    stop("A batch ", sQuote(to), " exists already.", call. = FALSE)
  }
  .batch_change(x, function(sets, id) replace(sets, sets == from, to))
}

#' @rdname batch_sets
#' @export
remove_batch <- function(x, name) {
  .batch_change(x, function(sets, id) setdiff(sets, name))
}

# Reports' batches, `sets` their names by the reports' ids; each checked
.set_report_batches <- function(x, sets) {
  bad <- setdiff(names(sets), x$outputs$output_id)
  if (length(bad)) stop("No report ", sQuote(bad[1L]), ".", call. = FALSE)
  .set_toc_key(x, "sets", lapply(sets, function(v) {
    v <- unique(trimws(as.character(v)))
    v <- v[!is.na(v) & nzchar(v)]
    for (n in v) .check_batch_name(n)
    if (length(v)) v
  }))
}

# a batch's name: what a batch folder can carry (runs/<stamp>_all_<name>)
.check_batch_name <- function(name) {
  name <- trimws(as.character(name))
  if (length(name) != 1L || is.na(name) || !nzchar(name)) {
    stop("Give the batch a name.", call. = FALSE)
  }
  if (!grepl("^[A-Za-z0-9][A-Za-z0-9 ._-]*$", name)) {
    stop("A batch's name is letters, digits, spaces, . _ - (it names the ",
         "batch folder): ", sQuote(name), ".", call. = FALSE)
  }
  if (grepl("|", name, fixed = TRUE)) stop("No | in a batch's name.", call. = FALSE)
  name
}

# The batches of a TOC entry, and those of every entry -- one planned, with no
# report yet, too -- as `f`(its batches, its id) gives them
.entry_sets <- function(entry) as.character(unlist(lapply(unlist(entry$sets), .split_bar)))
.batch_change <- function(x, f) {
  x <- .spec_in_step(x)
  was <- lapply(.toc_entries(x), .entry_sets)
  now <- Map(f, was, names(was))
  moved <- !unlist(Map(setequal, was, now))
  .toc_key_put(x, "sets", lapply(now[moved], function(v) if (length(v)) v))
}

# The ticks of the Runs tab's report list after "Tick the shown" (`mode`
# "add") or "Untick the shown" (`"remove"`) on the reports a filter shows
.batch_ticks <- function(now, shown, mode) {
  if (identical(mode, "add")) union(now, shown) else setdiff(now, shown)
}
