# The report list's rows with their marks (.report_rows()), an edit at a time:
# an edit of one report works out that report's row, and the rows of the
# reports that read its ARD; the others are kept.  A kept row is never an old
# one: `was` holds what the rows were made from -- the whole definition, the
# spec, the runs, the files -- and is compared first; when anything but some
# reports' own rows differs, or it cannot be told, every row is worked out.

# The files a mark is read from, with their sizes and times: the programs and
# what they source, the spec with its series, the previews' logs and RTFs, the
# company's setup and functions, the study's file; and the runs' index
.marks_files <- function(study) {
  root <- study$path
  lay <- study_layout()
  dirs <- unique(c(dirname(lay[["programs_tfl"]]), lay[["spec"]], lay[["logs_preview"]], lay[["tfl"]]))
  # safe: only read: the files a mark depends on
  own <- study$planner$ard$study
  own <- if (is.data.frame(own) && all(c("key", "value") %in% names(own))) {
    unlist(lapply(own$value[own$key %in% "source" & !is.na(own$value)], .split_bar))
  }
  f <- c(list.files(file.path(root, dirs), recursive = TRUE, full.names = TRUE),
         file.path(root, .study_file()), unname(.study_setup_present(root)),
         own, file.path(root, own))
  list(root, .run_index_stamp(root), .files_stamp(f))
}
.files_stamp <- function(f) {
  i <- file.info(f, extra_cols = FALSE)
  list(f, i$size, as.numeric(i$mtime))
}
# What the programs source from anywhere in the study
.marks_sourced <- function(root) {
  f <- list.files(file.path(root, dirname(study_layout()[["programs_tfl"]])), "[.][Rr]$", recursive = TRUE, full.names = TRUE)
  file.path(root, unique(unlist(lapply(f, .program_sources))))
}

# The reports whose rows may differ between two planners: character() for
# none, NULL for "all, or it cannot be told".  The view's own rows
# (.body_changed_reports()) and the spec's reports, both.
.marks_changed <- function(p, was) {
  a <- .planner_body(p)
  b <- .planner_body(was)
  ids <- character()
  if (!identical(a, b)) {
    # (any error: it cannot be told, so all)
    # safe: NULL means "cannot be told": every row is worked out
    ids <- tryCatch(.body_changed_reports(a, b), error = function(e) NULL)
    if (is.null(ids)) return(NULL)
  }
  sa <- p$spec
  sb <- was$spec
  if (identical(sa, sb)) return(ids)
  # (what else a spec holds -- its text, its base -- is no part of a mark;
  # its study is, with every report's object)
  if (is.null(sa) || is.null(sb) || !identical(sa$study, sb$study) ||
      !identical(names(sa$outputs), names(sb$outputs))) return(NULL)
  o <- names(sa$outputs)
  union(ids, o[!vapply(o, function(i) identical(sa$outputs[[i]], sb$outputs[[i]]), NA)])
}

# The rows (`d`) and what they were made from; `was`: what this gave before.
#  `ard`: with the ARD's states of the official runs;
# `ver`: what else the caller says must be the same (the study's fields are).
.report_marks_next <- function(study, ard = TRUE, ver = NULL, was = NULL) {
  p <- study$planner
  # safe: only which reports there are is read
  all <- p$outputs$output_id
  ver <- list(ver, study$meta)
  files <- .marks_files(study)
  # (the programs as they were source the same files)
  src <- if (!is.null(was) && identical(was$files, files)) was$src else .marks_sourced(study$path)
  at <- .files_stamp(src)
  # (rows of analyses that do not read as a definition, half edited: nothing
  # is kept of such a pass; a report whose sources cannot be told reads itself)
  # safe: NULL: nothing of the pass is kept
  makes <- tryCatch(.ard_report_ids(p), error = function(e) NULL)
  reads <- function(ids) lapply(stats::setNames(nm = ids), function(i)
    tryCatch(.report_ard_ids(p, i, makes), error = function(e) i))
  redo <- NULL
  if (!is.null(was) && !is.null(makes) && identical(was$ard, ard) && identical(was$ver, ver) &&
      identical(was$files, files) && identical(was$at, at) && identical(was$makes, makes)) {
    redo <- .marks_changed(p, was$p)
  }
  if (is.null(redo)) {
    rd <- reads(all)
    d <- .report_marks_rows(study, all, ard)
  } else {
    rd <- was$reads
    d <- was$d
    if (length(redo)) {
      rd[redo] <- reads(redo)
      redo <- all[all %in% redo | vapply(rd[all], function(r) any(r %in% redo), NA)]
      new <- .report_marks_rows(study, redo, ard)
      k <- match(redo, d$output_id)
      for (cn in names(d)) d[[cn]][k] <- new[[cn]]
    }
  }
  # (a pass with an error is not kept: the next one works all out again)
  if (isTRUE(attr(d, "failed")) || isTRUE(attr(if (length(redo)) new, "failed"))) files <- NULL
  attr(d, "failed") <- NULL
  list(d = d, p = p, files = files, src = src, at = at, ver = ver, ard = ard, makes = makes, reads = rd)
}

.report_marks_rows <- function(study, ids, ard) {
  # (a run's record that cannot be read just now, another program holding its
  # file: the rows without it, and said, so that they are not kept)
  failed <- FALSE
  read <- function(expr) tryCatch(expr, error = function(e) {
    message("tflplanner: ", conditionMessage(e))
    failed <<- TRUE
    NULL
  })
  a <- if (ard) read(.ard_status(study, "run", only = ids))
  run <- read(.report_run_light(study, ids))
  d <- .report_rows(study$planner, a, run, ids)
  if (failed) attr(d, "failed") <- TRUE
  d
}

# The definition check of the analysis step, kept report by report (`kept`:
# the session's): a report whose own rows -- its own and those of no report,
# the study's -- are the ones last found good is not read again.  A first
# check, and one where a report's rows do not hold, is the whole study's as
# before: what it says is the whole definition's (#1529)
.ard_check <- function(ard, kept) {
  cut <- .ard_specs_by_report(ard)
  ids <- unique(unlist(lapply(unclass(ard), function(d) if (is.data.frame(d)) as.character(d$output_id))))
  ids <- ids[!is.na(ids) & nzchar(ids) & !startsWith(ids, "@")]
  # (a study of no report: its own rows alone)
  if (!length(ids)) ids <- ""
  own <- stats::setNames(lapply(ids, cut), ids)
  # the one look across reports: a denominator may name an object or an
  # analysis data of any report.  A name gone from there is another report's
  # edit that breaks this one, so the whole is read again
  across <- sort(intersect(
    as.character(ard$analyses$denominator),
    c(as.character(ard$objects$object_id), as.character(ard$analysis_data$data_id))))
  with <- list(.std_ard_statistics(), .std_ard_methods(), across)
  holds <- function() {
    if (!identical(kept$with, with)) return(FALSE)
    changed <- ids[!vapply(ids, function(id) identical(own[[id]], kept$good[[id]]), NA)]
    # (most changed -- the study's own rows did: one reading of the whole)
    if (length(changed) > 3L) return(FALSE)
    all(vapply(changed, function(id) {
      # (its error is said by the whole check below; a warning is the Check
      # tab's to say, this one shows errors only)
      # safe: a failed look is the whole check's to say
      tryCatch({
        suppressWarnings(suppressMessages(.ard_spec(own[[id]])))  # safe: the Check tab says warnings
        TRUE
      }, error = function(e) FALSE)
    }, NA))
  }
  # (stops with the whole definition's message)
  if (!holds()) .ard_spec_last(ard)
  kept$with <- with
  kept$good <- own
  invisible()
}
