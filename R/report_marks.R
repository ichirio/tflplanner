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
  all <- p$outputs$output_id
  ver <- list(ver, study$meta)
  files <- .marks_files(study)
  # (the programs as they were source the same files)
  src <- if (!is.null(was) && identical(was$files, files)) was$src else .marks_sourced(study$path)
  at <- .files_stamp(src)
  # (a state not known: from a record that did not read, looked at too)
  held <- if ("not known" %in% was$d$state) .run_records_stamp(study$path)
  # (rows of analyses that do not read as a definition, half edited: nothing
  # is kept of such a pass; a report whose sources cannot be told reads itself)
  makes <- tryCatch(.ard_report_ids(p), error = function(e) NULL)
  reads <- function(ids) lapply(stats::setNames(nm = ids), function(i)
    tryCatch(.report_ard_ids(p, i, makes), error = function(e) i))
  redo <- NULL
  if (!is.null(was) && !is.null(makes) && identical(was$ard, ard) && identical(was$ver, ver) &&
      identical(was$files, files) && identical(was$held, held) && identical(was$at, at) && identical(was$makes, makes)) {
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
  list(d = d, p = p, files = files, held = if ("not known" %in% d$state) held, src = src, at = at,
       ver = ver, ard = ard, makes = makes, reads = rd)
}

.report_marks_rows <- function(study, ids, ard) {
  # (what stops the reading is said, so that the rows are not kept)
  failed <- FALSE
  withCallingHandlers({
    # (the ARDs' states not asked for: none to add to the runs')
    a <- if (ard) .read_or_say(.ard_status(study, "run", only = ids)) else
      data.frame(output_id = character(), state = character())
    run <- .read_or_say(.report_run_light(study, ids))
  }, tflplanner_not_read = function(m) failed <<- TRUE)
  d <- .report_rows(study$planner, a, run, ids)
  if (failed) attr(d, "failed") <- TRUE
  d
}
