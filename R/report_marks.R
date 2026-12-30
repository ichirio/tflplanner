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

# A view without the rows of the reports `ids` (added or gone: their own,
# which no other report's row is made from)
.marks_without <- function(x, ids) {
  if (!length(ids)) return(x)
  if (is.data.frame(x)) {
    if (!"output_id" %in% names(x)) return(x)
    x <- x[!x$output_id %in% ids, , drop = FALSE]
    rownames(x) <- NULL
    return(x)
  }
  if (!is.list(x)) return(x)
  x[] <- lapply(x, .marks_without, ids)
  # safe: rows left out of a copy only compared, never written back
  if (!is.null(x$fig_designs)) x$fig_designs <- x$fig_designs[!names(x$fig_designs) %in% ids]
  x
}

# The reports whose own files are the ones that differ between two
# .marks_files(): a report's file, its report and ARD programs.  character()
# for none; NULL for "all": any other file, the runs' index, the folder
.marks_touched <- function(study, was, now) {
  if (identical(was, now)) return(character())
  if (is.null(was) || !identical(was[1:2], now[1:2])) return(NULL)
  stamp <- function(x) stats::setNames(paste(x[[3L]][[2L]], x[[3L]][[3L]]), x[[3L]][[1L]])
  a <- stamp(was)
  b <- stamp(now)
  k <- union(names(a), names(b))
  f <- k[!mapply(identical, unname(a[k]), unname(b[k]))]
  p <- study$planner
  lay <- study_layout()
  # safe: only which reports there are is read
  ids <- p$outputs$output_id
  own <- function(f) {
    name <- sub("[.][^.]*$", "", basename(f))
    for (id in ids[ids %in% c(name, sub("^ard_", "", name))]) {
      if (identical(f, file.path(study$path, tflspec::.study_path("outputs"), paste0(id, ".yml"))) ||
          identical(f, file.path(study$path, lay[["programs_ard"]], .ard_prog_name(id))) ||
          identical(f, file.path(study$path, lay[["programs_tfl"]], report_info(p, id)$program))) return(id)
    }
    NA_character_
  }
  out <- vapply(f, own, "", USE.NAMES = FALSE)
  if (anyNA(out)) return(NULL)
  unique(out)
}

# The reports whose rows may differ between two planners: character() for
# none, NULL for "all, or it cannot be told".  The view's own rows
# (.body_changed_reports()) and the spec's reports, both.  A report added or
# gone is one of them; the others in another order are "all".
.marks_changed <- function(p, was) {
  a <- .planner_body(p)
  b <- .planner_body(was)
  now <- a$outputs$output_id
  old <- b$outputs$output_id
  new <- setdiff(now, old)
  gone <- setdiff(old, now)
  a <- .marks_without(a, new)
  b <- .marks_without(b, gone)
  ids <- character()
  if (!identical(a, b)) {
    # (any error: it cannot be told, so all)
    # safe: NULL means "cannot be told": every row is worked out
    ids <- tryCatch(.body_changed_reports(a, b), error = function(e) NULL)
    if (is.null(ids)) return(NULL)
  }
  sa <- p$spec
  sb <- was$spec
  ids <- unique(c(ids, new, gone))
  if (identical(sa, sb)) return(ids)
  # (what else a spec holds -- its text, its base -- is no part of a mark;
  # its study is, with every report's object)
  if (is.null(sa) || is.null(sb)) return(NULL)
  # (the study but for the TOC's entries, each its report's own)
  shared <- function(s) {
    x <- s$study
    x$toc$outputs <- NULL
    x
  }
  if (!identical(shared(sa), shared(sb))) return(NULL)
  # each report's object and TOC entry, by ID; the order is the list's own
  # (.body_changed_reports() above)
  entries <- function(s) {
    e <- s$study$toc$outputs %||% list()
    stats::setNames(e, vapply(e, function(i) as.character(i$id %||% ""), ""))
  }
  differ <- function(a, b) {
    k <- union(names(a), names(b))
    k[!vapply(k, function(i) identical(a[[i]], b[[i]]), NA)]
  }
  unique(c(ids, differ(sa$outputs, sb$outputs), differ(entries(sa), entries(sb))))
}

# An edit of one report: what reads the statuses hears it, and it is counted,
# so that the marks' memo can tell it from a change outside the definition (a
# run ended, a file written) -- an edit's own change it finds in the planner
.status_edited <- function(rv) {
  shiny::isolate({
    rv$status_ver <- rv$status_ver + 1L
    rv$status_edits <- (rv$status_edits %||% 0L) + 1L
  })
}

# What a mark is made from besides the planner and the study's files: the
# packages, the code options, the company's catalogs and tflspec's methods
.marks_outside <- function() {
  libs <- .libPaths()
  methods <- file.path(tflspec::tfl_series_dir(tflspec::.style_series_default), "ard_methods.yml")
  # (a part the study's copy has not, or one that does not read: its message
  # stands for it -- the list is drawn in an observer, an error would close the
  # session; whoever uses the part says it)
  # safe: the message is kept: a part mended is seen
  part <- function(read) tryCatch(read(), error = function(e) conditionMessage(e))
  list(libs, .came_at(libs), .code_context$opts, .code_hash_rec$builds,
       part(.std_ard_statistics), part(.std_ard_methods), .files_stamp(methods))
}

# The rows (`d`) and what they were made from; `was`: what this gave before.
#  `ard`: with the ARD's states of the official runs;
# `ver`: what else the caller says must be the same (the study's fields are).
# `secs`: how long a study's first pass may take at a time, when it is made
# ahead of the list that shows it.  What it did not come to has no mark
# (never an earlier one) and is in `todo`: given back as `was`, the next call
# goes on; one without `secs` ends it.
.report_marks_next <- function(study, ard = TRUE, ver = NULL, was = NULL, secs = Inf) {
  end <- proc.time()[["elapsed"]] + secs
  p <- study$planner
  # safe: only which reports there are is read
  all <- p$outputs$output_id
  ver <- list(ver, study$meta, .marks_outside())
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
  touched <- if (!is.null(was)) .marks_touched(study, was$files, files)
  if (!is.null(was) && !is.null(makes) && !is.null(touched) && identical(was$ard, ard) &&
      identical(was$ver, ver) && identical(was$at, at)) {
    redo <- .marks_changed(p, was$p)
    if (!is.null(redo)) redo <- union(redo, touched)
  }
  failed <- FALSE
  todo <- character()
  if (is.null(redo) && is.finite(secs)) {
    rd <- reads(all)
    d <- .report_facts_kept(p)
    todo <- all
  } else if (is.null(redo)) {
    rd <- reads(all)
    d <- .report_marks_rows(study, all, ard)
    failed <- isTRUE(attr(d, "failed"))
  } else {
    rd <- was$reads
    d <- was$d
    failed <- isTRUE(was$failed)
    todo <- was$todo
    # (a report added or gone, or an ARD: any report may read another now)
    moved <- !identical(all, d$output_id) || !identical(was$makes, makes)
    if (moved) rd <- reads(all) else if (length(redo)) rd[redo] <- reads(redo)
    if (moved || length(redo)) {
      redo <- all[vapply(all, function(i) i %in% redo || !identical(rd[[i]], was$reads[[i]]) ||
                           any(c(rd[[i]], was$reads[[i]]) %in% redo), NA)]
      d <- d[match(all, d$output_id), , drop = FALSE]
      d$output_id <- all
      rownames(d) <- NULL
      todo <- intersect(todo, all)
    }
    if (length(redo)) {
      new <- .report_marks_rows(study, redo, ard)
      failed <- failed || isTRUE(attr(new, "failed"))
      d <- .marks_put(d, new)
      todo <- setdiff(todo, redo)
    }
  }
  while (length(todo)) {
    # (what is the same for every report is read once a call, so a few at a
    # time; made ahead, one: its ARD program may have to be made for it)
    ids <- utils::head(todo, if (is.finite(secs)) 1L else 4L)
    new <- .report_marks_rows(study, ids, ard)
    failed <- failed || isTRUE(attr(new, "failed"))
    d <- .marks_put(d, new)
    todo <- setdiff(todo, ids)
    if (proc.time()[["elapsed"]] >= end) break
  }
  # (a pass with an error is not kept: the next one works all out again)
  if (failed && !length(todo)) files <- NULL
  attr(d, "failed") <- NULL
  list(d = d, p = p, files = files, src = src, at = at, ver = ver, ard = ard, makes = makes, reads = rd,
       path = study$path, todo = todo, failed = failed)
}

# The rows `d` with those of `new` in their places
.marks_put <- function(d, new) {
  k <- match(new$output_id, d$output_id)
  for (cn in names(d)) d[[cn]][k] <- new[[cn]]
  d
}

# The list's rows without their marks -- what the definition says of each
# report, no run and no ARD read (`state` NA: not looked at) --, kept for the
# next reader: the study's list and the runs search them, Make a report's list
# puts its marks on them.  Made again when the planner or the study's copy of
# its series is another
.report_facts_last <- new.env(parent = emptyenv())
.report_facts_of <- function(p) list(p, .series_copy_state(p$spec$study$dir))
.report_facts_same <- function(p) identical(.report_facts_last$of, .report_facts_of(p))
.report_facts_kept <- function(p) {
  of <- .report_facts_of(p)
  if (!identical(.report_facts_last$of, of)) {
    .report_facts_last$of <- NULL
    d <- .report_rows(p)
    d$state <- rep(NA_character_, nrow(d))
    .report_facts_last$d <- d
    .report_facts_last$of <- of
  }
  .report_facts_last$d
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
  p <- study$planner
  # safe: only which reports there are is read
  every <- length(ids) && identical(ids, p$outputs$output_id)
  if (every || .report_facts_same(p)) {
    d <- .report_facts_kept(p)
    d <- d[match(ids, d$output_id), , drop = FALSE]
    rownames(d) <- NULL
    d$state <- .report_state(if (is.null(a)) NA else a$state[match(ids, a$output_id)],
                             if (is.null(run)) NA else run$status[match(ids, run$output_id)])
    if (!is.null(run)) d$preview_error <- run$preview_error[match(ids, run$output_id)] %in% TRUE
  } else d <- .report_rows(p, a, run, ids)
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
      # safe: the error is said by the whole check below
      tryCatch({
        # safe: warnings are the Check tab's
        suppressWarnings(suppressMessages(.ard_spec(own[[id]])))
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
