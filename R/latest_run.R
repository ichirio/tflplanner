# The screens read the latest official run (G4, slice A'').
#
# D (design aid) readers keep the study's working output/ -- what previews
# and hand runs leave: the builder, the figure designer, the ARD tab.
# R (result) readers read the latest official run, a batch folder of runs/:
# a report's state, the report list's marks, the RTF a report has (its
# `rtf_path`), the ARD state the report list shows.
#
# This file is the one reader of the runs.  tfl_run_index() says what
# each finished run made; the functions after it answer the screens'
# questions from it.

# A time as batch.txt writes it (year-month-day hour:minute:second); NA in
# any other form
.as_time <- function(x) as.POSIXct(x, format = "%Y-%m-%d %H:%M:%S")

.empty_run_index <- function() {
  data.frame(run = character(), started = .as_time(character()),
             finished = .as_time(character()), part = character(),
             program = character(), output_id = character(),
             status = character(), md5 = character(), path = character(),
             stringsAsFactors = FALSE)
}

#' The official runs of a study, and each report's latest
#'
#' `tfl_run_index()` reads every finished official run of a study (the batch
#' folders [tfl_runner_code()]'s runner makes): one row per program it ran.
#' `tfl_latest_run()` answers per report: the newest run that made it
#' without error.  A run that failed still answers for the reports it made;
#' a run of the ARD only answers for the ARD.
#'
#' A run counts when its `batch.txt` says when it finished (a `Finished :`
#' time that reads as year-month-day hour:minute:second) and names this study
#' (study.yml's `study_id`), has the line `Verified : yes` (the runner writes
#' it last, after `issues.csv`, so the run's end record is whole) and
#' `Kind : run`, and has no `Re-run :` line, and its `run.csv` has the
#' `output_id` column.  So a run still going, a run folder of another study
#' put under `runs/`, the runs of an older runner, a preview, and a batch
#' folder that was run again (even when it is copied back into `runs/`) do not
#' count.
#'
#' @param study_dir The study folder (the one with study.yml).
#' @param report_id Output ids.
#' @param part `"tfl"`: the run that made the report; `"ard"`: the run that
#'   made its ARD.
#' @return `tfl_run_index()`: a data frame, newest run first: `run` (the
#'   batch folder's name), `started`, `finished` (POSIXct), `part`,
#'   `program`, `output_id`, `status`, `md5` (the program's), `path` (the
#'   batch folder).
#'   `tfl_latest_run()`: a data frame with one row per `report_id`, in
#'   order: `output_id`, `run`, `path`, `finished`, `md5`; `NA` where no run
#'   made it.
#' @examples
#' d <- tempfile()
#' dir.create(d)
#' writeLines(c("spec_version: 3", "study_id: S-1"), file.path(d, "study.yml"))
#' tfl_latest_run(d, c("T-1", "T-2"))
#' @keywords internal
#' @export
tfl_run_index <- function(study_dir) {
  root <- file.path(study_dir, "runs")
  sf <- file.path(study_dir, .study_file())
  id <- if (file.exists(sf)) tryCatch(tflspec::.yaml_read(sf)$study_id,
                                      error = function(e) NULL)
  if (!length(id) || !dir.exists(root)) return(.empty_run_index())
  id <- as.character(id)[[1L]]
  rows <- lapply(list.dirs(root, full.names = FALSE, recursive = FALSE),
                 function(d) .run_index_one(study_dir, d, id))
  unread <- vapply(rows, isTRUE, NA)
  ends <- lapply(rows[unread], attr, "finished")
  rows <- rows[!unread]
  out <- do.call(rbind, c(list(.empty_run_index()), rows))
  out <- out[order(out$started, out$run, decreasing = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  if (length(ends)) attr(out, "unread") <- max(do.call(c, ends))
  out
}

#' @rdname tfl_run_index
#' @export
tfl_latest_run <- function(study_dir, report_id, part = c("tfl", "ard")) {
  part <- match.arg(part)
  r <- .latest_ok(list(path = study_dir), report_id, part, idx = tfl_run_index(study_dir))
  run <- basename(r$path)
  run[is.na(r$path)] <- NA_character_
  data.frame(output_id = r$output_id, run = run, path = r$path,
             finished = r$finished, md5 = r$md5, stringsAsFactors = FALSE)
}

# one batch folder's rows, or NULL when it does not count; TRUE for an official
# run that counts and whose run.csv does not read: what it made is not known
.run_index_one <- function(study_dir, run, study_id) {
  path <- file.path(study_dir, "runs", run)
  bt <- file.path(path, "batch.txt")
  csv <- file.path(path, "run.csv")
  if (!file.exists(bt) || !file.exists(csv)) return(NULL)
  lines <- readLines(bt, warn = FALSE, encoding = "UTF-8")
  field <- function(key) {
    v <- grep(paste0("^", key, "\\s*:"), lines, value = TRUE)
    if (length(v)) trimws(sub("^[^:]*:", "", v[[1L]])) else NA_character_
  }
  # (finished: a Finished time that reads; an empty or broken one is not)
  fin <- .as_time(field("Finished"))
  if (is.na(fin) || !identical(field("Study"), study_id)) return(NULL)
  # the end record: verified, an official run, never a run again
  if (!identical(field("Verified"), "yes") || !identical(field("Kind"), "run") ||
      any(grepl("^Re-run\\s*:", lines))) {
    return(NULL)
  }
  # (cut short, or held by another program: any error is "it does not read")
  r <- .read_record(study_dir, csv, tflspec::.csv_read(csv, colClasses = "character"))
  if (is.null(r)) return(structure(TRUE, finished = fin))
  need <- c("part", "program", "output_id", "status", "md5")
  if (!nrow(r) || !all(need %in% names(r))) return(NULL)
  data.frame(run = run, started = .as_time(field("Started")),
             finished = fin, r[need],
             path = normalizePath(path, winslash = "/", mustWork = FALSE),
             stringsAsFactors = FALSE)
}

# what changes when a run ends: runs/*/batch.txt (written last, once), with
# study.yml (the study's id says whose runs count)
.run_index_stamp <- function(path) {
  bt <- Sys.glob(file.path(path, "runs", "*", "batch.txt"))
  one <- function(f) {
    f <- f[file.exists(f)]
    if (!length(f)) return("")
    paste(length(f), format(max(file.mtime(f)), "%Y%m%d%H%M%OS3"), sum(file.size(f)))
  }
  paste(one(bt), one(file.path(path, .study_file())), sep = "|")
}

# `expr`; NULL when it stops, whatever stops it: what the runs say is not
# known then.  The reason is in the log, as a message of its own class: an
# answer made without it is not kept (.report_marks_rows()).  `kept`: it is,
# till the file is another (.read_record())
.read_or_say <- function(expr, kept = FALSE) {
  tryCatch(expr, error = function(e) {
    message(structure(class = c(if (!kept) "tflplanner_not_read", "message", "condition"),
                      list(message = paste0("tflplanner: ", conditionMessage(e), "\n"), call = NULL)))
    NULL
  })
}

# The runs' records that did not read, by study folder: each file as it was
# then.  While it is the same it is not read again, nor said again
.run_unread <- new.env(parent = emptyenv())

# A record as it is: its size, its time and whether it opens (a program that
# holds it changes neither)
.record_look <- function(f) {
  # (either says it does not open)
  no <- function(e) FALSE
  list(.files_stamp(f), tryCatch({
    close(file(f, "rb"))
    TRUE
  }, error = no, warning = no))
}

# The record `f` of a run of the study in `path`, as `expr` reads it; NULL when
# it does not read
.read_record <- function(path, f, expr) {
  # (looked at before the reading: one that changes meanwhile is read again)
  now <- .record_look(f)
  if (identical(.run_unread[[path]][[f]], now)) return(NULL)
  x <- .read_or_say(expr, kept = TRUE)
  .run_unread[[path]][[f]] <- if (is.null(x)) now
  x
}
# ... its ard_status.csv
.run_ard_record <- function(study, root) {
  .read_record(study$path, file.path(root, "output", "ard", "ard_status.csv"),
               .read_ard_status(study, root = root))
}

# The records that did not read and are still as they were; the others are
# taken off, to be read again
.still_unread <- function(path) {
  was <- .run_unread[[path]]
  .run_unread[[path]] <- was[vapply(names(was), function(f) identical(.record_look(f), was[[f]]), NA)]
  names(.run_unread[[path]])
}

.run_index_memo <- new.env(parent = emptyenv())

# Every finished run of the study, newest first (tfl_run_index()), read
# again only when a run ended since.  Its attribute `unread`: the end of the
# latest run that does not read (Inf: none does), whose reports are not known
# (.not_known_since()); such an index is read again when that record changed.
.run_index <- function(study) {
  path <- study$path
  key <- .run_index_stamp(path)
  hit <- .run_index_memo[[path]]
  if (!is.null(hit) && identical(hit$key, key) && all(hit$unread %in% .still_unread(path))) return(hit$idx)
  idx <- .read_or_say(tfl_run_index(path))
  # (what stopped it is not told: not kept)
  if (is.null(idx)) return(structure(.empty_run_index(), unread = as.POSIXct(Inf)))
  .run_index_memo[[path]] <- list(key = key, unread = names(.run_unread[[path]]), idx = idx)
  idx
}

# Is it not known what the runs made of each row of `att` (.latest_attempt()):
# a run later than it, or than none, does not read
.not_known_since <- function(att, idx) {
  end <- attr(idx, "unread")
  if (is.null(end)) return(rep(FALSE, nrow(att)))
  is.na(att$finished) | att$finished < end
}

# The latest run that made each id without error, from the index read once
# (a failed run still answers for the reports it made; a run of the ARD only
# answers for the ARD): `output_id`, `path` (the batch folder), `finished`,
# `md5` (of the program it ran); NA where there is none.  `part`: "tfl" (the
# report) or "ard" (its ARD).
.latest_ok <- function(study, ids, part = "tfl", idx = .run_index(study)) {
  ids <- as.character(ids)
  x <- idx[idx$part %in% part & idx$status %in% "OK" & !is.na(idx$output_id) &
             nzchar(idx$output_id), , drop = FALSE]
  i <- match(ids, x$output_id)
  data.frame(output_id = ids, path = x$path[i], finished = x$finished[i],
             md5 = x$md5[i], stringsAsFactors = FALSE)
}

# The RTF a report's latest OK run made (NA: no such run)
.run_rtf <- function(study, id) {
  root <- .latest_ok(study, id)$path[1L]
  if (is.na(root)) NA_character_ else file.path(root, report_info(study$planner, id)$file)
}

# The newest row of each id and part, whatever its status: `output_id`,
# `status`, `path`, `finished`, `program` (study-relative) and its `md5`,
# `log` (absolute) and `note` (what run.csv says of it).  NA where no run
# tried it.
.latest_attempt <- function(study, ids, part = "tfl", idx = .run_index(study)) {
  ids <- as.character(ids)
  x <- idx[idx$part %in% part & !is.na(idx$output_id) & nzchar(idx$output_id), ,
           drop = FALSE]
  i <- match(ids, x$output_id)
  out <- data.frame(output_id = ids, status = x$status[i], path = x$path[i],
                    finished = x$finished[i], program = x$program[i],
                    md5 = x$md5[i], log = rep(NA_character_, length(ids)),
                    note = rep(NA_character_, length(ids)), stringsAsFactors = FALSE)
  for (pth in unique(stats::na.omit(out$path))) {
    r <- tryCatch(utils::read.csv(file.path(pth, "run.csv"), colClasses = "character"),
                  error = function(e) NULL)
    if (is.null(r) || !all(c("part", "output_id") %in% names(r))) next
    for (j in which(out$path %in% pth)) {
      m <- which(r$part %in% part & r$output_id %in% out$output_id[j])[1L]
      if (is.na(m)) next
      lg <- if ("log" %in% names(r)) r$log[m] else NA_character_
      if (!is.na(lg) && nzchar(lg)) {
        out$log[j] <- if (grepl("^([A-Za-z]:|[/\\\\])", lg)) lg else file.path(pth, lg)
      }
      if ("note" %in% names(r) && !is.na(r$note[m])) out$note[j] <- r$note[m]
    }
  }
  out
}

# A later attempt failed: the latest attempt is not OK, and there is no OK
# run or the attempt is newer than it (`att`, `ok`: one row each)
.attempt_failed <- function(att, ok) {
  if (is.na(att$status[1L]) || identical(att$status[1L], "OK")) return(FALSE)
  is.na(ok$path[1L]) || isTRUE(att$finished[1L] > ok$finished[1L])
}

# The files a program sources, as it writes them
.program_sources <- function(prog) {
  txt <- readLines(prog, warn = FALSE, encoding = "UTF-8")
  src <- regmatches(txt, regexpr("^\\s*source\\(\"[^\"]+\"", txt))
  unique(sub("^\\s*source\\(\"", "", sub("\"$", "", src)))
}

# Is a file the program sources (programs/tfl/fig_setup.R, a setup of the
# user's) another one than when the run at `run_path` ended: by the md5 of
# the run's record (a copied study's files have the time of the copy), by its
# time when the record has it not.  The program itself is not in it: its md5
# says whether it changed.  `but`: files left out.
.program_sources_changed <- function(prog, root, run_path, finished, but = character()) {
  src <- .program_sources(prog)
  path <- function(f) normalizePath(f, "/", mustWork = FALSE)
  .files_changed_since(src[!path(file.path(root, src)) %in% path(but)], root, run_path, finished)
}
# ... is one of the files `src` (paths from the study folder, or whole)?
.files_changed_since <- function(src, root, run_path, finished) {
  if (!length(src)) return(FALSE)
  snap <- if (!is.na(run_path)) .run_record(run_path, "snapshot.csv", c("path", "md5"))
  full <- .data_file(root, src)
  was <- if (is.null(snap)) rep(NA_character_, length(src)) else snap$md5[match(src, snap$path)]
  now <- .md5_kept(full)
  # (one the run had and that is gone)
  if (any(!is.na(was) & !file.exists(full))) return(TRUE)
  known <- !is.na(was) & nzchar(was) & !is.na(now)
  if (any(was[known] != now[known])) return(TRUE)
  ts <- lapply(full[!known], .mtime)
  any(vapply(ts, function(x) isTRUE(x > finished), NA))
}

# The program is not the one the run ran: its md5 now is not the run's
# (without a recorded md5: its time is after the run's end), or a file it
# sources changed after the run ended.  `setup`: the run recorded the study
# setup it used, which is held to by its text (.report_setup_changed()): the
# setup's time is not looked at -- written again with the same text, it
# outdates no report
.program_changed <- function(prog, root, md5, finished, run_path = NA_character_,
                             setup = FALSE) {
  if (!file.exists(prog)) return(FALSE)
  if (!is.na(md5) && nzchar(md5)) {
    if (!.md5_matches(prog, md5)) return(TRUE)
  } else if (isTRUE(.mtime(prog) > finished)) return(TRUE)
  .program_sources_changed(prog, root, run_path, finished,
                           if (setup) .study_setup_present(root) else character())
}

# The ARD `ard_id`'s definition now, or its program or setup, is not the one
# of the run at `run_path` (FALSE: no record of it)
.ard_changed_since <- function(study, ard_id, run_path) {
  r <- .run_ard_record(study, run_path) %||% .ard_status_empty()
  r <- r[match(ard_id, r$output_id), ]
  was <- r$definition
  if (is.na(was) || !nzchar(was)) return(FALSE)
  now <- .ard_hash_accepted(study, ard_id)
  !all(is.na(now)) &&
    (!was %in% now || .ard_made_other(study, ard_id, r, .ard_made_now(study, ard_id, stats::setNames(list(now), ard_id)), run_path))
}

# The study setup is not the one of the failed attempt: the one its report
# program recorded, else (a program that stopped records none) a setup file
# written after the run ended; or a file it sources is another one
.setup_changed_since <- function(root, id, run_path, finished, now) {
  if (.files_changed_since(.setup_sourced(root), root, run_path, finished)) return(TRUE)
  was <- .report_setup_recorded(run_path, id)
  if (!is.na(was) && nzchar(was)) return(.report_setup_changed(was, root, now))
  f <- unname(c(.study_setup_present(root), .setup_series_r_files(root)))
  isTRUE(any(file.mtime(f) > finished))
}

# What has changed since a failed attempt (`att`: one row of
# .latest_attempt()), in the words of an outdated run's `why`: then the
# failure is of what is no more, and the report is to be run again, not in
# error.  `ard_id`: the ARD it prints (NA: none)
.changed_since_attempt <- function(study, id, att, ard_id,
                                   now = .report_setup_hash(study$path)) {
  root <- study$path
  rec <- .report_setup_recorded(att$path, id)
  c(if (.program_changed(file.path(root, att$program), root, att$md5, att$finished, att$path,
                        !is.na(rec) && nzchar(rec)))
      "program",
    if (.setup_changed_since(root, id, att$path, att$finished, now)) "setup",
    # (the first of its ARDs that changed names it)
    utils::head(unlist(lapply(ard_id[!is.na(ard_id)], function(a) {
      if (.ard_changed_since(study, a, att$path)) paste0("ard:", a)
    })), 1L))
}

# A report's last preview failed: its log says so, and is newer than the
# working RTF (a design aid's fact; it does not change the report's state)
.preview_failed <- function(study, ids) {
  p <- study$planner
  lay <- study_layout()
  vapply(ids, function(id) {
    info <- report_info(p, id)
    t_rtf <- .mtime(file.path(study$path, info$file))
    log <- file.path(study$path, lay[["logs_preview"]],
                     sub("\\.[Rr]$", ".log", info$program))
    t_log <- .mtime(log)
    !is.na(t_log) && (is.na(t_rtf) || t_log > t_rtf) && .log_failed(log)
  }, NA, USE.NAMES = FALSE)
}

# The reports whose ARD the report `id` prints: its own, and the one a
# figure's ARD source names (.batch_reads_one(), the official run's decision)
.report_ard_ids <- function(p, id, makes = .ard_report_ids(p)) {
  r <- if (id %in% output_ids(p)) tryCatch(.batch_reads_one(p, id, makes), error = function(e) NULL)
  unique(c(id, r$reads[!is.na(r$reads)]))
}

# Which of `ids` print an ARD that failed as the run in the folder `dir` had
# it: its own run.csv's `ard` rows (an analysis that failed is an ERROR there,
# though the report's program ended well), else -- a run of the reports
# alone -- the last run of that ARD before it
.run_ard_failed <- function(study, dir, ids) {
  run <- .read_run_csv(dir, "run.csv", c("part", "output_id", "status"))
  here <- if (!is.null(run)) run[run$part %in% "ard", , drop = FALSE]
  idx <- .run_index(study)
  same <- normalizePath(idx$path, "/", mustWork = FALSE) %in% normalizePath(dir, "/", mustWork = FALSE)
  end <- suppressWarnings(max(idx$finished[same]))
  before <- idx[idx$part %in% "ard" & !same & idx$finished <= end, , drop = FALSE]
  bad <- function(a) {
    st <- here$status[match(a, here$output_id)]
    if (!length(st) || is.na(st)) st <- before$status[match(a, before$output_id)]
    length(st) == 1L && !is.na(st) && !identical(as.character(st), "OK")
  }
  ids[vapply(ids, function(id) any(vapply(.report_ard_ids(study$planner, id), bad, NA)), NA)]
}

# The state of each of `ids`' ARD by the latest official runs (.ard_status()),
# named by id: NA where it has none, "not known" where it cannot be read
.run_ard_states <- function(study, ids) {
  a <- .read_or_say(.ard_status(study, "run", only = ids))
  s <- if (is.null(a)) rep("not known", length(ids)) else a$state[match(ids, a$output_id)]
  stats::setNames(s, ids)
}

# Each report's state from the latest official run, for study_status() and
# the report list alike (one reader, so the two cannot drift): a data frame,
# one row per id, with
#   `state`   "error" (the latest attempt failed, is newer than the last
#             OK run, if any, and nothing of it has changed since), "not
#             run" (no OK run), "outdated" (see `why`; also a failed attempt
#             with something changed since), "not known" (a later run, or
#             the ARD it prints, does not read), "ok"
#   `why`     for "outdated": "program" (its md5 is not the run's, or a file
#             it sources is newer than the run), "setup" (the study setup
#             is not the run's), "ard:<id>" (the ARD it prints is not the
#             one it was made from)
#   `failed_ard` for "error": the report whose ARD failed, when it is that
#             (a figure that reads another report's)
#   `finished` the OK run's end; `run_path` its batch folder (NA: none)
#   `log`     the failed attempt's log; else the OK run's (NA: none)
.report_run_state <- function(study, ids = output_ids(study$planner)) {
  p <- study$planner
  root <- study$path
  lay <- study_layout()
  idx <- .run_index(study)
  ok <- .latest_ok(study, ids, "tfl", idx)
  att <- .latest_attempt(study, ids, "tfl", idx)
  lost <- .not_known_since(att, idx)
  now <- .report_setup_hash(root)
  sourced <- .setup_sourced(root)
  # (a figure's own run folder: its ARD's status and its record are read there)
  ard_why <- .fig_ard_why(study, ids, roots = stats::setNames(ok$path, ids))
  # (a definition that does not read, half edited: each reads its own)
  # safe: a status only: with a definition half edited each report reads its own
  makes <- tryCatch(.ard_report_ids(p), error = function(e) character())
  n <- length(ids)
  state <- rep("", n)
  why <- rep("", n)
  log <- rep(NA_character_, n)
  for (k in seq_len(n)) {
    if (lost[k]) {
      state[k] <- "not known"
    } else if (.attempt_failed(att[k, ], ok[k, ])) {
      log[k] <- att$log[k]
      # (the ARDs it prints: a figure's, the official run's decision -- a
      # table's ARD it reads too; else its own)
      ard_id <- tryCatch(.fig_ard_reads(p, ids[k], makes = makes), error = function(e) character())
      if (!length(ard_id) && ids[k] %in% p$ard$analyses$output_id) ard_id <- ids[k]
      w <- .changed_since_attempt(study, ids[k], att[k, ], ard_id, now)
      state[k] <- if (length(w)) "outdated" else "error"
      why[k] <- paste(w, collapse = " ")
    } else if (is.na(ok$path[k])) {
      state[k] <- "not run"
    } else {
      # (the OK run is the latest attempt: its log)
      if (identical(att$path[k], ok$path[k])) log[k] <- att$log[k]
      info <- report_info(p, ids[k])
      prog <- file.path(root, lay[["programs_tfl"]], info$program)
      rec <- .report_setup_recorded(ok$path[k], ids[k])
      w <- c(if (.program_changed(prog, root, ok$md5[k], ok$finished[k], ok$path[k],
                                 !is.na(rec) && nzchar(rec))) "program",
             if (.report_setup_changed(rec, root, now) ||
                   .files_changed_since(sourced, root, ok$path[k], ok$finished[k])) "setup",
             if (!is.na(ard_why[[k]]) && nzchar(ard_why[[k]])) ard_why[[k]])
      state[k] <- if (length(w)) "outdated" else if (is.na(ard_why[[k]])) "not known" else "ok"
      why[k] <- paste(w, collapse = " ")
    }
  }
  # (an analysis failed in the ARD of another report that this one, a figure,
  # reads: its own program ended well, as the figure's numbers are not.  Its
  # own ARD's state is the callers' to add.  "Outdated" by nothing but that
  # ARD is said as what it is too: running it again as it is mends nothing)
  other <- lapply(seq_len(n), function(k) {
    o <- if (state[k] %in% c("ok", "outdated")) setdiff(.report_ard_ids(p, ids[k], makes), ids[k])
    if (state[k] == "ok" || why[k] %in% paste0("ard:", o)) o
  })
  ard_of <- rep(NA_character_, n)
  if (length(unlist(other))) {
    of <- unique(unlist(other))
    a <- .run_ard_states(study, of)
    for (k in which(state == "ok" & vapply(other, function(o) any(a[o] %in% "not known"), NA))) {
      state[k] <- "not known"
    }
    failed <- of[a[of] %in% "error"]
    for (k in which(vapply(other, function(o) any(o %in% failed), NA))) {
      ard_of[k] <- intersect(other[[k]], failed)[1L]
      state[k] <- "error"
      why[k] <- paste0("ard:", ard_of[k])
      log[k] <- .latest_attempt(study, ard_of[k], "ard", idx)$log
    }
  }
  data.frame(output_id = ids, state = state, why = why, failed_ard = ard_of,
             finished = ok$finished, run_path = ok$path, log = log,
             stringsAsFactors = FALSE)
}
