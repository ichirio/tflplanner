# study_status() and run_study(): what each report has produced.
# Split from R/study.R by section; no code changed.

#' What each report of a study has produced
#'
#' One row per report: its program (`missing`; `current`, `todo` or
#' `generated` -- untouched since tflplanner wrote it, `generated` meaning
#' the next save rewrites it; or `edited` by hand), whether its ARD and RTF exist
#' and when they were made, and a `status`:
#'
#' * `no program` -- save the study to write it
#' * `unsaved` -- the definition changed since the program was written;
#'   save the study
#' * `todo` -- the report is not defined yet: a table or a figure with no analyses
#' * `not run` -- no official run has made the report without error
#' * `error` -- the latest official run of the report failed, and later than
#'   its last good run, if any (`log` is that run's log)
#' * `outdated` -- the report's program (its md5 is not the one the run
#'   ran), or a file it sources (the figure setup, say), changed after the
#'   run; or the report was made with another `programs/study_setup.R` than
#'   the one there now (its program records it in
#'   `output/tfl/report_status.csv` of the run); or -- a figure
#'   printing the numbers of an ARD (its own, or a table's) -- that ARD's
#'   definition is not the one it was made from, or that ARD is not made
#'   from its definition now; or the report's analyses changed since the
#'   run that made its ARD.  A change to the definition reaches the reports
#'   it is about and no others.  A change of the data marks no report: a run
#'   is the result of the data and the definition of its time, and its
#'   folder is never touched.
#' * `not known` -- a later run than the one that made the report (or its
#'   ARD's record) cannot be read
#' * `ok`
#'
#' The report's result is the one of the latest official run that made it
#' without error (`runs/`): `rtf` is when that run ended
#' and `rtf_path` the report's file in its batch folder (`NA` when no run
#' made it).  The working RTFs of previews and hand runs (`output/tfl/`) are
#' not read here.
#'
#' `why` says what made a report `outdated`: `program` (its program or a
#' file it sources is not the run's), `setup` (the study setup changed), or
#' `ard:<id>` (the ARD of `<id>` changed, or is to be made again).
#'
#' @param study An `rtfstudy`.
#' @return A data frame.  `error` is what the failed run of a report with
#'   the status `error` said first, or why no program can be written from its
#'   definition (`program_state` is then `unwritten`).  `preview_error` is `TRUE` for a report whose last
#'   preview failed (the log in `logs/preview/` is newer than the working RTF):
#'   a design aid's fact, apart from `status`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: the sample study and its data)
#' s <- create_sample_study(run = FALSE)
#' # nothing is saved or run yet
#' head(study_status(s)[, c("output_id", "status")])
#' }
#' options(old)
#' @export
study_status <- function(study) {
  # (another study than the open one: the open one's context kept, #680)
  .with_study_context(study$path, .study_status(study))
}

.study_status <- function(study) {
  p <- study$planner
  root <- study$path
  lay <- study_layout()
  ids <- output_ids(p)
  # the latest official run of each report (one reader with the report
  # list's lighter state); the program's own state from its file
  run <- .report_run_state(study, ids)
  # (a table's program holds nothing of its analyses: its ARD's state says
  # whether they changed since the run, as the report list reads it)
  ard <- unname(.run_ard_states(study, ids))
  run$state[run$state %in% "ok" & ard %in% "not known"] <- "not known"
  k <- run$state %in% "ok" & ard %in% c("outdated", "error")
  run$state[k] <- ard[k]
  run$why[k] <- paste0("ard:", ids[k])
  # (its ARD's run failed: that run's log, not the report's own good one)
  k <- run$state %in% "error" & k
  if (any(k)) run$log[k] <- .latest_attempt(study, ids[k], "ard")$log
  # (what a failed run said first, as its run.csv has it)
  said <- rep(NA_character_, length(ids))
  bad <- run$state %in% "error"
  if (any(bad)) said[bad] <- .latest_attempt(study, ids[bad])$note
  if (any(k)) said[k] <- .latest_attempt(study, ids[k], "ard")$note
  a <- which(!is.na(run$failed_ard) & bad)
  if (length(a)) said[a] <- .latest_attempt(study, run$failed_ard[a], "ard")$note
  prev <- .preview_failed(study, ids)
  rows <- .code_hash_pass(lapply(seq_along(ids), function(k) {
    id <- ids[k]
    info <- report_info(p, id)
    prog <- file.path(root, lay[["programs_tfl"]], info$program)
    pstate <- .program_state(p, id, prog)
    # (the log shown: the failed run's; else the latest of what the last
    # preview printed and the OK run's -- a run after a preview is shown,
    # #1186)
    plog <- file.path(root, lay[["logs_preview"]], sub("\\.[Rr]$", ".log", info$program))
    if (pstate == "unwritten") said[k] <- conditionMessage(attr(pstate, "why"))
    status <- if (pstate == "missing") "no program" else if (pstate == "unwritten") "error" else
      # (one that a run has made, or whose run does not read, says its run's)
      if (run$state[k] %in% c("not run", "error") &&
            (pstate == "todo" || pstate == "generated" && .report_undefined(p, id, info$type))) "todo" else
      if (pstate == "generated") "unsaved" else
        switch(run$state[k], `not run` = "not run", error = "error",
               outdated = "outdated", ok = "ok", "not known")
    why <- if (status == "outdated") run$why[k] else ""
    t_run <- run$finished[k]
    fmt <- function(t) if (is.na(t)) NA_character_ else
      format(t, "%Y-%m-%d %H:%M")
    data.frame(output_id = id, type = info$type, program = info$program,
               program_state = as.vector(pstate),
               rtf = fmt(t_run), status = status,
               why = why, error = if (status == "error" && nzchar(said[k] %||% "")) said[k] else NA_character_,
               log = if (identical(run$state[k], "error")) run$log[k] else
                 .latest_log(plog, run$log[k]),
               rtf_path = if (is.na(run$run_path[k])) NA_character_ else
                 file.path(run$run_path[k], info$file),
               preview_error = prev[k], stringsAsFactors = FALSE)
  }))
  # (.code_hash_pass() writes the checksums the pass worked out, kept for
  # the next session: without it a session that opens the study and saves
  # nothing makes every report's program again -- seconds a report)
  out <- do.call(rbind, c(list(data.frame(
    output_id = character(), type = character(), program = character(),
    program_state = character(), rtf = character(),
    status = character(), why = character(), error = character(), log = character(),
    rtf_path = character(), preview_error = logical())),
    rows))
  rownames(out) <- NULL
  out
}

#' Preview a study's reports
#'
#' Runs report programs on their own (a preview), from the study folder --
#' every report or the ones named -- each in its own `Rscript` process.
#' They write the working RTFs (output/tfl/); what each printed is kept in
#' `logs/preview/` until the next preview, and no log of record is made.
#' A table's rows of the study ARD, and those a figure prints numbers of,
#' are made first when they are not made from the definition as it is now
#' ([update_study_ard()]); where that stops with an error, the reports that
#' print them are not made, and a message says so with the error.  The
#' official run is [run_batch()].
#'
#' A program that is not made from the SPEC as it is on file (a definition
#' file changed outside tflplanner and taken in by [open_study()], say) is
#' written again first, and named in a message; no other file of the study is
#' changed, and when it cannot be written nothing is run.  A program edited by
#' hand runs as it is while the SPEC has not changed for it, and the message
#' says so; else it is written again too, the edited one kept in
#' `programs/.edited/`.  When it cannot be told whether the SPEC changed, that
#' report is not run, and the message says so.
#'
#' @param study An `rtfstudy` (saved: the programs run from disk).
#' @param output_id Reports to run; `NULL` runs all.
#' @param wait `FALSE` returns the running [processx::process] at once.
#' @return With `wait = TRUE`, [study_status()] after the run; otherwise
#'   the process.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (needs the sample data and rtfreporter; each report runs in its own R process)
#' s <- create_sample_study(run = FALSE)
#' id <- s$planner$outputs$output_id[1]  # one report
#' run_study(s, id)[1, c("output_id", "status")]
#' study_status(s)[1, c("output_id", "status")]
#' }
#' options(old)
#' @export
run_study <- function(study, output_id = NULL, wait = TRUE) {
  p <- study$planner
  ids <- output_id %||% output_ids(p)
  # a figure printing an ARD's numbers: that ARD first, when it is not made
  # from its definition now (as the official run does, #293); a table's own
  # likewise -- the builder's preview makes its ARD apart and leaves the
  # study ARD as it is (#428), so a table run reads its rows made here
  # (the figure's: what the official run reads, run_batch()'s one decision,
  # a figure whose analyses come from its template too, #1368)
  need <- unique(unlist(lapply(ids, function(id)
    tryCatch(.fig_ard_reads(p, id), error = function(e) character()))))
  need <- unique(c(need, ids[vapply(ids, function(id)
    identical(report_info(p, id)$type, "table") && .ard_from_definition(p, id), NA)]))
  # the programs made from the SPEC as it is on file, never from the one before
  if (is.null(study$ard_problem)) {
    step <- .programs_in_step(study, unique(c(ids, need)))
    study$ard_problem <- step$problem
    ids <- setdiff(ids, step$stopped)
    need <- setdiff(need, step$stopped)
  }
  # a package a report needs, not installed: said before anything runs (#682),
  # from the programs just written, which are what runs
  .need_report_pkgs(p, ids, study = study)
  if (length(need)) {
    st <- tryCatch(ard_status(study), error = function(e) NULL)
    failed <- list()
    for (tb in need) {
      # (or from data or packages that are others now: R/ard_fresh.R)
      ok <- identical(st$state[match(tb, st$output_id)], "built") &&
        isTRUE(tryCatch(.work_ard_same(study, tb), error = function(e) FALSE))
      made <- if (!ok) .update_study_ard(study, tb)
      if (!ok && !isTRUE(made$ok)) failed[[tb]] <- made$error %||% ""
    }
    # (an ARD that could not be made again is the one of the definition
    # before: no report is made from it, as in the official run)
    ids <- .without_failed_ards(study, ids, failed)
  }
  progs <- vapply(ids, function(id) report_info(p, id)$program, "")
  lay <- study_layout()
  # a small runner: each program in its own Rscript, what it prints kept
  # in logs/preview/ (overwritten each time)
  f <- tempfile("preview", fileext = ".R")
  writeLines(c(
    paste0("progs <- c(", paste(encodeString(progs, quote = "\""),
                                collapse = ", "), ")"),
    paste0("dir.create(", encodeString(lay[["logs_preview"]], quote = "\""),
           ", recursive = TRUE, showWarnings = FALSE)"),
    "bad <- 0L",
    "for (p in progs) {",
    paste0("  log <- file.path(", encodeString(lay[["logs_preview"]], quote = "\""),
           ", sub(\"[.][Rr]$\", \".log\", p))"),
    paste0("  rc <- system2(file.path(R.home(\"bin\"), \"Rscript\"), c(\"--no-init-file\", \"--no-environ\", shQuote(file.path(",
           encodeString(lay[["programs_tfl"]], quote = "\""), ", p))),"),
    "                stdout = log, stderr = log)",
    "  cat(if (identical(rc, 0L)) \"OK   \" else \"ERROR\", p, \"\\n\")",
    "  if (!identical(rc, 0L)) bad <- bad + 1L",
    "}",
    "quit(status = if (bad) 1L else 0L)"), f)
  px <- processx::process$new(file.path(R.home("bin"), "Rscript"), c("--no-init-file", "--no-environ", f),
                              wd = study$path, env = .child_r_env(site_libs = TRUE), stdout = NULL,
                              stderr = NULL, cleanup = TRUE)
  if (!wait) return(px)
  px$wait()
  study_status(study)
}

# Of `ids`, those that print no ARD of `failed` (its error, by the ARD's
# report): the others are not run -- a message names them, and their preview
# log says why (.preview_failed() reads it)
.without_failed_ards <- function(study, ids, failed) {
  if (!length(failed)) return(ids)
  lay <- study_layout()
  bad <- vapply(ids, function(id) intersect(.report_ard_ids(study$planner, id), names(failed))[1L], "")
  for (k in which(!is.na(bad))) {
    said <- sprintf("%s was not made: its analysis (ARD)%s stopped with an error.", ids[k],
                    if (identical(bad[[k]], ids[k])) "" else paste(" of", bad[[k]]))
    message(said, "\n", failed[[bad[[k]]]])
    log <- file.path(study$path, lay[["logs_preview"]],
                     sub("[.][Rr]$", ".log", report_info(study$planner, ids[k])$program))
    dir.create(dirname(log), recursive = TRUE, showWarnings = FALSE)
    .write_lf(c(said, failed[[bad[[k]]]], "Execution halted"), log)
  }
  ids[is.na(bad)]
}

# The newer of a report's logs that exist (the last preview's, the OK
# run's): NA when there is none
.latest_log <- function(...) {
  f <- c(...)
  f <- f[!is.na(f) & file.exists(f)]
  if (!length(f)) return(NA_character_)
  f[which.max(vapply(f, function(x) as.numeric(.mtime(x)), 0))]
}
