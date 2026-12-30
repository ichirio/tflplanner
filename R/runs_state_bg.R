# ============================================================================
#  The Runs tab's program states worked out in the background (#1204)
# ----------------------------------------------------------------------------
#  A report's program state (current, edited, unsaved: study_status()) is
#  told by the checksum of the program its definition writes now.  The
#  checksums are kept in the home (R/program_hashes.R, #1168), by the
#  packages' builds among the rest: the first open of a study after an
#  install made every report's program again, in the session -- 133-144 s
#  on Windows for a large study.  When the record does not vouch for the
#  study's reports, an R process of its own works them out and writes the
#  record (8-7-7, 2); only what reads the states -- the Runs tab's list
#  and log -- waits for it, saying so, and reads them from the record then.
#  The process leaves its mark in the record: "every program worked out, with
#  these builds, series and options".  With that mark none is started (what
#  was edited since is worked out by the Runs tab, as after any edit).
#
#    .runs_state_warm()      is that mark there?
#    .runs_state_saved()     are the first reports' states told without it?
#    .runs_state_bg_start()  started for an opened study without it
#    .runs_state_bg_main()   what the process does
#    .runs_state_bg_running() is one working for the study now?
# ============================================================================

.runs_state_bg <- new.env(parent = emptyenv())

# How long the process may work, in seconds: past it, it hangs and is ended.
# (37 reports' programs all made: 36 s on a busy Linux server; the same in a
# session on Windows took 133 to 144 s before the record was kept)
.runs_state_limit <- 600

# Were the states of the study whose programs are written now worked out with
# what makes programs today (.code_hash_env())?  No program is made to tell
.runs_state_mark <- "every program"
.runs_state_warm <- function() !is.null(.code_hash_get(.runs_state_mark, .code_hash_key("mark", "", NULL)))

# Are the first reports' states told at once?  Their saved programs name the
# definition there is now, or their checksums are in the record (this session
# saved them).  Asked by the Runs tab only -- the whole definition is checked
# for it, a second and more
.runs_state_saved <- function(p, root, n = 3L) {
  ids <- utils::head(p$outputs$output_id[!is.na(p$outputs$output_id)], n)
  # safe: not told is not saved: the states are then worked out
  tryCatch(all(vapply(ids, function(id) {
    .program_banner_current(p, id, root) ||
      !is.null(.code_hash_get(id, .code_hash_key("report", id, .program_key(p, id))))
  }, NA)), error = function(e) FALSE)
}

# Started for an opened study whose record is cold: the process works out
# its states (study_status() of the study as given: the record written).  One at a
# time a study.  Never an error: the states are then worked out in the
# session, as before.  The process, invisibly; NULL when none was started.
.runs_state_bg_start <- function(s) {
  if (is.null(s) || is.null(s$path) || !dir.exists(s$path)) return(invisible(NULL))
  tryCatch({
    k <- normalizePath(s$path, winslash = "/", mustWork = FALSE)
    if (isTRUE(.runs_state_bg_running(k))) return(invisible(NULL))
    tmp <- tempfile("runs-state-bg")
    dir.create(tmp)
    # (the same options, libraries and locale: the record's key is the same
    # there.  A session's locale may be another than its environment says: a
    # profile or a test sets it, and that R reads neither)
    opts <- options()
    opts <- opts[grepl("^(tflplanner|tflspec|rtfreporter)[.]", names(opts)) &
                   !vapply(opts, is.function, NA)]
    # (the study as the session has it -- its planner adjusted on open --
    # not as read again: else the programs' keys differ from the session's)
    cats <- c("LC_COLLATE", "LC_CTYPE", "LC_MONETARY", "LC_TIME")
    saveRDS(list(study = s, options = opts, locale = vapply(cats, Sys.getlocale, "")), file.path(tmp, "in.rds"))
    writeLines(c(
      "inp <- readRDS(commandArgs(TRUE)[1L])",
      "options(inp$options)",
      "for (k in names(inp$locale)) if (!identical(Sys.getlocale(k), inp$locale[[k]])) Sys.setlocale(k, inp$locale[[k]])",
      "loadNamespace(\"tflplanner\")",
      "invisible(tflplanner:::.runs_state_bg_main(inp$study))"),
      file.path(tmp, "state.R"))
    px <- processx::process$new(
      file.path(R.home("bin"), "Rscript"),
      c("--no-init-file", "--no-environ", file.path(tmp, "state.R"), file.path(tmp, "in.rds")),
      wd = k, env = .child_r_env(),
      stdout = file.path(tmp, "output.txt"), stderr = "2>&1", cleanup = TRUE)
    assign(k, list(process = px, tmp = tmp, since = proc.time()[["elapsed"]]), envir = .runs_state_bg)
    invisible(px)
  }, error = function(e) invisible(NULL))
}

# In the process: the ARD programs' checksums, which the marks of the report
# list ask for (.ard_made_now()), the states, and the packages the figures' programs use, for
# their setup file (.fig_libs() records them).  What a part has worked out is
# written also when it stops (.code_hash_pass()); the other part and the mark
# come all the same: the process would stop there again at every opening.
.runs_state_bg_main <- function(s) {
  .use_study(s$path)
  # safe: what is not told here the Runs tab or the save works out itself, and
  # says what stops
  ard <- function() {
    ids <- .ard_report_ids(s$planner)
    made <- .ard_made_now(s, ids)
    .code_hash_pass(for (id in ids) made$program(id))
  }
  for (part in list(ard, function() study_status(s), function() .with_study_code(.fig_setup_libs(s$planner)))) {
    tryCatch(part(), error = function(e) message(conditionMessage(e)))
  }
  .code_hash_put(.runs_state_mark, .code_hash_key("mark", "", NULL), "")
  .code_hash_flush()
}

# Is a process working out the study's states?  One that has ended is
# taken off, and the session reads the record again (the process wrote it).
# One past its time is ended and counts as ended: the session then works out
# itself what is not in the record.
.runs_state_bg_running <- function(path) {
  if (is.null(path)) return(FALSE)
  k <- normalizePath(path, winslash = "/", mustWork = FALSE)
  j <- get0(k, envir = .runs_state_bg, inherits = FALSE)
  if (is.null(j)) return(FALSE)
  if (isTRUE(tryCatch(j$process$is_alive(), error = function(e) FALSE))) {
    if (proc.time()[["elapsed"]] - j$since < .runs_state_limit) return(TRUE)
    j$process$kill()
  }
  rm(list = k, envir = .runs_state_bg)
  unlink(j$tmp, recursive = TRUE)
  # (the record the process wrote taken in, this session's own kept: not
  # written over by this session's)
  .code_hash_take_file()
  FALSE
}
