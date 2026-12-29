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
#  Whether it vouches is looked at behind the study's list, a report at a time
#  (that look makes three reports' definitions), or by the Runs tab opened
#  before that.
#
#    .runs_state_known()     does the record vouch for a report?
#    .runs_state_bg_start()  started for a study whose record is cold
#    .runs_state_bg_main()   what the process does
#    .runs_state_bg_running() is one working for the study now?
# ============================================================================

.runs_state_bg <- new.env(parent = emptyenv())

# Does the record vouch for a few of the study's reports?  (A cold record
# misses them all: the install's builds are new, or the study never had its
# states worked out here.)  FALSE when it cannot tell.
.runs_state_warm <- function(p) all(vapply(.runs_state_ids(p), function(id) .runs_state_known(p, id), NA))
.runs_state_ids <- function(p, n = 3L) utils::head(p$outputs$output_id[!is.na(p$outputs$output_id)], n)
.runs_state_known <- function(p, id) {
  # (a program whose banner names this definition needs no record)
  root <- .code_context$root %||% p$spec$study$dir
  # safe: FALSE for "cannot tell": the states are worked out then
  tryCatch(.program_banner_current(p, id, root) ||
             !is.null(.code_hash_get(id, .code_hash_key("report", id, .program_key(p, id)))),
           error = function(e) FALSE)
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
    assign(k, list(process = px, tmp = tmp), envir = .runs_state_bg)
    invisible(px)
  }, error = function(e) invisible(NULL))
}

# In the process: the states, and the packages the figures' programs use, for
# their setup file (.fig_libs() records them)
.runs_state_bg_main <- function(s) {
  study_status(s)
  .with_study_code(.fig_setup_libs(s$planner))
}

# Is a process working out the study's states?  One that has ended is
# taken off, and the session reads the record again (the process wrote it).
.runs_state_bg_running <- function(path) {
  if (is.null(path)) return(FALSE)
  k <- normalizePath(path, winslash = "/", mustWork = FALSE)
  j <- get0(k, envir = .runs_state_bg, inherits = FALSE)
  if (is.null(j)) return(FALSE)
  if (isTRUE(tryCatch(j$process$is_alive(), error = function(e) FALSE))) return(TRUE)
  rm(list = k, envir = .runs_state_bg)
  unlink(j$tmp, recursive = TRUE)
  # (the record the process wrote taken in, this session's own kept: not
  # written over by this session's)
  .code_hash_take_file()
  FALSE
}
