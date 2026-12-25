# ============================================================================
#  The light review made in an R process of its own (8-7-7-1, #1203)
# ----------------------------------------------------------------------------
#  The app reviews the study again 2 s after edits pause, after a save, an
#  ARD made (R/srv_report_list.R).  In the session that took 3-4 s for a
#  study of 100-200 reports, and the next click waited for counts that no
#  edit needs.  In the app the review is made by a worker -- one R process
#  kept for the session, its packages loaded and its memos (the rules'
#  catalog, the last review, the spec's caches) kept from one review to the
#  next -- and the list keeps the last counts till the new ones come.  The
#  rows are study_review()'s own, made there as they are here.
#
#    .review_bg_on()     whether the app's reviews go to a worker
#    .review_bg_new()    a session's worker (its process started at the
#                        first study sent)
#    .review_bg_send()   a study to review (one sent and not yet taken is
#                        replaced: only the newest is reviewed)
#    .review_bg_take()   the newest rows made, once; NULL while none
#    .review_bg_stop()   the process stopped, its folder removed
#    .review_bg_main()   the worker's loop (in the process)
#
#  After a review the same process goes on with what tflspec's check would
#  stop on (tfl_check_findings()), a report at a time, when the user asks
#  for a check (4-2-1-2-1): R/check_bg.R.
# ============================================================================

# In the app (the tests' sessions review in the session, as before);
# options(tflplanner.review_background = FALSE) reviews in the session
.review_bg_on <- function() {
  isTRUE(getOption("tflplanner.review_background", shiny::isRunning()))
}

.review_bg_new <- function() {
  w <- new.env(parent = emptyenv())
  w$dir <- tempfile("tflplanner-review")
  w$n <- 0L
  w$got <- 0L
  w
}

# The process: tflplanner loaded (the one this session runs: an installed
# one, or the source folder of a development session) and the loop started
.review_bg_start <- function(w) {
  dir.create(w$dir, showWarnings = FALSE, recursive = TRUE)
  script <- file.path(w$dir, "worker.R")
  writeLines(c(
    "a <- commandArgs(TRUE)",
    "if (!identical(a[3L], \"-\")) {",
    "  suppressMessages(pkgload::load_all(a[3L], quiet = TRUE, helpers = FALSE, export_all = FALSE))",
    "} else suppressMessages(loadNamespace(\"tflplanner\"))",
    "tflplanner:::.review_bg_main(a[1L], as.integer(a[2L]))"), script)
  w$px <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("--no-init-file", "--no-environ", script, w$dir, as.character(Sys.getpid()),
      .ai_api_dev_path() %||% "-"),
    env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
    stdout = NULL, stderr = file.path(w$dir, "stderr.txt"), cleanup = TRUE)
  invisible(w)
}

.review_bg_alive <- function(w) {
  isTRUE(tryCatch(w$px$is_alive(), error = function(e) FALSE))
}

# Sent: the study as the session has it (its planner with the edits not
# saved), the language and the home, the options of the three packages and
# the study the session's programs are written for (.code_context: the
# study's copy of the company standards, its review_off among them).
# `check`: NULL, or list(first = the report shown) -- the reports checked
# after the review too.  Its number, invisibly.
.review_bg_send <- function(w, study, lang = tflplanner_language(),
                            home = tflplanner_home(), check = NULL) {
  if (!.review_bg_alive(w)) .review_bg_start(w)
  w$n <- w$n + 1L
  opts <- options()
  opts <- opts[grepl("^(tflplanner|tflspec|rtfreporter)[.]", names(opts)) &
                 !vapply(opts, is.function, NA)]
  w$job <- list(n = w$n, study = study, lang = lang, home = home, options = opts,
                check = check,
                context = list(opts = .code_context$opts, root = .code_context$root))
  # (written whole, then put in place: the worker never reads half a file)
  tmp <- file.path(w$dir, sprintf("job-%d.tmp", w$n))
  saveRDS(w$job, tmp, compress = FALSE)
  # (one that cannot be put there: no worker, so .review_bg_take() makes it)
  tryCatch(.rename_retry(tmp, file.path(w$dir, "job.rds")),
           error = function(e) {
             message("tflplanner: the study could not be sent to the review's process: ", conditionMessage(e))
             tryCatch(w$px$kill(), error = function(e) NULL)
           })
  invisible(w$n)
}

# Is a review sent and its rows not taken yet?
.review_bg_pending <- function(w) w$got < w$n

# The newest rows the worker made, taken once: list(n, path, rows, error),
# `rows` study_review()'s.  NULL while it makes them.  A worker that has
# ended (it failed to start, or was stopped) with a review still to make:
# that review made here, as before, so the rows always come.
.review_bg_take <- function(w) {
  f <- list.files(w$dir, "^res-[0-9]+[.]rds$")
  if (!length(f)) {
    if (!.review_bg_pending(w) || .review_bg_alive(w)) return(NULL)
    job <- w$job
    w$px <- NULL
    unlink(file.path(w$dir, "job.rds"))
    res <- .review_bg_job(job)
    w$got <- job$n
    return(res)
  }
  n <- as.integer(gsub("[^0-9]", "", f))
  k <- which.max(n)
  res <- .read_rds_retry(file.path(w$dir, f[k]))
  unlink(file.path(w$dir, f))
  # (rows that cannot be read are made here: they never fail to come)
  if (is.null(res) && n[k] == w$n) {
    message("tflplanner: the review's rows could not be read (", f[k], "): made in the session.")
    res <- .review_bg_job(w$job)
  }
  # (rows older than those taken last are not taken)
  if (is.null(res) || res$n <= w$got) return(NULL)
  w$got <- res$n
  res
}

.review_bg_stop <- function(w) {
  if (is.null(w)) return(invisible())
  if (.review_bg_alive(w)) tryCatch(w$px$kill(), error = function(e) NULL)
  w$px <- NULL
  unlink(w$dir, recursive = TRUE)
  invisible()
}

# One review: study_review() as the app makes its light one, in the
# options and the study context it was sent with
.review_bg_job <- function(job) .review_bg_in(job, {
  r <- tryCatch(study_review(job$study, data = "cached", ard = TRUE, home = job$home,
                             lang = job$lang),
                error = function(e) e)
  out <- list(n = job$n, path = job$study$path)
  if (inherits(r, "error")) out$error <- conditionMessage(r) else out$rows <- r
  out
})

# `expr` in the options and the study context a study was sent with
.review_bg_in <- function(job, expr) {
  old <- options(job$options)
  ctx <- list(opts = .code_context$opts, root = .code_context$root)
  on.exit({
    options(old)
    .code_context$opts <- ctx$opts
    .code_context$root <- ctx$root
  }, add = TRUE)
  if (!is.null(job$context)) {
    .code_context$opts <- job$context$opts
    .code_context$root <- job$context$root
  }
  expr
}

# The worker's loop: the newest study sent is taken (job.rds, renamed so a
# new one can come meanwhile), reviewed and its rows written (res-<n>.rds,
# written whole, then put in place).  It ends when its folder is removed or
# the app's R has ended.
.review_bg_main <- function(dir, parent, wait = 0.1) {
  job <- file.path(dir, "job.rds")
  run <- file.path(dir, "run.rds")
  idle <- 0L
  kept <- new.env(parent = emptyenv())
  repeat {
    if (file.exists(job) && isTRUE(file.rename(job, run))) {
      inp <- .read_rds_retry(run)
      unlink(run)
      # (a study that cannot be read, or rows that cannot be put there: the
      # worker ends, and .review_bg_take() makes them)
      if (is.null(inp)) stop("the study sent could not be read")
      res <- .review_bg_job(inp)
      tmp <- file.path(dir, sprintf("res-%d.tmp", inp$n))
      saveRDS(res, tmp, compress = FALSE)
      .rename_retry(tmp, file.path(dir, sprintf("res-%d.rds", inp$n)))
      if (!is.null(inp$check)) {
        .check_bg_run(inp, kept, made = attr(res$rows, "facts_made"),
                      give = function(x) .check_bg_put(dir, x),
                      stop_now = function() file.exists(job) || !dir.exists(dir))
      }
      idle <- 0L
      next
    }
    Sys.sleep(wait)
    idle <- idle + 1L
    if (idle %% 20L == 0L && (!dir.exists(dir) || !.review_bg_parent_alive(parent))) break
  }
  invisible()
}

.review_bg_parent_alive <- function(pid) {
  if (is.na(pid)) return(TRUE)
  isTRUE(tryCatch(ps::ps_is_running(ps::ps_handle(pid)), error = function(e) FALSE))
}
