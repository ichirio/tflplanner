#  A send to the AI's API that goes on by itself (spec 6-6-1-16 to
#  6-6-1-18): tfl_ai_api_start() starts tfl_ai_api_run() in its own R
#  process, detached like an official run (run_batch(), live_runs.R), so it
#  goes on when the app closes.  One send is one job: its log folder,
#  ai/api/logs/<YYYYmmdd-HHMMSS>/, holds job.json, its state, written by the
#  job's process at each request and at the end (beside the file, then
#  renamed: never half written), so an app opened later reads where it is.
#  A study has one job going on at a time (6-6-1-16-3), recorded in the
#  home as live_runs/<study_id>.ai_api.dcf.
#
#  The key: the job's process reads it itself, from the OS keyring or its
#  environment (the app's, as it is), as tfl_ai_api_run() does.  It is never
#  on the command line, in job.json or in the log.

.ai_api_job_file <- "job.json"
.ai_api_done_status <- c("ok", "warning", "could_not_fix")
.ai_api_job_counts <- c("ok", "warning", "could_not_fix", "stopped")

# The study's id (study.yml), else the folder's name
.ai_api_study_id <- function(study_dir) {
  st <- tryCatch(yaml::read_yaml(file.path(study_dir, "study.yml")), error = function(e) NULL)
  id <- if (is.list(st)) st$study_id %||% st$meta$study_id
  if (is.character(id) && length(id) == 1L && nzchar(id)) id else basename(normalizePath(study_dir, mustWork = FALSE))
}

.ai_api_job_read <- function(log) {
  f <- file.path(log, .ai_api_job_file)
  if (!file.exists(f)) return(NULL)
  tryCatch(jsonlite::read_json(f, simplifyVector = TRUE), error = function(e) NULL)
}

# job.json written beside, then renamed over the old one
.ai_api_job_write <- function(log, st) {
  f <- file.path(log, .ai_api_job_file)
  tmp <- tempfile("job", tmpdir = log, fileext = ".tmp")
  writeLines(enc2utf8(as.character(jsonlite::toJSON(st, auto_unbox = TRUE, null = "null", na = "null",
                                                    pretty = TRUE, digits = NA))), tmp, useBytes = TRUE)
  if (!file.rename(tmp, f)) {
    file.copy(tmp, f, overwrite = TRUE)
    unlink(tmp)
  }
  invisible(f)
}

# A job's state from the request statuses so far (`status`: NA not sent)
.ai_api_job_fill <- function(st, status, questions = 0L, cost = 0, current = NA_character_) {
  st$status <- as.list(stats::setNames(as.character(status), st$requests))
  # (finished only: "5 / 5" with two broken off would read as if all were done)
  st$n <- sum(status %in% .ai_api_done_status)
  st$counts <- as.list(stats::setNames(vapply(.ai_api_job_counts, function(s) sum(status %in% s), 0L),
                                       .ai_api_job_counts))
  st$questions <- as.integer(questions)
  st$cost_usd <- round(cost, 6)
  st$current <- current
  st
}

# Why requests of a job stopped, for the screen (6-6-1-13-1, 6-6-1-18): the
# first stopped request's reason as the run wrote it (gated and with no
# key's value, as in the error file), and its kind (6-6-1-13-1: the AWS
# keys' expiry; a key refused, a model not found, a proxy's page).  NULL when no request stopped with a reason.
.ai_api_job_why <- function(out) {
  r <- as.character(out$reason %||% character())
  r <- r[out$status %in% "stopped" & !is.na(r) & nzchar(r)]
  if (!length(r)) return(NULL)
  # (6-6-1-17-5: stopped after 24 hours of waiting, for the network or for keys)
  kind <- function(x) {
    has <- function(s) grepl(s, x, fixed = TRUE)
    if (has("after 24 hours of waiting")) {
      if (has("new AWS keys")) "waited_keys" else "waited_network"
    } else if (has("the AWS keys have expired")) {
      "expired"
    } else if (has("; the reply is a web page") || has("stopped at: a reply that is not the service's")) {
      "not_service"
    } else if (has("stopped at: auth refused")) {
      "auth"
    } else if (has("stopped at: model not found")) {
      "model"
    } else if (has("stopped at: the service busy")) {
      "busy"
    } else if (has(.ai_api_check_broke)) {
      "check"
    } else {
      "other"
    }
  }
  # (the first the screen has words for, else the first; what ended the
  # whole send goes before a check that broke off or a busy service, which
  # stop their request only)
  k <- vapply(r, kind, "", USE.NAMES = FALSE)
  i <- c(which(!k %in% c("other", "check", "busy")), which(k %in% c("check", "busy")), 1L)[1L]
  list(kind = k[i], text = r[i])
}

# The cost so far: run.csv, a row a round (a reply billed is there,
# whatever happened after)
.ai_api_job_cost <- function(log, fallback = 0) {
  f <- file.path(log, "run.csv")
  if (!file.exists(f)) return(fallback %||% 0)
  r <- tryCatch(utils::read.csv(f, colClasses = "character"), error = function(e) NULL)
  if (is.null(r) || !"cost_usd" %in% names(r)) return(fallback %||% 0)
  sum(suppressWarnings(as.numeric(r$cost_usd)), na.rm = TRUE)
}

# Is the job's process still the one that started it
.ai_api_job_alive <- function(st) {
  !is.null(st$pid) && !is.null(st$created) && .run_alive(list(pid = st$pid, created = st$created))
}

#' Send the AI requests in the background, see the jobs, stop one
#'
#' `tfl_ai_api_start()` sends a study's requests to the AI's API as
#' [tfl_ai_api_run()] does, in an R process of its own that goes on when the
#' app or R is closed (spec 6-6-1-16); turning the PC off or letting it sleep
#' stops it.  One send is one job, logged in its folder
#' `ai/api/logs/<YYYYmmdd-HHMMSS>/` with `job.json`, its state.  A study has
#' one job going on at a time (6-6-1-16-3).  Before sending it shows the
#' input tokens (no cost, 6-6-5-1); the cost so far is in the job list while
#' it runs, and the total at the end (6-6-5-2, 6-6-5-3).
#' Instruction files made by another tflplanner or tflspec are made again
#' first, here, as [tfl_ai_refresh_agents()] does (the old ones in
#' `ai/.backup/<stamp>/`), and one line says so (6-2-7-4).
#' On Windows the job keeps the R session's output open until it ends, so
#' a script that reads R's output through a pipe (`Rscript ... | ...`)
#' waits for the whole send; write that output to a file instead.
#'
#' A job that has had a reply and then finds no network, or its AWS keys
#' expired, waits and looks again about every minute, and sends the round
#' again by itself, up to 24 hours (a round sent again may be billed twice, and
#' is counted; the same request timing out twice in a row stops the send); its
#' row says what it waits for and since when (6-6-1-17).  A job that has had
#' no reply yet fails at once.
#'
#' `tfl_ai_api_jobs()` lists the study's jobs, the newest first (6-6-1-18).
#' A job whose process has gone without its end written (the PC turned off,
#' the process killed) is `"stopped"`, never `"running"`.
#'
#' `tfl_ai_api_stop()` stops the job going on at once (6-6-1-7,
#' 6-6-1-16-2): its process ends, the request in hand is `"stopped"`; a
#' reply already billed stays in its log.
#'
#' @inheritParams tfl_ai_api_run
#' @param rest `TRUE`: send what the study's sends have left -- the requests
#'   not sent, stopped, or ended by an error or a time-out; a request that
#'   ended with an ERROR left is finished (send it with `requests =`) (6-6-1-17).
#'   One left stays left until a later send finishes it, also when others are
#'   sent on their own in between; one that was written anew since is not left.
#'   It is sent from the start.
#' @param answered `TRUE`: send again the requests an answer changes, as
#'   [tfl_ai_api_resend_answered()] does (6-6-6-6), as a new job.
#' @param fix One report's id (`"14.3.4.2"`): its draft, at ERROR or WARNING in
#'   the check, is mended (6-6-1-2-2).  Its request is sent with the present
#'   draft and the text [tfl_ai_collect_answers()]'s check gives; the reply may
#'   write this draft only, the one before is kept in `ai/.backup/<stamp>-<request>/`,
#'   and the request's questions and answers stay.
#' @param instruction With `fix`: your own words to the AI.  When the first
#'   reply has come they are written into `ai/decisions.md` for this report.
#' @param findings With `fix`: what is wrong, one text; `NULL`: what the check
#'   of the draft says.
#' @param dry_run With `fix`: `TRUE` sends and writes nothing and gives a list:
#'   `request`, `text` (what the check found), `tokens` (the input, estimated),
#'   `shared` (of them the shared text's) and `instruction` (the one of a
#'   mending of this report that was stopped last, else `NULL`).
#' @return `tfl_ai_api_start()`: (invisibly) a list: `job` (its id, the log
#'   folder's name), `log_dir`, `requests`, `input_tokens` (the estimate)
#'   and `process` (the [processx::process]).  `tfl_ai_api_jobs()`: a data
#'   frame, a row a job: `job`, `state` (`"running"`, `"done"`,
#'   `"cancelled"` -- stopped by the user --, `"stopped"`), `started`,
#'   `ended`, `n` (requests finished), `N`, `ok`, `warning`,
#'   `could_not_fix`, `stopped`, `questions`, `cost_usd`, `after` (the job
#'   it follows: the rest of it, or the requests its answers change),
#'   `current` (the request in hand), `log_dir`, `why` (`"waited_network"`, `"waited_keys"`: stopped after 24 hours of waiting, 6-6-1-17-5; `"expired"`: requests
#'   stopped because the AWS keys expired; `"auth"`: the key refused; `"model"`: no such model; `"not_service"`: the
#'   reply was not the service's, such as a proxy's page; `"busy"`: the service busy or failing after every try; `"check"`: the R process that checks the
#'   drafts broke off; `"other"`; else `NA`) and `reason`
#'   (that stopped request's reason), `waiting` (`"network"` or `"keys"`
#'   while the job waits, 6-6-1-17; else `NA`), `waiting_since` and `resent`
#'   (rounds sent again after a wait), `fix` (the report a job was started to
#'   mend; else `NA`).  `tfl_ai_api_stop()`:
#'   (invisibly) `TRUE` when a job was stopped.
#' @seealso [tfl_ai_api_run()], [tfl_ai_api_questions()].
#' @examples
#' \dontrun{
#' # sends the requests (with your key; it costs)
#' tfl_ai_api_start("study")
#' tfl_ai_api_jobs("study")
#' tfl_ai_api_stop("study")
#' tfl_ai_api_start("study", rest = TRUE)
#' tfl_ai_api_start("study", fix = "14.3.4.2", instruction = "The columns: Low, Normal, High.")
#' }
#' @export
tfl_ai_api_start <- function(study_dir, requests = NULL, connection = NULL, effort = NULL, rest = FALSE,
                             answered = FALSE, max_tokens = 16000L, fix = NULL, instruction = NULL, findings = NULL, dry_run = FALSE,
                             unread_ok = NULL) {
  old <- .ai_unread_agreed(unread_ok)
  on.exit(options(old), add = TRUE)
  study_dir <- normalizePath(study_dir, winslash = "/", mustWork = TRUE)
  id <- .ai_api_study_id(study_dir)
  if (is.null(fix) && (!is.null(instruction) || !is.null(findings) || isTRUE(dry_run))) {
    .ai_api_stop("`instruction`, `findings` and `dry_run` go with `fix`, the report to mend.")
  }
  if (!is.null(fix) && (!is.null(requests) || isTRUE(rest) || isTRUE(answered))) {
    .ai_api_stop("`fix` sends the request of the report to mend: not with `requests`, `rest` or `answered`.")
  }
  live <- if (!isTRUE(dry_run)) .live_run(id, kind = "ai_api")
  if (!is.null(live)) {
    .ai_api_stop("An AI send of ", id, " is going on (started ", live$started,
                 "): wait until it has finished, or stop it (tfl_ai_api_stop()).")
  }
  effort <- effort %||% "medium"
  if (!is.character(effort) || length(effort) != 1L || !effort %in% .ai_api_efforts) {
    .ai_api_stop("`effort` is one of ", paste0("\"", .ai_api_efforts, "\"", collapse = ", "), ".")
  }
  conn <- if (is.null(connection)) tfl_ai_api_study_connection(study_dir) else .ai_api_connection_get(connection)
  # 6-6-1-2-2: what would go, nothing sent and nothing written
  if (isTRUE(dry_run)) {
    fx <- .ai_api_fix(study_dir, fix, instruction, findings)
    type <- { r <- tfl_ai_requests(study_dir); r$type[match(fx$request, r$request)] }
    est <- .ai_api_ask_estimate(conn, .ai_api_first(study_dir, conn, .ai_api_system(study_dir, type), fx$request,
                                                    effort, as.integer(max_tokens), fx))
    return(list(request = fx$request, text = fx$text, tokens = est$tokens, shared = est$shared,
                instruction = .ai_api_fix_said(study_dir, fix)))
  }
  if (identical(.ai_api_secret(conn)$where, "none")) .ai_api_fail_no_key(conn)
  # 6-6-4-3-1: what is sent, said before the send
  message(.ai_sends_api)
  all_req <- tfl_ai_requests(study_dir)
  if (!nrow(all_req)) .ai_api_stop("The study has no AI requests: prepare it first (tfl_ai_prepare()).")
  last <- tfl_ai_api_jobs(study_dir)
  .ai_api_passed_back(study_dir)
  after <- NA_character_
  if (isTRUE(rest) || isTRUE(answered)) {
    if (!nrow(last)) .ai_api_stop("The study has no AI send before this one.")
    after <- last$job[1L]
    requests <- if (isTRUE(rest)) .ai_api_left(study_dir, last) else .ai_api_answered(study_dir)$send
    if (!length(requests)) {
      message(if (isTRUE(rest)) "Nothing left to send: every request sent has its answer." else
        "No request to send again.")
      return(invisible(NULL))
    }
  }
  # 6-6-1-2-2: a draft to mend
  fx <- if (!is.null(fix)) .ai_api_fix(study_dir, fix, instruction, findings)
  if (!is.null(fx)) {
    requests <- fx$request
    if (nrow(last)) after <- last$job[1L]
  }
  if (is.null(requests)) requests <- all_req$request
  bad <- setdiff(requests, all_req$request)
  if (length(bad)) {
    .ai_api_stop("No request ", paste(sQuote(bad, FALSE), collapse = ", "), "; the requests are ",
                 paste(all_req$request, collapse = ", "), ".")
  }
  # 6-2-7-4: instruction files of another version made again here, in the
  # calling session, before the bodies are made and the job starts (never
  # in the job)
  .ai_kit_remake(study_dir)
  .ai_summary_renew(study_dir, "tfl_ai_api_start()", .ai_api_stop, look = TRUE)
  # 6-6-5-1: the input before sending (an estimate, nothing sent), no cost
  q <- all_req[match(requests, all_req$request), , drop = FALSE]
  docs <- .ai_api_docs(study_dir)
  .ai_api_docs_say(docs)
  bodies <- .ai_api_first_bodies(study_dir, conn, q, effort, as.integer(max_tokens), docs, fx)
  # (said here, before a job starts; every round is looked at again as it goes)
  .ai_send_gate(study_dir, bodies)
  est <- .ai_api_estimate(conn, bodies)
  # 6-6-1-16-4
  message("The send goes on when the app or R is closed; turning the PC off or letting it sleep stops it.")
  log <- .ai_api_log_dir(study_dir)
  saveRDS(list(study_dir = study_dir, requests = requests, connection = conn$name, effort = effort,
               max_tokens = as.integer(max_tokens), fix = fx, options = .ai_api_spawn_options(), dev = .ai_api_dev_path()),
          file.path(log, "job-in.rds"))
  st <- .ai_api_job_fill(list(job = basename(log), study_id = id, state = "running",
                              started = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), ended = NA_character_,
                              N = length(requests), requests = requests, after = after,
                              connection = conn$name, input_tokens = sum(est$tokens),
                              fix = fx[c("id", "instruction")],
                              # (a request written anew since is no rest of this job)
                              request_md5 = as.list(.ai_api_request_md5(study_dir, q))),
                         rep(NA_character_, length(requests)))
  .ai_api_job_write(log, st)
  # (the process writes its pid in job.json: one that never started, or
  # died, is "stopped" in the list)
  px <- .ai_api_job_spawn(log, study_dir)
  # (said before this send: no more)
  .ai_summary_note(study_dir, NULL)
  tryCatch(.record_run(px, list(meta = list(study_id = id), path = study_dir), basename(log), kind = "ai_api"),
           error = function(e) NULL)
  # (its end is told once, whenever the app sees it: ai_job_notice.R)
  tryCatch(.ai_untold_put(id, study_dir, basename(log)), error = function(e) NULL)
  message(sprintf("Sending %d request%s in the background (job %s). Logs: %s", length(requests),
                  if (length(requests) == 1L) "" else "s", basename(log), log))
  invisible(list(job = basename(log), log_dir = log, requests = requests, input_tokens = sum(est$tokens),
                 process = px))
}

# The job's process (.ai_api_spawn()): its files are in its log folder
.ai_api_job_spawn <- function(log, study_dir) {
  .ai_api_spawn(log, "job", ".ai_api_job_main", study_dir)
}

# An R process that sends: Rscript reading neither .Rprofile nor .Renviron,
# this R's library paths, the environment as it is (the key is read there,
# not passed); detached (cleanup = FALSE).  `dir` has <name>-in.rds (its
# `options`, `dev`) and gets <name>.R and <name>-output.txt; `main` is
# called with `dir`
.ai_api_spawn <- function(dir, name, main, study_dir) {
  script <- c(
    "dir <- commandArgs(TRUE)[1L]",
    sprintf("inp <- readRDS(file.path(dir, \"%s-in.rds\"))", name),
    "options(inp$options)",
    "if (!is.null(inp$dev)) {",
    "  suppressMessages(pkgload::load_all(inp$dev, quiet = TRUE, helpers = FALSE, export_all = FALSE))",
    "} else invisible(loadNamespace(\"tflplanner\"))",
    sprintf("invisible(tflplanner:::%s(dir))", main))
  f <- file.path(dir, paste0(name, ".R"))
  writeLines(script, f)
  processx::process$new(
    file.path(R.home("bin"), "Rscript"), c("--no-init-file", "--no-environ", f, dir),
    wd = study_dir,
    env = .child_r_env(unique(c(.ai_api_own_lib(), .libPaths()))),
    stdout = file.path(dir, paste0(name, "-output.txt")), stderr = "2>&1", cleanup = FALSE)
}

# The options a sending process takes over: tflplanner's, functions aside
.ai_api_spawn_options <- function() {
  o <- options()
  o[startsWith(names(o), "tflplanner.") & !vapply(o, is.function, NA)]
}

# In the job's process: tfl_ai_api_run(), job.json written at each request
# and at the end
.ai_api_job_main <- function(log) {
  inp <- readRDS(file.path(log, "job-in.rds"))
  st0 <- .ai_api_job_read(log)
  st0$pid <- Sys.getpid()
  st0$created <- format(.proc_created(st0$pid), digits = 15)
  .ai_api_job_write(log, st0)
  put <- function(status, questions, cost, current = NA_character_, ...) {
    st <- .ai_api_job_read(log) %||% st0
    st <- .ai_api_job_fill(st, status, questions, cost, current)
    extra <- list(...)
    st[names(extra)] <- extra
    .ai_api_job_write(log, st)
  }
  # (waiting for the network or new keys: `w` the kind and since when, NULL when it is over)
  on_wait <- function(w, resent) {
    st <- .ai_api_job_read(log) %||% st0
    st["waiting"] <- list(w)
    st$resent <- as.integer(resent)
    .ai_api_job_write(log, st)
  }
  old <- options(tflplanner.ai_api_job = list(log_dir = log, fix = inp$fix, on_wait = on_wait, on_request = function(i, out, runs) {
    put(out$status, sum(out$n_questions), runs$total %||% 0,
        if (i <= nrow(out)) out$request[i] else NA_character_, why = .ai_api_job_why(out))
  }))
  on.exit(options(old), add = TRUE)
  res <- tryCatch(tfl_ai_api_run(inp$study_dir, requests = inp$requests, connection = inp$connection,
                                 effort = inp$effort, max_tokens = inp$max_tokens),
                  error = function(e) e)
  end <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  if (inherits(res, "error")) {
    # (job.json is under ai/: no subject, 6-6-4-3-2)
    gate <- .ai_gate(inp$study_dir)
    message("The send stopped: ", gate(conditionMessage(res)))
    st <- .ai_api_job_read(log) %||% st0
    status <- unlist(st$status %||% list(), use.names = FALSE)
    if (length(status) != length(inp$requests)) status <- rep(NA_character_, length(inp$requests))
    put(status, st$questions %||% 0L, .ai_api_job_cost(log, st$cost_usd), state = "stopped", ended = end,
        reason = gate(tflspec::.ai_one_line(conditionMessage(res))))
  } else {
    put(res$status, sum(res$n_questions), sum(res$cost_usd), state = "done", ended = end,
        why = .ai_api_job_why(res))
  }
  invisible(res)
}

# The requests a job did not finish (6-6-1-17): not sent, stopped (an
# error, a time-out, a refusal, the job stopped); one with an ERROR left is
# finished
.ai_api_rest <- function(log) {
  st <- .ai_api_job_read(log)
  # (a job that was to mend one draft leaves no rest: its request has its
  # answer, and the mending is started again with `fix`)
  if (is.null(st) || !is.null(st$fix$id)) return(character())
  status <- vapply(st$requests, function(r) as.character(st$status[[r]] %||% NA_character_), "")
  st$requests[!status %in% .ai_api_done_status]
}

# How each request of the study stands, over all its jobs (`jobs`,
# tfl_ai_api_jobs()), by its name: "new" (never sent as it is written now),
# "open" (sent, no answer yet: the rest) or its answer's status ("ok",
# "warning", "could_not_fix").  A job says nothing of a request that step 1
# has written anew since: another text is not sent yet, whatever the old one's
# answer was.  A job that kept no checksum of the texts (an older version's)
# cannot tell: what it left counts only while it is the last one, and an
# answer older than the request's file is none.
.ai_api_request_states <- function(study_dir, jobs = tfl_ai_api_jobs(study_dir)) {
  all <- tfl_ai_requests(study_dir)
  now <- .ai_api_request_md5(study_dir, all)
  written <- file.mtime(file.path(study_dir, all$file))
  out <- stats::setNames(rep("new", nrow(all)), all$request)
  for (log in rev(jobs$log_dir)) {
    st <- .ai_api_job_read(log)
    # (6-6-1-2-2: a job that mends one draft is no answer to its request, nor its rest)
    if (!is.null(st$fix$id)) next
    for (r in intersect(unlist(st$requests), all$request)) {
      status <- as.character(st$status[[r]] %||% NA_character_)
      if (!status %in% .ai_api_done_status) status <- "open"
      if (!is.null(st$request_md5)) {
        if (identical(as.character(st$request_md5[[r]]), now[[r]])) out[[r]] <- status
      } else if (identical(status, "open")) {
        out[[r]] <- if (identical(log, jobs$log_dir[1L])) "open" else "new"
      } else {
        start <- as.POSIXct(st$started %||% NA_character_, format = "%Y-%m-%d %H:%M:%S")
        out[[r]] <- if (isTRUE(written[match(r, all$request)] > start)) "new" else status
      }
    }
  }
  out
}

# The study's rest (6-6-1-17): the requests sent that have no answer yet.  One
# stays until a later job finishes it, whatever else is sent in between; a
# send of every request starts afresh.  (No requests written now: the last
# job's; the send is off then, and says so)
.ai_api_left <- function(study_dir, jobs = tfl_ai_api_jobs(study_dir)) {
  st <- .ai_api_request_states(study_dir, jobs)
  if (!length(st)) return(if (nrow(jobs)) .ai_api_rest(jobs$log_dir[1L]) else character())
  names(st)[st == "open"]
}

# The text of each request (`req`, tfl_ai_requests()) as a checksum, by its name
.ai_api_request_md5 <- function(study_dir, req) {
  stats::setNames(unname(tools::md5sum(file.path(study_dir, req$file))), req$request)
}

#' @rdname tfl_ai_api_start
#' @export
tfl_ai_api_jobs <- function(study_dir) {
  logs <- rev(sort(list.dirs(file.path(study_dir, "ai", "api", "logs"), recursive = FALSE)))
  rows <- lapply(logs, function(log) {
    st <- .ai_api_job_read(log)
    if (is.null(st)) return(NULL)
    state <- st$state %||% "stopped"
    # a process gone without its end written
    if (identical(state, "running") && !.ai_api_job_alive(st)) {
      state <- "stopped"
      .ai_api_passed_back(study_dir)
    }
    ct <- function(s) as.integer(st$counts[[s]] %||% 0L)
    one <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(x[[1L]])
    # waiting for the network or new keys (ai_api_wait.R): only a job still running
    wt <- identical(state, "running")
    data.frame(job = basename(log), state = state, started = one(st$started),
               ended = one(st$ended), n = as.integer(st$n %||% 0L), N = as.integer(st$N %||% 0L),
               ok = ct("ok"), warning = ct("warning"), could_not_fix = ct("could_not_fix"),
               stopped = ct("stopped"), questions = as.integer(st$questions %||% 0L),
               cost_usd = .ai_api_job_cost(log, st$cost_usd), after = one(st$after),
               current = if (identical(state, "running")) one(st$current) else NA_character_,
               log_dir = log, why = one(st$why$kind), reason = one(st$why$text %||% st$reason),
               waiting = if (wt) one(st$waiting$kind) else NA_character_,
               waiting_since = if (wt) one(st$waiting$since) else NA_character_,
               resent = as.integer(st$resent %||% 0L),
               # (6-6-1-2-2: the one report a job is to mend)
               fix = one(st$fix$id),
               stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) {
    return(data.frame(job = character(), state = character(), started = character(), ended = character(),
                      n = integer(), N = integer(), ok = integer(), warning = integer(),
                      could_not_fix = integer(), stopped = integer(), questions = integer(),
                      cost_usd = numeric(), after = character(), current = character(),
                      log_dir = character(), why = character(), reason = character(),
                      waiting = character(), waiting_since = character(), resent = integer(), fix = character(),
                      stringsAsFactors = FALSE))
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' @rdname tfl_ai_api_start
#' @export
tfl_ai_api_stop <- function(study_dir) {
  study_dir <- normalizePath(study_dir, winslash = "/", mustWork = TRUE)
  id <- .ai_api_study_id(study_dir)
  rec <- .live_run(id, kind = "ai_api")
  if (is.null(rec)) {
    message("No AI send of ", id, " is going on.")
    return(invisible(FALSE))
  }
  # the process and what it started (the check's R), at once
  h <- tryCatch(ps::ps_handle(as.integer(rec$pid)), error = function(e) NULL)
  if (!is.null(h)) {
    kids <- tryCatch(ps::ps_children(h, recursive = TRUE), error = function(e) list())
    try(ps::ps_kill(h), silent = TRUE)
    for (k in kids) try(ps::ps_kill(k), silent = TRUE)
  }
  unlink(rec$file)
  .ai_api_passed_back(study_dir, ended = TRUE)
  log <- file.path(study_dir, "ai", "api", "logs", rec$what)
  st <- .ai_api_job_read(log)
  if (!is.null(st)) {
    status <- vapply(st$requests, function(r) as.character(st$status[[r]] %||% NA_character_), "")
    cur <- st$current %||% NA_character_
    if (!is.na(cur) && cur %in% st$requests) status[st$requests == cur] <- "stopped"
    st <- .ai_api_job_fill(st, status, st$questions %||% 0L, .ai_api_job_cost(log, st$cost_usd))
    st$state <- "cancelled"
    st$ended <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    .ai_api_job_write(log, st)
  }
  message("Stopped the AI send of ", id, ". The logs so far are in ", log, ".")
  invisible(TRUE)
}
