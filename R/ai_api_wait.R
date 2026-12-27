# ============================================================================
#  A send that waits (spec 6-6-1-17-1 to 6-6-1-17-5, 6-6-1-13-1)
# ============================================================================
#
#  A job (tfl_ai_api_start()) that has had a reply and then finds no network
#  (stage "network", or a time-out), or the AWS keys expired (stage
#  "expired"), does not fail the request: it waits, looks again about every
#  minute and sends the same round again by itself, also after the PC slept
#  and when the app was closed and opened again (the loop is the job's own
#  process; its state is in job.json).  What it has received is kept: a
#  reply is written and checked before the next send, so only the next send
#  waits.  The round sent again may be billed twice: it is counted and said.
#
#  Not waited for: a send that has had no reply yet in this job (a wrong
#  address, blocked, keys expired from the start: it fails at once, as
#  before), a foreground tfl_ai_api_run(), the same request timing out twice
#  in a row (a slow model, not a dead network), and more than 24 hours of
#  waiting for one send.

.ai_api_wait_step <- 60          # seconds between two looks
.ai_api_wait_limit <- 24 * 3600  # seconds one send may wait

# The clock and the sleep, replaceable by a test (options hold functions)
.ai_api_now <- function() {
  f <- getOption("tflplanner.ai_api_now")
  if (is.function(f)) f() else Sys.time()
}
.ai_api_sleep <- function(secs) {
  f <- getOption("tflplanner.ai_api_sleep")
  if (is.function(f)) f(secs) else Sys.sleep(secs)
}

# What a stage waits for: "network", "keys" or NULL (not waited for)
.ai_api_wait_kind <- function(stage) {
  switch(stage, network = , timeout = "network", expired = "keys", NULL)
}

# Could a send that failed have reached the service (and so be billed)?  A
# time-out: yes.  No connection at all (name not found, refused, no route, TLS
# not set up) and keys refused as expired: no.  A connection that broke later,
# or any failure the transport cannot tell: counted as yes (said once).
.ai_api_may_have_arrived <- function(err) {
  if (identical(err$stage, "expired")) return(FALSE)
  if (identical(err$stage, "timeout")) return(TRUE)
  !grepl(paste0("could not resolve|couldn't resolve|could not connect|couldn't connect|connection refused|",
                "failed to connect|no route to host|network is unreachable|name or service not known|",
                "ssl connect error|schannel: failed to"),
         conditionMessage(err), ignore.case = TRUE)
}

.ai_api_dur <- function(secs) {
  m <- round(secs / 60)
  if (m < 60) sprintf("%d min", m) else sprintf("%d h %02d min", m %/% 60L, m %% 60L)
}

# conn, body, study_dir: as .ai_api_send(); runs: the run's environment (replies so far,
# rounds sent again); job: getOption("tflplanner.ai_api_job"); round: for the
# line that says a round is sent again.  Returns what .ai_api_send() returns,
# or its error (the caller stops the request as before).  Each call is its
# own wait: the 24 hours hold for one send, a second outage in the job starts again.
.ai_api_send_waiting <- function(conn, body, runs, job, round = NA_integer_, study_dir) {
  since <- NULL
  timeouts <- 0L
  may <- FALSE
  what <- NULL
  end_wait <- function(how) {
    if (is.function(job$on_wait)) job$on_wait(NULL, runs$resent %||% 0L)
    message(sprintf("  Waited %s for %s. %s", .ai_api_dur(as.numeric(difftime(.ai_api_now(), since, units = "secs"))),
                    what, how))
  }
  repeat {
    sent <- tryCatch(.ai_api_send(conn, body, study_dir), tflplanner_ai_api_error = function(e) e)
    if (!inherits(sent, "error")) {
      runs$replies <- (runs$replies %||% 0L) + 1L
      if (!is.null(since)) {
        # (once per wait, and only when an earlier send may have arrived and be billed: said once)
        if (may) runs$resent <- (runs$resent %||% 0L) + 1L
        end_wait(sprintf("Round %s was sent again%s", if (is.na(round)) "" else round,
                         if (may) ": the first send may have reached the service, so this round may be billed twice." else
                           " (the first send never went out: nothing is billed again)."))
      }
      return(sent)
    }
    kind <- .ai_api_wait_kind(sent$stage)
    timeouts <- if (identical(sent$stage, "timeout")) timeouts + 1L else 0L
    now <- .ai_api_now()
    over <- !is.null(since) && as.numeric(difftime(now, since, units = "secs")) >= .ai_api_wait_limit
    # a background job only, with a reply before it (6-6-1-17-4), a time-out
    # not twice in a row (6-6-1-17-6), not past 24 hours (6-6-1-17-5)
    can <- is.list(job) && !is.null(kind) && (runs$replies %||% 0L) > 0L && timeouts < 2L && !over
    if (!can) {
      if (!is.null(since)) {
        why <- if (over) {
          if (identical(what, "new AWS keys")) "Stopped: no new AWS keys after 24 hours of waiting." else
            "Stopped: the network was not back after 24 hours of waiting."
        } else if (timeouts >= 2L) {
          "Stopped: the same request timed out again after the wait (the service is slow; the network is there)."
        } else NULL
        if (!is.null(why)) sent$message <- paste(sent$message, why)
        end_wait(if (is.null(why)) "It stopped on another error." else why)
      }
      return(sent)
    }
    may <- may || .ai_api_may_have_arrived(sent)
    if (is.null(since)) {
      since <- now
      what <- if (identical(kind, "keys")) "new AWS keys" else "the network"
      message("  Waiting for ", what, " (since ", format(since, "%Y-%m-%d %H:%M"),
              "): it looks again every minute and sends this round again by itself.")
    }
    if (is.function(job$on_wait)) {
      job$on_wait(list(kind = kind, since = format(since, "%Y-%m-%d %H:%M:%S")), runs$resent %||% 0L)
    }
    .ai_api_sleep(.ai_api_wait_step)
  }
}
