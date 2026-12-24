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

# conn, body: as .ai_api_send(); runs: the run's environment (replies so far,
# rounds sent again); job: getOption("tflplanner.ai_api_job"); round: for the
# line that says a round is sent again.  Returns what .ai_api_send() returns,
# or its error (the caller stops the request as before).
.ai_api_send_waiting <- function(conn, body, runs, job, round = NA_integer_) {
  since <- NULL
  timeouts <- 0L
  waited <- FALSE
  repeat {
    sent <- tryCatch(.ai_api_send(conn, body), tflplanner_ai_api_error = function(e) e)
    if (!inherits(sent, "error")) {
      runs$replies <- (runs$replies %||% 0L) + 1L
      if (!is.null(since) && is.function(job$on_wait)) job$on_wait(NULL, runs$resent %||% 0L)
      return(sent)
    }
    kind <- .ai_api_wait_kind(sent$stage)
    timeouts <- if (identical(sent$stage, "timeout")) timeouts + 1L else 0L
    now <- .ai_api_now()
    # a background job only, with a reply before it (6-6-1-17-4), a time-out
    # not twice in a row, not past 24 hours
    can <- is.list(job) && !is.null(kind) && (runs$replies %||% 0L) > 0L && timeouts < 2L &&
      (is.null(since) || as.numeric(difftime(now, since, units = "secs")) < .ai_api_wait_limit)
    if (!can) {
      if (waited) {
        sent$message <- paste0(sent$message, " (It waited and sent again; ",
                               if (timeouts >= 2L) "the same request timed out twice in a row" else
                                 if (!is.null(since) && !is.null(kind)) "24 hours passed" else "it stopped",
                               ": stopped here.)")
        if (is.function(job$on_wait)) job$on_wait(NULL, runs$resent %||% 0L)
      }
      return(sent)
    }
    if (is.null(since)) {
      since <- now
      message("  Waiting for ", if (identical(kind, "keys")) "new AWS keys" else "the network",
              " (since ", format(since, "%Y-%m-%d %H:%M"), "); it looks again every minute and sends this round again.")
    }
    waited <- TRUE
    if (is.function(job$on_wait)) {
      job$on_wait(list(kind = kind, since = format(since, "%Y-%m-%d %H:%M:%S")), runs$resent %||% 0L)
    }
    .ai_api_sleep(.ai_api_wait_step)
    runs$resent <- (runs$resent %||% 0L) + 1L
    message(sprintf("  Round %s is sent again after the wait: the first send may be billed twice (sent again so far: %d).",
                    if (is.na(round)) "" else round, runs$resent))
  }
}
