# ============================================================================
#  The AI tab's API sends, read only (spec 6-6-1-18; #1146): in step "2 The
#  agent writes the SPEC", the open study's jobs as tfl_ai_api_jobs() gives
#  them -- each job's start, its state, n of N requests, the results by
#  status, the questions, the cost so far and its log folder.  Nothing is
#  sent or stopped here: the R lines to do it are shown to copy
#  (tfl_ai_api_start(), tfl_ai_api_stop()).
#
#  The list is read again only when a job's files changed: a poll every 3 s
#  looks at the logs folder's time, and the times of job.json and run.csv in
#  the newest job's folder and in a job read as running -- a few file
#  times, no file read.  While a job is running it is read again every 15 s
#  too, so that a process gone without its end written shows as stopped
#  (tfl_ai_api_jobs()).  The list is set only when it was read again, so
#  the card is drawn again only then (and not while step 2 is hidden).  The
#  poll is the page's background work: it never veils the page
#  (.updating_js: only a busy state within 1.5 s of a click does).
# ============================================================================

.ai_jobs_poll_ms <- 3000L
.ai_jobs_running_s <- 15

# The card's place in step 2
#' @noRd
ai_api_jobs_panel <- function(ns) {
  shiny::tagList(shiny::tags$style(shiny::HTML(.ai_jobs_css)), shiny::uiOutput(ns("api_jobs")))
}

# What the poll looks at: the logs folder's time and its newest folder, and
# job.json's and run.csv's time and size in that folder and in each of
# `running` (the jobs read as running last time); with a tick every 15 s
# while one runs.  `seen` an environment: the newest folder kept while the
# logs folder's time is the same (one list of the folder a change).
.ai_jobs_stamp <- function(study_dir, running = character(), seen = new.env()) {
  if (is.null(study_dir)) return(NULL)
  logs <- file.path(study_dir, "ai", "api", "logs")
  m <- file.mtime(logs)
  if (is.na(m)) return(list(study_dir, NA))
  if (!identical(seen$m, m) || !identical(seen$dir, study_dir)) {
    seen$dir <- study_dir
    seen$m <- m
    d <- list.dirs(logs, full.names = FALSE, recursive = FALSE)
    seen$newest <- if (length(d)) max(d) else NA_character_
  }
  jobs <- unique(stats::na.omit(c(seen$newest, running)))
  f <- c(file.path(logs, jobs, .ai_api_job_file), file.path(logs, jobs, "run.csv"))
  fi <- file.info(f, extra_cols = FALSE)
  list(study_dir, m, seen$newest, fi$mtime, fi$size,
       if (length(running)) floor(as.numeric(Sys.time()) / .ai_jobs_running_s))
}

# The R lines to send, stop and list, for the study (to copy)
.ai_jobs_r_lines <- function(study_dir) {
  p <- deparse(gsub("\\\\", "/", study_dir))
  c(sprintf("tfl_ai_api_start(%s)", p), sprintf("tfl_ai_api_stop(%s)", p),
    sprintf("tfl_ai_api_start(%s, rest = TRUE)", p))
}

# A state's word and colour.  A job that came to its end with requests
# stopped is not "done": `part` "some" (partly stopped) or "all" (stopped).
.ai_jobs_state <- function(state, t, part = "none") {
  if (identical(state, "done") && !identical(part, "none")) state <- if (identical(part, "all")) "stopped" else "partly"
  cls <- c(running = "text-bg-primary", done = "text-bg-success", cancelled = "text-bg-secondary",
           stopped = "text-bg-warning", partly = "text-bg-warning", waiting = "text-bg-warning")
  lab <- c(running = t("running"), done = t("done"), cancelled = t("stopped by the user"),
           stopped = t("stopped"), partly = t("partly stopped"), waiting = t("Waiting"))
  shiny::span(class = paste("badge", cls[[state]] %||% "text-bg-light"), lab[[state]] %||% state)
}

# A job's time as the table and the line show it: "12-25 10:16"
.ai_jobs_hm <- function(x) ifelse(is.na(x), "", substr(x, 6L, 16L))

# What a job's row shows, `d` one row of tfl_ai_api_jobs(): the table here
# and the line on the questions' card (.ai_jobs_line()) read it from the same
# places.  The results by status:
.ai_jobs_results <- function(d, t) {
  k <- c(OK = d$ok, WARNING = d$warning)
  k[t("could not be fixed")] <- d$could_not_fix
  k[t("stopped")] <- d$stopped
  k <- k[k > 0L]
  if (!length(k)) "" else paste(sprintf("%s %d", names(k), k), collapse = " \u00b7 ")
}

# n of N requests, with the bar
.ai_jobs_progress <- function(d) {
  pct <- if (d$N > 0L) round(100 * d$n / d$N) else 0
  shiny::div(
    class = "d-flex align-items-center gap-2",
    shiny::span(class = "ai-jobs-n", sprintf("%d / %d", d$n, d$N)),
    shiny::div(class = "progress flex-grow-1", role = "progressbar", `aria-valuenow` = pct,
               `aria-valuemin` = 0, `aria-valuemax` = 100,
               shiny::div(class = "progress-bar", style = sprintf("width: %s%%", pct))))
}

# What it does now: what it waits for, or the request being sent (NULL: neither)
.ai_jobs_now <- function(d, t) {
  if (!is.na(d$waiting)) {
    # (6-6-1-17-2: what it waits for and since when; the date too after midnight)
    since <- as.POSIXct(d$waiting_since, format = "%Y-%m-%d %H:%M:%S")
    at <- if (is.na(since)) "" else format(since, if (identical(format(since, "%Y%m%d"), format(Sys.time(), "%Y%m%d"))) "%H:%M" else "%m/%d %H:%M")
    shiny::div(class = "text-warning-emphasis", sprintf(
      t(if (identical(d$waiting, "keys"))
        "Waiting for new keys (since %s). Put new keys in at \"0 AI settings\"; the send goes on by itself."
        else "Waiting for the network (since %s)"), at),
      if (d$resent > 0L) shiny::div(class = "text-muted", sprintf(t("Sent again: %d times (what was sent first may have cost money too)"), d$resent)))
  } else if (!is.na(d$current)) {
    shiny::div(class = "text-muted", sprintf(t("Sending: %s"), d$current))
  }
}

# The state's word and colour
.ai_jobs_badge <- function(d, t) {
  part <- if (d$stopped <= 0L) "none" else
    if (d$ok + d$warning + d$could_not_fix > 0L) "some" else "all"
  .ai_jobs_state(if (!is.na(d$waiting)) "waiting" else d$state, t, part)
}

# Why it stopped: expired AWS keys with what to do, in the app's language;
# any other reason as the error file has it (NULL: it did not stop)
.ai_jobs_why <- function(d, t) {
  if (identical(d$why, "expired")) {
    # (no send button on this screen yet: the R line, shown below the table)
    t("The AWS keys have expired. Put new keys in at \"0 AI settings\", then send the rest: tfl_ai_api_start(..., rest = TRUE).")
  } else if (identical(d$why, "waited_network")) {
    t("The network was not back after 24 hours, so the send was stopped. When it is connected again, send the rest: tfl_ai_api_start(..., rest = TRUE).")
  } else if (identical(d$why, "waited_keys")) {
    t("No new keys after 24 hours, so the send was stopped. Put new keys in at \"0 AI settings\", then send the rest: tfl_ai_api_start(..., rest = TRUE).")
  } else if (!is.na(d$reason) && (d$stopped > 0L || d$state %in% "stopped")) d$reason
}

# The newest job in one line, for another card (6-6-6-6-1): the state, n of
# N, and while it runs what it does and the time since its start (`now` the
# time it is); when it has ended, the results, when it ended and why it
# stopped.  NULL when there is no job.
.ai_jobs_line <- function(d, t, now = Sys.time()) {
  if (is.null(d) || !nrow(d)) return(NULL)
  d <- d[1L, ]
  runs <- identical(d$state, "running")
  start <- as.POSIXct(d$started, format = "%Y-%m-%d %H:%M:%S")
  why <- if (!runs) .ai_jobs_why(d, t)
  part <- function(x) if (length(x) && !identical(x, "")) shiny::div(x)
  shiny::div(
    class = "ai-jobs-line small mb-2", `data-job` = d$job,
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-center",
      shiny::strong(t("API sends")), .ai_jobs_badge(d, t), .ai_jobs_progress(d),
      if (runs) .ai_jobs_now(d, t) else part(.ai_jobs_results(d, t)),
      if (runs && !is.na(start)) {
        shiny::div(class = "text-muted", sprintf(t("%s since the start"), .elapsed_text(difftime(now, start, units = "secs"))))
      } else if (!is.na(d$ended)) {
        shiny::div(class = "text-muted", paste(t("Ended"), .ai_jobs_hm(d$ended)))
      }),
    if (!is.null(why)) shiny::div(class = "text-warning-emphasis", why))
}

# The table of jobs (a row a job, the newest first)
.ai_jobs_table <- function(d, study_dir, ns, t) {
  rel <- function(x) {
    r <- substring(gsub("\\\\", "/", x), nchar(gsub("\\\\", "/", study_dir)) + 2L)
    ifelse(nzchar(r), r, x)
  }
  head <- c(t("Started"), t("State"), t("Requests done"), t("Results by status"), t("Questions"),
            t("Cost so far (USD)"), t("Ended"), t("Log folder"))
  rows <- lapply(seq_len(nrow(d)), function(i) {
    # (why it stopped, only under the newest job: after a later send -- the rest, or
    # everything again -- an older row's line would send the user to what is
    # done already, or to sending and paying for everything once more)
    why <- if (i == 1L) .ai_jobs_why(d[i, ], t)
    shiny::tagList(shiny::tags$tr(
      `data-job` = d$job[i],
      # (6-6-1-18-5: the job it follows -- the rest, or the requests its answers change)
      shiny::tags$td(.ai_jobs_hm(d$started[i]), if (!is.na(d$after[i])) {
        shiny::div(class = "text-muted", sprintf(t("After %s"), d$after[i]))
      }),
      shiny::tags$td(.ai_jobs_badge(d[i, ], t)),
      shiny::tags$td(.ai_jobs_progress(d[i, ]), .ai_jobs_now(d[i, ], t)),
      shiny::tags$td(.ai_jobs_results(d[i, ], t)),
      shiny::tags$td(class = "text-end", d$questions[i]),
      shiny::tags$td(class = "text-end", formatC(d$cost_usd[i], format = "f", digits = 2)),
      shiny::tags$td(.ai_jobs_hm(d$ended[i])),
      shiny::tags$td(shiny::tags$a(
        href = "#", title = d$log_dir[i], class = "ai-jobs-log",
        onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'}); return false;",
                          ns("api_job_open"), d$job[i]),
        rel(d$log_dir[i])))),
      if (!is.null(why)) {
        shiny::tags$tr(class = "ai-jobs-why-row",
                       shiny::tags$td(colspan = length(head), class = "text-warning-emphasis pt-0", why))
      })
  })
  shiny::tags$table(
    class = "table table-sm ai-jobs-tbl mb-1",
    shiny::tags$thead(shiny::tags$tr(lapply(head, shiny::tags$th))),
    shiny::tags$tbody(rows))
}

.ai_jobs_css <- "
.ai-jobs-tbl { font-size: .76rem; }
.ai-jobs-tbl th { white-space: nowrap; font-weight: 600; color: var(--bs-secondary-color); }
.ai-jobs-tbl td { vertical-align: middle; }
.ai-jobs-tbl .progress { height: .45rem; min-width: 4rem; max-width: 8rem; }
.ai-jobs-n { white-space: nowrap; font-variant-numeric: tabular-nums; }
.ai-jobs-line .progress { height: .45rem; width: 6rem; }
.ai-jobs-r code { user-select: all; font-size: .74rem; }
"

# The server part, in the AI module: `path()` the study's folder, `t` the
# language's.  Gives the jobs read (a reactive; the tests count its reads).
#' @noRd
ai_api_jobs_server <- function(input, output, session, path, t, guarded = identity) {
  ns <- session$ns
  seen <- new.env()
  running <- character()
  # (the poll looks at the folder the list last read: path() is not read
  # from the poll -- reactivePoll() calls it at once, before a study is
  # open, and the app's path() would keep that)
  study_dir <- NULL
  stamp_now <- function() .ai_jobs_stamp(study_dir, running, seen)
  stamp <- shiny::reactivePoll(.ai_jobs_poll_ms, session, checkFunc = stamp_now, valueFunc = stamp_now)
  reads <- 0L
  # the list, set only when it was read again (a reactiveVal set to what it
  # holds tells no one: the card is not drawn again)
  jobs <- shiny::reactiveVal(NULL)
  last <- list()
  shiny::observe({
    p <- path()
    study_dir <<- p
    stamp()
    now <- stamp_now()
    if (identical(p, last$p) && identical(now, last$stamp)) return()
    last <<- list(p = p, stamp = now)
    if (is.null(p)) {
      jobs(NULL)
      return()
    }
    reads <<- reads + 1L
    d <- tryCatch(tfl_ai_api_jobs(p), error = function(e) NULL)
    running <<- if (is.null(d)) character() else d$job[d$state == "running"]
    # (what the poll will see now that the running jobs are known)
    last$stamp <<- stamp_now()
    jobs(d)
  })
  output$api_jobs <- shiny::renderUI({
    p <- path()
    if (is.null(p)) return(NULL)
    d <- jobs()
    # (what is sent, before the first send, 6-6-4-3-1)
    said <- shiny::div(class = "small text-muted ai-sends", .ai_api_sends_said(t))
    head <- shiny::span(class = "me-auto", with_tip(
      paste0(t("API sends"), " (tfl_ai_api_jobs)"),
      c(t("The study's sends to the AI's API, the newest first: read here, never sent or stopped. Send and stop from R with the lines below; a send goes on when the app is closed."),
        t("A send whose R process has gone without its end (the PC turned off or asleep) is stopped. The cost is the replies billed so far."))))
    if (is.null(d) || !nrow(d)) {
      return(shiny::div(
        class = "small text-muted mb-2 ai-jobs-empty",
        head, " ", t("No API send for this study yet."), " ",
        shiny::tags$code(class = "user-select-all", .ai_jobs_r_lines(p)[1L]), said))
    }
    bslib::card(
      class = "mb-3",
      bslib::card_header(class = "d-flex flex-wrap gap-2 align-items-center", head),
      bslib::card_body(
        class = "py-2",
        said,
        .ai_jobs_table(d, p, ns, t),
        shiny::div(class = "small text-muted ai-jobs-r d-flex flex-wrap gap-2 align-items-center",
                   shiny::span(t("In R:")),
                   lapply(.ai_jobs_r_lines(p), shiny::tags$code))))
  })
  shiny::observeEvent(input$api_job_open, {
    d <- shiny::isolate(jobs())
    j <- input$api_job_open
    shiny::req(!is.null(d), is.character(j), j %in% d$job)
    guarded(.open_folder(d$log_dir[d$job == j]))
  })
  list(jobs = jobs, reads = function() reads)
}
