# ============================================================================
#  The AI tab's API sends (spec 6-6-1-18; #1146): in step "2 The
#  agent writes the SPEC", the open study's jobs as tfl_ai_api_jobs() gives
#  them -- each job's start, its state, n of N requests, the results by
#  status, the questions, the cost so far and its log folder.  Buttons send,
#  stop and send the rest by the functions a script calls
#  (tfl_ai_api_start(), tfl_ai_api_stop()); a dialog says before a send how
#  much goes where.  The user ticks the requests that go (6-1-4-1, 6-1-4-5);
#  ticked at the start: .ai_jobs_ticked().  The R lines stay, folded.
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
  shiny::tagList(shiny::tags$style(shiny::HTML(.ai_jobs_css)), shiny::tags$script(shiny::HTML(.ai_jobs_js)),
                 shiny::uiOutput(ns("api_jobs")))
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

# The R lines, folded
.ai_jobs_r_fold <- function(study_dir, t) {
  shiny::tags$details(
    class = "small text-muted ai-jobs-r",
    shiny::tags$summary(t("In R:")),
    lapply(.ai_jobs_r_lines(study_dir), function(x) shiny::div(shiny::tags$code(x))))
}

# What a send needs, looked up without sending: the number of requests, the
# study's connection, the requests with no answer yet (.ai_api_left()); `why` the reason the
# send button is off ("" when it is on).  `all` every request (request,
# outputs), `state` how each stands (.ai_api_request_states()), `pick` those
# ticked, which go with "Send to the AI" (`own`: the user's own ticks,
# .ai_jobs_ticked()).  `step2`: said beside the stop button; elsewhere the
# words name its step
.ai_jobs_can <- function(study_dir, d, t, own = list(), step2 = TRUE) {
  all <- tryCatch(tfl_ai_requests(study_dir)[c("request", "outputs")], error = function(e) NULL)
  n <- if (is.null(all)) 0L else nrow(all)
  conn <- tryCatch(tfl_ai_api_study_connection(study_dir), error = function(e) NULL)
  has <- !is.null(d) && nrow(d) > 0L
  runs <- has && any(d$state == "running")
  rest <- if (has && !runs) tryCatch(.ai_api_left(study_dir, d), error = function(e) character()) else character()
  waits <- has && any(d$state == "running" & !is.na(d$waiting))
  wk <- if (waits) d$waiting[d$state == "running" & !is.na(d$waiting)][1L]
  why <- if (waits) t(if (identical(wk, "keys")) {
    if (step2) "Waiting for new keys. Put them in at \"0 AI settings\"; the send goes on by itself. To stop it, press \"Stop the send\"." else
      "Waiting for new keys. Put them in at \"0 AI settings\"; the send goes on by itself. To stop it, press \"Stop the send\" in step 2."
  } else {
    if (step2) "Waiting for the network. The send goes on by itself when it is connected. To stop it, press \"Stop the send\"." else
      "Waiting for the network. The send goes on by itself when it is connected. To stop it, press \"Stop the send\" in step 2."
  }) else
    if (runs) t("A send is going on.") else
    if (!n) t("No requests yet: write them first (Write the requests).") else
      if (is.null(conn)) t("No connection is chosen for this study yet.") else ""
  state <- if (n) stats::setNames(rep("new", n), all$request) else character()
  if (n && has) state <- tryCatch(.ai_api_request_states(study_dir, d), error = function(e) state)
  # (a request left "could not be fixed": its drafts' state, 6-5-1-8 -- ERROR
  # only where one cannot be copied, else WARNING with no program yet)
  nofix <- .ai_jobs_nofix(study_dir, all, names(state)[state %in% "could_not_fix"])
  list(n = n, conn = conn, before = has, runs = runs, rest = rest, why = why,
       all = all, state = state, nofix = nofix, pick = names(state)[.ai_jobs_ticked(state, own)])
}

# For each request left "could not be fixed": "error" when one of its drafts
# does not read or is not allowed (.ai_draft_state(): not copied), else "warn"
# (they read: WARNING, no program yet).  A named character vector.
.ai_jobs_nofix <- function(study_dir, all, requests) {
  out <- stats::setNames(rep("error", length(requests)), requests)
  area <- .ai_area(study_dir) %||% tflspec::.study_path("outputs")
  for (r in requests) {
    ids <- trimws(unlist(strsplit(as.character(all$outputs[match(r, all$request)]), ",", fixed = TRUE)))
    ids <- ids[!is.na(ids) & nzchar(ids)]
    st <- tryCatch(.ai_draft_state(study_dir, area, ids), error = function(e) NULL)
    if (is.data.frame(st) && !any(st$state %in% "error")) out[[r]] <- "warn"
  }
  out
}

# Which requests are ticked (6-1-4-1-1): those with no answer yet -- never
# sent, written anew since, broken off; so all of them before the first send.
# One whose answer comes loses its tick, that nobody pays for it again
# without meaning to.  "Could not be fixed" is an answer too: its way on is
# the mend or the talk, not the same send again.  A tick the user set or took
# away (`own`, by request: list(on, state)) holds as long as the request
# stands as it did then (and until the next send: the server's own_of())
.ai_jobs_ticked <- function(state, own = list()) {
  on <- !state %in% .ai_api_done_status
  for (i in which(names(state) %in% names(own))) {
    o <- own[[names(state)[i]]]
    if (identical(o$state, state[[i]])) on[i] <- o$on
  }
  on
}

# How a request stands, beside its tick: an answer's status, or that there is
# none -- one written anew since its answer is not sent yet, never its old "OK"
.ai_jobs_pick_state <- function(state, t, nofix = NULL) {
  w <- c(new = t("not sent yet"), open = t("no answer yet"), ok = "OK", warning = "WARNING",
         could_not_fix = t("ERROR remains: go on in step 3"),
         no_program = t("WARNING (no program yet): go on in step 3"))
  if (identical(state, "could_not_fix") && identical(unname(nofix), "warn")) state <- "no_program"
  if (is.null(state) || !state %in% names(w)) return(NULL)
  shiny::span(class = paste("text-nowrap", if (state %in% c("new", "open")) "text-warning-emphasis" else "text-muted"), w[[state]])
}

# The requests to tick, a line each: its reports and how it stands.  With none
# ticked the button is off, its reason beside it (in the page at once: the
# card is not drawn again for a tick)
.ai_jobs_pick <- function(can, ns, t) {
  if (!can$n) return(NULL)
  link <- function(id, label) shiny::actionLink(ns(id), label, class = "small")
  id <- ns("api_pick")
  shiny::div(
    class = "ai-jobs-pick small my-2",
    onchange = sprintf("aiJobsPick(this, '%s', '%s')", ns("api_send"), ns("api_none")),
    shiny::div(class = "d-flex gap-3 align-items-baseline",
               shiny::strong(t("Requests to send"), " (requests)"),
               link("api_all_on", t("Tick all")), link("api_all_off", t("Untick all"))),
    # (shiny's checkbox group, its boxes in a table; not its "container", which is 300 px wide)
    shiny::div(
      id = id, class = "shiny-input-checkboxgroup ai-jobs-pick-list", role = "group",
      shiny::tags$table(
        shiny::tags$thead(shiny::tags$tr(shiny::tags$th(), lapply(c(t("request"), t("outputs"), t("State")), shiny::tags$th))),
        shiny::tags$tbody(lapply(seq_len(can$n), function(i) {
          r <- can$all$request[i]
          box <- paste0(id, "-", i)
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$input(type = "checkbox", class = "form-check-input", id = box, name = id, value = r,
                                             checked = if (r %in% can$pick) "checked")),
            shiny::tags$td(shiny::tags$label(`for` = box, r)),
            shiny::tags$td(class = "text-muted", can$all$outputs[i]),
            shiny::tags$td(.ai_jobs_pick_state(can$state[[r]], t, can$nofix[r])))
        })))))
}

# The buttons: send, stop (while a job runs), send the rest (when requests
# have no answer yet: which, beside it), and why the send is off
.ai_jobs_buttons <- function(can, ns, t) {
  btn <- function(id, label, class, off = FALSE) {
    b <- shiny::actionButton(ns(id), label, class = paste("btn-sm", class))
    if (off) shiny::tagAppendAttributes(b, disabled = NA) else b
  }
  off <- nzchar(can$why)
  shiny::div(
    class = "d-flex flex-wrap gap-2 align-items-center my-2 ai-jobs-buttons",
    # (a rest to send: that is the filled button -- "Send to the AI" sends,
    # and bills, every request again)
    shiny::tagAppendAttributes(
      btn("api_send", paste0(t("Send to the AI"), " (tfl_ai_api_start)"),
          if (length(can$rest)) "btn-outline-primary" else "btn-primary", off || (length(can$all$request) && !length(can$pick))),
      `data-can` = if (off) "0" else "1"),
    if (can$runs) btn("api_stop", paste0(t("Stop the send"), " (tfl_ai_api_stop)"), "btn-outline-danger"),
    if (length(can$rest)) btn("api_rest", paste0(t("Send the rest"), " (rest = TRUE)"), "btn-primary", off),
    if (length(can$rest)) {
      shiny::span(class = "small text-muted ai-jobs-left", sprintf(t("No answer yet: %s"), paste(can$rest, collapse = ", ")))
    },
    if (off) shiny::span(class = "small text-muted ai-jobs-why", can$why) else if (length(can$state)) {
      shiny::span(id = ns("api_none"), class = "small text-muted", hidden = if (length(can$pick)) NA,
                  if (all(can$state %in% .ai_api_done_status)) {
                    t("Every request has its answer. Tick the ones to send once more.")
                  } else t("No request is ticked."))
    })
}

# The dialog before a send: how many requests, to which connection and
# model, what is sent, that it goes on, that it costs again
.ai_jobs_modal <- function(can, rest, ns, t, study_dir = NULL, unread = character(), summary = NULL) {
  # (some of the requests ticked: how many of how many, by name)
  part <- !rest && length(can$pick) > 0L && length(can$pick) < can$n
  shiny::modalDialog(
    title = t(if (rest) "Send the rest to the AI" else "Send the requests to the AI"),
    shiny::tags$ul(
      shiny::tags$li(if (part) sprintf(t("Requests: %d of %d (%s)"), length(can$pick), can$n, paste(can$pick, collapse = ", ")) else
        if (rest) sprintf(t("Requests: %d (%s)"), length(can$rest), paste(can$rest, collapse = ", ")) else
          sprintf(t("Requests: %d"), can$n)),
      shiny::tags$li(sprintf(t("Connection: %s (model %s)"), can$conn$name, can$conn$model %||% "-")),
      if (!is.null(study_dir)) .ai_again_said(study_dir, if (rest) can$rest else can$pick, t)),
    shiny::p(.ai_api_sends_said(t)),
    .ai_summary_said(summary, t),
    if (is.null(summary$error)) .ai_unread_said(unread, t),
    shiny::p(t("The send goes on when the app is closed. Turning the PC off or letting it sleep stops it.")),
    if (!rest && can$before) {
      shiny::div(class = "alert alert-warning py-2 mb-0",
                 if (part) t("A request that was sent before is sent once more. It costs once more.") else
                   t("Every request is sent once more. It costs once more."))
    },
    footer = shiny::tagList(
      shiny::modalButton(t("Cancel")),
      shiny::actionButton(ns("api_send_go"), t("Send"), class = "btn-primary",
                          onclick = "var b = this; setTimeout(function() { b.disabled = true; }, 0);",
                          disabled = if (!is.null(summary$error)) NA)))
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

# An amount on the screen, everywhere the same: "USD 0.20" (four digits
# below one cent, but for nothing at all)
.ai_cost_text <- function(x) {
  paste("USD", formatC(x, format = "f", digits = if (!is.na(x) && x > 0 && x < 0.01) 4L else 2L))
}

# A job's time as the table and the line show it: "12-25 10:16"
.ai_jobs_hm <- function(x) ifelse(is.na(x), "", substr(x, 6L, 16L))

# What a job's row shows, `d` one row of tfl_ai_api_jobs(): the table here
# and the line on the questions' card (.ai_jobs_line()) read it from the same
# places.  The results by status:
.ai_jobs_results <- function(d, t) {
  # (6-5-1-8: no level word for the requests left unmended: this count cannot
  # tell an unreadable draft from one that reads)
  parts <- c(if (d$ok > 0L) sprintf("OK %d", d$ok), if (d$warning > 0L) sprintf("WARNING %d", d$warning),
             if (d$could_not_fix > 0L) sprintf(t("%d to finish in step 3"), d$could_not_fix),
             if (d$stopped > 0L) sprintf("%s %d", t("stopped"), d$stopped))
  if (!length(parts)) "" else paste(parts, collapse = " \u00b7 ")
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

# A stopped request's reason as the run stored it (job.json), on the screen:
# what led it and what was added to it said too (the file keeps the English)
.ai_jobs_reason <- function(reason, t) {
  kept <- "; the checked drafts kept"
  if (endsWith(reason, kept)) {
    return(paste0(.ai_jobs_reason(substr(reason, 1L, nchar(reason) - nchar(kept)), t), t(kept)))
  }
  lead <- regmatches(reason, regexpr("^(API error|API time-out|error): ", reason))
  if (length(lead)) return(paste(t(trimws(lead)), .error_view(substring(reason, nchar(lead) + 1L), t)))
  .error_view(reason, t)
}

# Why it stopped, with what to do, in the app's language;
# any other reason as the error file has it, said as an error is (NULL: it
# did not stop)
.ai_jobs_why <- function(d, t) {
  if (identical(d$why, "expired")) {
    t("The AWS keys have expired. Put new keys in at \"0 AI settings\", then press \"Send the rest\".")
  } else if (identical(d$why, "waited_network")) {
    t("The network was not back after 24 hours, so the send was stopped. When it is connected again, press \"Send the rest\".")
  } else if (identical(d$why, "waited_keys")) {
    t("No new keys after 24 hours, so the send was stopped. Put new keys in at \"0 AI settings\", then press \"Send the rest\".")
  } else if (identical(d$why, "auth")) {
    t("The service refused the key (HTTP 401 or 403). Check the key and what it may use at \"0 AI settings\", then press \"Send the rest\".")
  } else if (identical(d$why, "model")) {
    t("The model was not found. Check the connection's model at \"0 AI settings\", then press \"Send the rest\".")
  } else if (identical(d$why, "not_service")) {
    t("What came back is not the AI service's reply: a company proxy may have answered. Check the endpoint at \"0 AI settings\" and the network, then press \"Send the rest\".")
  } else if (identical(d$why, "busy")) {
    sprintf(t("The AI service was busy or failing, also after several tries (%s). Press \"Send the rest\" a little later."),
            regmatches(d$reason, regexpr("HTTP [0-9]+", d$reason)))
  } else if (identical(d$why, "check")) {
    # (with what R said, e.g. its exit status: for a report of the fault)
    sprintf(t("The check of the drafts broke off. Press \"Send the rest\" to go on. (%s)"),
            trimws(sub("^.*process stopped:", "", d$reason)))
  } else if (!is.na(d$reason) && (d$stopped > 0L || d$state %in% "stopped")) .ai_jobs_reason(d$reason, t)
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
            t("Cost so far"), t("Ended"), t("Log folder"))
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
      shiny::tags$td(class = "text-end", .ai_cost_text(d$cost_usd[i])),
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

# With no request ticked "Send to the AI" is off and the line says so (the
# button's `data-can`: nothing else holds it off)
.ai_jobs_js <- "
function aiJobsPick(el, send, none) {
  var n = el.querySelectorAll('input:checked').length;
  var b = document.getElementById(send), w = document.getElementById(none);
  if (b && b.dataset.can === '1') b.disabled = n === 0;
  if (w) w.hidden = n > 0;
}
"

.ai_jobs_css <- "
.ai-jobs-tbl { font-size: .76rem; }
.ai-jobs-tbl th { white-space: nowrap; font-weight: 600; color: var(--bs-secondary-color); }
.ai-jobs-tbl td { vertical-align: middle; }
.ai-jobs-tbl .progress { height: .45rem; min-width: 4rem; max-width: 8rem; }
.ai-jobs-n { white-space: nowrap; font-variant-numeric: tabular-nums; }
.ai-jobs-line .progress { height: .45rem; width: 6rem; }
.ai-jobs-r code { user-select: all; font-size: .74rem; }
.ai-jobs-pick-list { width: fit-content; max-width: 100%; max-height: 17rem; overflow-y: auto; margin: .25rem 0; }
.ai-jobs-pick th { position: sticky; top: 0; background: var(--bs-body-bg); font-weight: 600; white-space: nowrap;
  color: var(--bs-secondary-color); }
.ai-jobs-pick th, .ai-jobs-pick td { padding: .1rem 1.25rem .1rem 0; vertical-align: top; }
.ai-jobs-pick th:first-child, .ai-jobs-pick td:first-child { padding-right: .5rem; padding-left: .15rem; }
.ai-jobs-pick label { margin: 0; white-space: nowrap; }
"

# The jobs of a study (`d`, tfl_ai_api_jobs()) that are over: not running, nor
# just starting (its process has not written its pid yet)
.ai_jobs_over <- function(study_dir, d) {
  if (is.null(d) || !nrow(d)) return(character())
  starts <- if (anyNA(d$ended)) tryCatch(.live_run(.ai_api_study_id(study_dir), kind = "ai_api")$what, error = function(e) NULL)
  d$job[!(d$state %in% "running" | (is.na(d$ended) & d$job %in% starts))]
}

# The server part, in the AI module: `path()` the study's folder, `t` the
# language's.  Gives the jobs read (a reactive; the tests count its reads)
# and `ended`, a number that goes up when a send of the study open has ended.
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
  # (the requests written, the study's or the PC's connections changed: the
  # buttons are drawn again)
  ready_now <- function() {
    if (is.null(study_dir)) return(NULL)
    fi <- file.info(c(file.path(study_dir, "ai", "requests", "_contexts.rds"),
                      file.path(study_dir, "study.yml"), .ai_api_settings_file()), extra_cols = FALSE)
    list(study_dir, fi$mtime, fi$size)
  }
  ready <- shiny::reactivePoll(.ai_jobs_poll_ms, session, checkFunc = ready_now, valueFunc = ready_now)
  kick <- shiny::reactiveVal(0L)
  reads <- 0L
  # the user's own ticks of one study since its newest send (`d`, the jobs), by
  # request (.ai_jobs_ticked()), and `page` the requests ticked in the page:
  # what differs is the user's doing
  own <- list()
  own_key <- function(p, d) list(p, if (NROW(d)) d$job[1L])
  own_of <- function(p, d) if (identical(own$key, own_key(p, d))) own$ticks else list()
  page <- character()
  # the list, set only when it was read again (a reactiveVal set to what it
  # holds tells no one: the card is not drawn again)
  jobs <- shiny::reactiveVal(NULL)
  last <- list()
  ended <- shiny::reactiveVal(0L)
  shiny::observe({
    p <- path()
    study_dir <<- p
    stamp()
    kick()
    now <- stamp_now()
    if (identical(p, last$p) && identical(now, last$stamp)) return()
    was <- last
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
    # (jobs over before the study was opened: read with it)
    last$over <<- .ai_jobs_over(p, d)
    if (identical(p, was$p) && !all(last$over %in% was$over)) ended(shiny::isolate(ended()) + 1L)
    jobs(d)
  })
  output$api_jobs <- shiny::renderUI({
    p <- path()
    if (is.null(p)) return(NULL)
    d <- jobs()
    ready()
    can <- .ai_jobs_can(p, d, t, own_of(p, d))
    page <<- can$pick
    buttons <- shiny::tagList(.ai_jobs_pick(can, ns, t), .ai_jobs_buttons(can, ns, t))
    # (what is sent, before the first send, 6-6-4-3-1)
    said <- shiny::div(class = "small text-muted ai-sends", .ai_api_sends_said(t))
    head <- shiny::span(class = "me-auto", with_tip(
      paste0(t("API sends"), " (tfl_ai_api_jobs)"),
      c(t("The study's sends to the AI's API, the newest first. A send goes on when the app is closed."),
        t("A send whose R process has gone without its end (the PC turned off or asleep) is stopped. The cost is the replies billed so far."))))
    if (is.null(d) || !nrow(d)) {
      return(shiny::div(
        class = "small text-muted mb-2 ai-jobs-empty",
        head, " ", t("No API send for this study yet."), buttons, said, .ai_jobs_r_fold(p, t)))
    }
    bslib::card(
      class = "mb-3",
      bslib::card_header(class = "d-flex flex-wrap gap-2 align-items-center", head),
      bslib::card_body(
        class = "py-2",
        said,
        buttons,
        .ai_jobs_table(d, p, ns, t),
        .ai_jobs_r_fold(p, t)))
  })
  # Send: the dialog first; its button works once (a second click, or one
  # that comes late, sends nothing)
  armed <- NULL
  tick <- function(p, on, off) {
    d <- shiny::isolate(jobs())
    state <- .ai_jobs_can(p, d, t)$state
    x <- own_of(p, d)
    for (r in intersect(c(on, off), names(state))) x[[r]] <- list(on = r %in% on, state = state[[r]])
    own <<- list(key = own_key(p, d), ticks = x)
  }
  shiny::observeEvent(input$api_pick, {
    p <- path()
    now <- as.character(input$api_pick)
    if (!is.null(p)) tick(p, setdiff(now, page), setdiff(page, now))
    page <<- now
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  tick_all <- function(on) {
    p <- path()
    shiny::req(p)
    all <- tfl_ai_requests(p)$request
    page <<- if (on) all else character()
    shiny::updateCheckboxGroupInput(session, "api_pick", selected = page)
    tick(p, if (on) all, if (!on) all)
  }
  shiny::observeEvent(input$api_all_on, tick_all(TRUE))
  shiny::observeEvent(input$api_all_off, tick_all(FALSE))
  ask <- function(rest) {
    p <- shiny::isolate(path())
    if (is.null(p)) return()
    # (the jobs as they stand now: a press while a send was starting comes
    # here before the card is drawn again)
    d <- tfl_ai_api_jobs(p)
    can <- .ai_jobs_can(p, d, t, own_of(p, d))
    if (nzchar(can$why) || (rest && !length(can$rest)) || (!rest && !length(can$pick))) return()
    # (what the dialog says is what goes)
    armed <<- list(p = p, rest = rest, requests = if (!rest && length(can$pick) < can$n) can$pick,
                   unread = .ai_subject_ids(p)$unread)
    shiny::showModal(.ai_jobs_modal(can, rest, ns, t, path(), armed$unread, .ai_summary_ready(p)))
  }
  again <- function() kick(shiny::isolate(kick()) + 1L)
  shiny::observeEvent(input$api_send, ask(FALSE))
  shiny::observeEvent(input$api_rest, ask(TRUE))
  shiny::observeEvent(input$api_send_go, {
    a <- armed
    armed <<- NULL
    shiny::removeModal()
    # (another study opened meanwhile: nothing is sent)
    if (is.null(a) || !identical(a$p, path())) return()
    guarded(tfl_ai_api_start(a$p, requests = a$requests, rest = a$rest, unread_ok = a$unread))
    again()
  })
  shiny::observeEvent(input$api_stop, {
    p <- path()
    shiny::req(p)
    guarded(tfl_ai_api_stop(p))
    again()
  })
  shiny::observeEvent(input$api_job_open, {
    d <- shiny::isolate(jobs())
    j <- input$api_job_open
    shiny::req(!is.null(d), is.character(j), j %in% d$job)
    guarded(.open_folder(d$log_dir[d$job == j]))
  })
  list(jobs = jobs, ended = ended, reads = function() reads)
}
