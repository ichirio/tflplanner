# ============================================================================
#  An AI send seen from the whole app (spec 6-6-1-18-1 to -4): n of N on the
#  AI tab's name, for the study open; on the row of each study in the list of
#  studies; and a message when a send ends while something else is on the
#  screen, with a link to its result -- also a send that ended while the app
#  was closed, at the next start, once.
#
#  What is told, once: tfl_ai_api_start() leaves a record in the home,
#  live_runs/<study_id>.ai_api.untold (the study, its folder, the job).  It
#  stays until the end of the job has been told, or was seen on the AI tab;
#  the app that takes the file away is the one that tells (two windows: one
#  message).  The numbers and the words are the jobs card's
#  (tfl_ai_api_jobs(), .ai_jobs_*(): ai_api_job.R, ai_api_jobs_ui.R).
# ============================================================================

.ai_job_notice_ms <- 3000L

.ai_untold_file <- function(study_id, home = tflplanner_home()) {
  sub("[.]dcf$", ".untold", .live_file(study_id, home, "ai_api"))
}

# Leave the record of a job that starts (an earlier job's, untold, replaced)
.ai_untold_put <- function(study_id, path, job, home = tflplanner_home()) {
  f <- .ai_untold_file(study_id, home)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  write.dcf(data.frame(study_id = study_id, path = path, job = job, stringsAsFactors = FALSE), f)
  invisible(f)
}

# The records: a list of list(study_id, path, job, file)
.ai_untold <- function(home = tflplanner_home()) {
  fs <- list.files(.live_dir(home), "[.]untold$", full.names = TRUE)
  recs <- lapply(fs, function(f) {
    r <- tryCatch(as.list(read.dcf(f, keep.white = "path")[1L, ]), error = function(e) NULL)
    if (is.null(r$study_id) || is.null(r$path) || is.null(r$job)) return(NULL)
    r$file <- f
    r
  })
  Filter(Negate(is.null), recs)
}

# What the poll looks at: each record's job.json, its time and size, with a
# tick while there is one (a process gone without its end written)
.ai_untold_stamp <- function(home = tflplanner_home()) {
  recs <- .ai_untold(home)
  if (!length(recs)) return(NULL)
  f <- vapply(recs, function(r) file.path(r$path, "ai", "api", "logs", r$job, .ai_api_job_file), "")
  fi <- file.info(f, extra_cols = FALSE)
  list(f, fi$mtime, fi$size, floor(as.numeric(Sys.time()) / .ai_jobs_running_s))
}

# The record's job as tfl_ai_api_jobs() has it, with `going`: it runs, or it
# is just starting (its process has not written its pid yet).  NULL when the
# study's folder or the job's log is not there.
.ai_untold_job <- function(r, home = tflplanner_home()) {
  d <- tryCatch(tfl_ai_api_jobs(r$path), error = function(e) NULL)
  d <- d[d$job %in% r$job, , drop = FALSE]
  if (is.null(d) || !nrow(d)) return(NULL)
  d$going <- identical(d$state, "running") ||
    (is.na(d$ended) && identical(.live_run(r$study_id, home, "ai_api")$what, r$job))
  d
}

# The mark of a job going on: "3 / 12", whether it waits, and the hover text
.ai_job_mark <- function(d, t) {
  waits <- !is.na(d$waiting)
  n <- sprintf("%d / %d", d$n, d$N)
  list(text = if (waits) paste(n, t("Waiting")) else n, waits = waits,
       title = sprintf(t("The AI is working: %d of %d requests done"), d$n, d$N))
}

# Did a job that ended get through all its requests (none broken off, not
# stopped by the user)?
.ai_job_whole <- function(d) identical(d$state, "done") && d$stopped == 0L

# The message of a job that ended: the study, the state, n of N, the results
# by status, why it stopped, and the link to its result
.ai_job_ended_ui <- function(study_id, d, t, link = TRUE) {
  res <- .ai_jobs_results(d, t)
  why <- .ai_jobs_why(d, t)
  whole <- .ai_job_whole(d)
  shiny::div(
    class = "ai-job-ended", `data-job` = d$job,
    shiny::div(class = "d-flex flex-wrap gap-2 align-items-center",
               shiny::strong(sprintf(if (whole) t("%s: the AI send has ended") else t("%s: the AI send stopped before its end"), study_id)), .ai_jobs_badge(d, t)),
    # (a fix is a job for one report: its ID, not "1 / 1")
    shiny::div(paste(c(if (isTRUE(!is.na(d$fix))) d$fix else sprintf("%d / %d", d$n, d$N), if (nzchar(res)) res), collapse = " \u00b7 ")),
    if (!is.null(why)) shiny::div(class = "small", why),
    if (link) shiny::tags$a(href = "#", class = "ai-job-see", `data-study` = study_id, t("See the result")))
}

# The message is read over the tables: nothing shines through it
.ai_job_notice_css <- ".shiny-notification:has(.ai-job-ended) { opacity: 1; }"

# The marks are put on by the page: no list is drawn again for a number.  In
# the list of studies a row is found by its cell's first word, the study ID
# (.study_list_ids(); an ID has no space)
.ai_job_notice_js <- "
$(function() {
  var marks = {tab: null, studies: {}};
  function put(el, m, pre) {
    $(el).children('.ai-job-mark').remove();
    if (!m) return;
    // (a white edge: seen on the row chosen, which is blue too)
    $('<span class=\"ai-job-mark badge border border-white ms-1\"></span>')
      .addClass(m.waits ? 'text-bg-warning' : 'text-bg-primary')
      .attr('title', m.title).text(pre + m.text).appendTo(el);
  }
  function list() {
    $('#studies tbody td:first-child').each(function() {
      $(this).children('.ai-job-mark').remove();
      put(this, marks.studies[$(this).text().trim().split(' ')[0]], 'AI ');
    });
  }
  Shiny.addCustomMessageHandler('ai-job-marks', function(x) {
    marks = {tab: x.tab, studies: {}};
    (x.studies || []).forEach(function(s) { marks.studies[s.id] = s; });
    $('#nav a[data-value=\"ai\"]').each(function() { put(this, marks.tab, ''); });
    list();
  });
  $(document).on('draw.dt', list);
  $(document).on('click', '.ai-job-see', function(e) {
    e.preventDefault();
    Shiny.setInputValue('ai_job_see', $(this).attr('data-study'), {priority: 'event'});
    $(this).closest('.shiny-notification').find('.shiny-notification-close').trigger('click');
  });
});
"

# The server part, in the app's own session.  `open_id()` the study open
# (NULL: none), `jobs()` its jobs as the AI tab holds them, `known(id)` can
# the study be opened, `see(id)` opens it at the result.
#' @noRd
ai_job_notice_server <- function(input, session, t, open_id, jobs, known, see) {
  now <- shiny::reactivePoll(.ai_job_notice_ms, session, checkFunc = .ai_untold_stamp, valueFunc = function() {
    recs <- lapply(.ai_untold(), function(r) c(r, list(d = .ai_untold_job(r))))
    Filter(function(r) !is.null(r$d), recs)
  })
  last <- NULL
  shiny::observe({
    going <- Filter(function(r) r$d$going, now())
    on <- lapply(going, function(r) c(list(id = r$study_id), .ai_job_mark(r$d, t)))
    # (the study open: the AI tab's own list, so the tab's name and its card agree)
    id <- open_id()
    d <- if (!is.null(id)) jobs()
    if (!is.null(d) && nrow(d) && identical(d$state[1L], "running")) {
      on <- c(Filter(function(x) !identical(x$id, id), on), list(c(list(id = id), .ai_job_mark(d[1L, ], t))))
    }
    tab <- Filter(function(x) identical(x$id, id), on)
    x <- list(tab = if (length(tab)) tab[[1L]], studies = unname(on))
    if (identical(x, last)) return()
    last <<- x
    session$sendCustomMessage("ai-job-marks", x)
  })
  shiny::observe({
    ended <- Filter(function(r) !r$d$going, now())
    if (!length(ended)) return()
    # (at the start: once the page has said which tab it shows)
    if (is.null(shiny::isolate(input$nav))) return(shiny::invalidateLater(500, session))
    shiny::isolate(for (r in ended) {
      # (taken by another window: told there)
      if (!isTRUE(suppressWarnings(file.remove(r$file)))) next
      seen <- identical(r$study_id, open_id()) && identical(input$nav, "ai") &&
        isTRUE(input[["ai-step"]] %in% c("requests", "answers"))
      if (seen) next
      # (stays until closed: it is told once)
      shiny::showNotification(
        .ai_job_ended_ui(r$study_id, r$d, t, link = isTRUE(known(r$study_id))), duration = NULL,
        type = if (.ai_job_whole(r$d)) "message" else "warning",
        id = paste0("ai_job_ended_", r$d$job), session = session)
    })
  })
  shiny::observeEvent(input$ai_job_see, {
    id <- input$ai_job_see
    if (is.character(id) && length(id) == 1L && isTRUE(known(id))) see(id)
  })
}
