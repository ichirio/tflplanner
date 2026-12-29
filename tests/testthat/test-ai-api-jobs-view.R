# The AI tab's API sends, read only (R/ai_api_jobs_ui.R; spec 6-6-1-18):
# the jobs tfl_ai_api_jobs() lists, an empty study, and the poll that reads
# them again only when a job's files changed.  No process, no request.

# A study with one job in its logs folder, as the job's process writes it
# (as in test-ai-api-job.R): `state`, the requests' status, a run.csv
jobs_view_study <- function(state = "done", after = NA_character_, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  writeLines("study_id: DMY-001", file.path(d, "study.yml"))
  log <- file.path(d, "ai", "api", "logs", "20261218-100000")
  dir.create(log, recursive = TRUE)
  st <- .ai_api_job_fill(list(job = basename(log), study_id = "DMY-001", state = state,
                              started = "2026-12-18 10:00:00",
                              ended = if (state == "done") "2026-12-18 10:20:00" else NA_character_,
                              N = 3L, requests = c("r-1", "r-2", "r-3"), after = after),
                         c("ok", "warning", if (state == "done") "could_not_fix" else NA),
                         questions = 2L, cost = 0.5)
  .ai_api_job_write(log, st)
  utils::write.csv(data.frame(request = c("r-1", "r-2"), cost_usd = c("0.25", "0.5")),
                   file.path(log, "run.csv"), row.names = FALSE)
  d
}

jobs_view_server <- function(dir) {
  function(input, output, session) {
    p <- shiny::reactiveVal(dir)
    session$userData$jobs <- ai_api_jobs_server(input, output, session, path = p, t = identity)
  }
}

test_that("6-6-1-18, 6-6-1-18-5: a job's row -- start, state, n of N, results, questions, cost, log folder, the job it follows -- and the R lines", {
  local_home()
  d <- jobs_view_study("done", after = "20261217-090000")
  shiny::testServer(jobs_view_server(d), {
    h <- as.character(output$api_jobs$html)
    expect_match(h, "API sends (tfl_ai_api_jobs)", fixed = TRUE)
    expect_match(h, "12-18 10:00", fixed = TRUE)
    expect_match(h, ">done<", fixed = TRUE)
    expect_match(h, "3 / 3", fixed = TRUE)
    expect_match(h, "OK 1", fixed = TRUE)
    expect_match(h, "WARNING 1", fixed = TRUE)
    expect_match(h, "1 to finish in step 3", fixed = TRUE)
    # the cost: tfl_ai_api_jobs()'s, from run.csv
    expect_match(h, "0.75", fixed = TRUE)
    expect_match(h, "ai/api/logs/20261218-100000", fixed = TRUE)
    expect_match(h, "After 20261217-090000", fixed = TRUE)
    # no requests written here: the send is off, with the reason; no stop; the lines for R
    expect_match(h, "No requests yet", fixed = TRUE)
    expect_no_match(h, "Stop the send", fixed = TRUE)
    expect_match(h, "tfl_ai_api_stop(", fixed = TRUE)
    expect_match(h, "tfl_ai_api_start(", fixed = TRUE)
  })
})

test_that("6-6-1-18: a job whose process is gone shows stopped, never running", {
  local_home()
  d <- jobs_view_study("running")
  shiny::testServer(jobs_view_server(d), {
    h <- as.character(output$api_jobs$html)
    expect_match(h, ">stopped<", fixed = TRUE)
    expect_no_match(h, ">running<", fixed = TRUE)
    expect_match(h, "2 / 3", fixed = TRUE)
  })
})

test_that("a study with no API send: one line, no table", {
  local_home()
  d <- withr::local_tempdir()
  writeLines("study_id: DMY-001", file.path(d, "study.yml"))
  shiny::testServer(jobs_view_server(d), {
    h <- as.character(output$api_jobs$html)
    expect_match(h, "No API send for this study yet.", fixed = TRUE)
    expect_no_match(h, "<table", fixed = TRUE)
  })
})

test_that("the poll reads the jobs again only when a job's files changed", {
  local_home()
  d <- jobs_view_study("done")
  shiny::testServer(jobs_view_server(d), {
    jv <- session$userData$jobs
    h0 <- as.character(output$api_jobs$html)
    n0 <- jv$reads()
    expect_identical(n0, 1L)
    # nothing changed: polled, not read, not drawn again
    for (i in 1:3) session$elapse(.ai_jobs_poll_ms + 10)
    expect_identical(jv$reads(), n0)
    expect_identical(as.character(output$api_jobs$html), h0)
    # the job's state written again: read once, the row follows
    log <- file.path(d, "ai", "api", "logs", "20261218-100000")
    st <- .ai_api_job_read(log)
    st$questions <- 5L
    Sys.sleep(1.1)
    .ai_api_job_write(log, st)
    session$elapse(.ai_jobs_poll_ms + 10)
    expect_identical(jv$reads(), n0 + 1L)
    expect_identical(jv$jobs()$questions, 5L)
    session$elapse(.ai_jobs_poll_ms + 10)
    expect_identical(jv$reads(), n0 + 1L)
  })
})

test_that("the job's folder opens from its row; a name not in the list opens nothing", {
  local_home()
  d <- jobs_view_study("done")
  opened <- character()
  withr::local_options(tflplanner.open_folder = function(p) opened <<- c(opened, p))
  shiny::testServer(jobs_view_server(d), {
    invisible(output$api_jobs)
    session$setInputs(api_job_open = "20261218-100000")
    session$setInputs(api_job_open = "../elsewhere")
  })
  expect_length(opened, 1L)
  expect_match(opened, "20261218-100000$")
})

# the buttons: tfl_ai_api_start() / _stop() as they are, only the job's
# process mocked (nothing is sent)
jobs_send_study <- function(env = parent.frame()) {
  local_api_run_home(env)
  d <- api_study(env)
  tfl_ai_api_study_connection_set(d, "claude")
  d
}

test_that("Send: off without a connection or requests, else a dialog first; one job for two clicks; stop while it runs", {
  local_home()
  d <- jobs_send_study()
  spawned <- 0L
  withr::defer(for (x in pxs) x$kill())
  pxs <- list()
  local_mocked_bindings(.ai_api_job_spawn = function(log, study_dir) {
    spawned <<- spawned + 1L
    px <- processx::process$new(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", "Sys.sleep(60)"))
    st <- .ai_api_job_read(log)
    st$pid <- px$get_pid()
    st$created <- format(.proc_created(st$pid), digits = 15)
    .ai_api_job_write(log, st)
    pxs[[length(pxs) + 1L]] <<- px
    px
  })
  shiny::testServer(jobs_view_server(d), {
    h <- as.character(output$api_jobs$html)
    expect_match(h, "Send to the AI (tfl_ai_api_start)", fixed = TRUE)
    expect_no_match(h, "disabled", fixed = TRUE)
    # Send without the dialog's button: nothing goes out
    session$setInputs(api_send_go = 1L)
    expect_identical(spawned, 0L)
    session$setInputs(api_send = 1L)
    expect_identical(spawned, 0L)
    suppressMessages(session$setInputs(api_send_go = 2L))
    session$setInputs(api_send_go = 3L)
    expect_identical(spawned, 1L)
    d1 <- session$userData$jobs$jobs()
    expect_identical(nrow(d1), 1L)
    expect_identical(d1$state, "running")
    h <- as.character(output$api_jobs$html)
    expect_match(h, "disabled", fixed = TRUE)
    expect_match(h, "A send is going on.", fixed = TRUE)
    suppressMessages(session$setInputs(api_stop = 1L))
    expect_identical(session$userData$jobs$jobs()$state, "cancelled")
    # what the stopped job left can be sent
    expect_match(as.character(output$api_jobs$html), "Send the rest (rest = TRUE)", fixed = TRUE)
  })
})

test_that("Send is off, with the reason, for a study without a connection", {
  local_home()
  local_api_run_home()
  d <- api_study()
  shiny::testServer(jobs_view_server(d), {
    h <- as.character(output$api_jobs$html)
    expect_match(h, "No connection is chosen for this study yet.", fixed = TRUE)
    expect_match(h, "disabled", fixed = TRUE)
    session$setInputs(api_send = 1L, api_send_go = 1L)
    expect_identical(nrow(session$userData$jobs$jobs()), 0L)
  })
})

test_that("the dialog: how many requests, where to, what is sent, and that a second send costs again", {
  can <- list(n = 6L, conn = list(name = "claude", model = "m-1"), before = TRUE, rest = "r-1")
  h <- as.character(.ai_jobs_modal(can, FALSE, identity, identity))
  for (x in c("Requests: 6", "Connection: claude (model m-1)", "The API is sent:", "It costs once more")) {
    expect_match(h, x, fixed = TRUE)
  }
  h <- as.character(.ai_jobs_modal(can, TRUE, identity, identity))
  expect_match(h, "Requests: 1", fixed = TRUE)
  expect_no_match(h, "It costs once more", fixed = TRUE)
})

# A job that came to its end with requests stopped: r-1 OK, r-2 and r-3
# stopped (`reason`), job.json as the job's process writes it
jobs_stopped_study <- function(status, reason, env = parent.frame()) {
  d <- jobs_view_study("done", env = env)
  log <- file.path(d, "ai", "api", "logs", "20261218-100000")
  st <- .ai_api_job_fill(.ai_api_job_read(log), status, questions = 0L, cost = 0.25)
  st$why <- .ai_api_job_why(data.frame(status = status, reason = reason))
  .ai_api_job_write(log, st)
  d
}

test_that("6-6-1-13-1, 6-6-1-18: a send that ended with requests stopped is not 'done'; the reason stands under its row", {
  local_home()
  expired <- paste0("error: The connection \"sso\" stopped at: the AWS keys have expired (HTTP 403). ",
                    "Take new ones from the AWS access portal and put them in again: the keyring.")
  d <- jobs_stopped_study(c("ok", "stopped", "stopped"), c("", expired, expired))
  j <- tfl_ai_api_jobs(d)
  expect_identical(j$why, "expired")
  expect_identical(j$reason, expired)
  ja <- function(x) tr(x, "ja")
  h <- as.character(.ai_jobs_table(j, d, shiny::NS("ai"), ja))
  expect_match(h, "一部中断", fixed = TRUE)
  expect_match(h, "text-bg-warning", fixed = TRUE)
  expect_no_match(h, "text-bg-success", fixed = TRUE)
  expect_match(h, "AWS のキーの有効期限が切れています", fixed = TRUE)
  expect_match(h, "「残りを送る」", fixed = TRUE)
  expect_no_match(h, "The connection", fixed = TRUE)
  # nothing got through: "stopped"; another reason: the error file's sentence
  d2 <- jobs_stopped_study(rep("stopped", 3L), c("error: timed out after 600 s", "", ""))
  j2 <- tfl_ai_api_jobs(d2)
  expect_identical(j2$why, "other")
  h2 <- as.character(.ai_jobs_table(j2, d2, shiny::NS("ai"), identity))
  expect_match(h2, ">stopped<", fixed = TRUE)
  expect_no_match(h2, "partly stopped|>done<")
  expect_match(h2, "error: timed out after 600 s", fixed = TRUE)
  # a job with nothing stopped: as before, no line under it
  j3 <- tfl_ai_api_jobs(jobs_view_study("done"))
  expect_true(is.na(j3$why) && is.na(j3$reason))
  h3 <- as.character(.ai_jobs_table(j3, d, shiny::NS("ai"), identity))
  expect_match(h3, ">done<", fixed = TRUE)
  expect_no_match(h3, "ai-jobs-why-row", fixed = TRUE)
})

test_that("a rest to send: 'Send the rest' is the filled button, 'Send to the AI' the outlined one", {
  can <- list(n = 6L, conn = list(name = "sso"), before = TRUE, runs = FALSE, rest = character(), why = "")
  tag <- function(id) regmatches(h, regexpr(sprintf("<button[^>]*id=\"ai-%s\"[^>]*>", id), h))
  h <- as.character(.ai_jobs_buttons(can, shiny::NS("ai"), identity))
  expect_match(tag("api_send"), "btn-primary", fixed = TRUE)
  expect_no_match(tag("api_send"), "btn-outline-primary", fixed = TRUE)
  expect_no_match(h, "api_rest", fixed = TRUE)
  can$rest <- c("r-2", "r-3")
  h <- as.character(.ai_jobs_buttons(can, shiny::NS("ai"), identity))
  expect_match(tag("api_rest"), "btn-primary", fixed = TRUE)
  expect_no_match(tag("api_rest"), "btn-outline-primary", fixed = TRUE)
  expect_match(tag("api_send"), "btn-outline-primary", fixed = TRUE)
})

test_that("the reason line stands under the newest job alone; the last of a chain carries its own", {
  local_home()
  expired <- "error: The connection \"sso\" stopped at: the AWS keys have expired (HTTP 403)."
  d <- withr::local_tempdir()
  writeLines("study_id: DMY-001", file.path(d, "study.yml"))
  job <- function(name, status, reason = NULL, after = NA_character_, state = "done") {
    log <- file.path(d, "ai", "api", "logs", name)
    dir.create(log, recursive = TRUE, showWarnings = FALSE)
    st <- .ai_api_job_fill(list(job = name, study_id = "DMY-001", state = state, started = "2026-12-24 10:00:00",
                                ended = "2026-12-24 10:20:00", N = length(status),
                                requests = paste0("r-", seq_along(status)), after = after), status)
    if (!is.null(reason)) st$why <- .ai_api_job_why(data.frame(status = status, reason = reason))
    .ai_api_job_write(log, st)
  }
  lines <- function() {
    j <- tfl_ai_api_jobs(d)
    h <- as.character(.ai_jobs_table(j, d, shiny::NS("ai"), identity))
    list(n = lengths(regmatches(h, gregexpr("ai-jobs-why-row", h, fixed = TRUE))), h = h, j = j)
  }
  A <- "20261224-100000"; B <- "20261224-110000"; C <- "20261224-120000"
  job(A, c("ok", "ok", rep("stopped", 4L)), c("", "", rep(expired, 4L)))
  expect_identical(lines()$n, 1L)
  # B after A, done: no line at all; A keeps its state and counts
  job(B, rep("ok", 4L), after = A)
  x <- lines()
  expect_identical(x$n, 0L)
  expect_match(x$h, "partly stopped", fixed = TRUE)
  expect_match(x$h, "OK 2 \u00b7 stopped 4", fixed = TRUE)
  # B running (its process is gone here, so it reads stopped; no reason of its own): none under A
  job(B, c("ok", NA, NA, NA), after = A, state = "running")
  expect_identical(lines()$n, 0L)
  # B stopped too: only B's row carries the reason
  job(B, c("ok", rep("stopped", 3L)), c("", rep(expired, 3L)), after = A)
  x <- lines()
  expect_identical(x$n, 1L)
  rows <- strsplit(x$h, "<tr", fixed = TRUE)[[1L]]
  at <- function(p) grep(p, rows, fixed = TRUE)
  expect_identical(at("ai-jobs-why-row"), at(paste0("data-job=\"", B, "\"")) + 1L)
  # a chain A, B, C: C done -> none; C stopped -> under C alone
  job(C, rep("ok", 3L), after = B)
  expect_identical(lines()$n, 0L)
  job(C, c("ok", "stopped", "stopped"), c("", "error: timed out", ""), after = B)
  x <- lines()
  expect_identical(x$n, 1L)
  rows <- strsplit(x$h, "<tr", fixed = TRUE)[[1L]]
  expect_identical(grep("ai-jobs-why-row", rows, fixed = TRUE), grep(paste0("data-job=\"", C, "\""), rows, fixed = TRUE) + 1L)
  expect_match(x$h, "error: timed out", fixed = TRUE)
  # a later send that goes on from none (everything sent again): the line is under it alone,
  # the older rows keep their state without one
  D <- "20261224-130000"
  job(D, c("ok", "stopped"), c("", expired))
  x <- lines()
  expect_identical(x$n, 1L)
  rows <- strsplit(x$h, "<tr", fixed = TRUE)[[1L]]
  expect_identical(grep("ai-jobs-why-row", rows, fixed = TRUE), grep(paste0("data-job=\"", D, "\""), rows, fixed = TRUE) + 1L)
  # the newest with stopped requests and no "why" (written by an older version): no line, no error
  job("20261224-140000", c("ok", "stopped"))
  x <- lines()
  expect_identical(x$n, 0L)
  expect_true(is.na(x$j$why[x$j$job == "20261224-140000"]))
})

test_that("the end of a send is told once: when a running job is over, not when a study is opened or while one is just starting", {
  local_home()
  d <- jobs_view_study("done")
  log <- file.path(d, "ai", "api", "logs", "20261218-110000")
  dir.create(log)
  # (alive: this R's own process)
  st <- list(job = basename(log), study_id = "DMY-001", state = "running", N = 1L, requests = "r-1", pid = Sys.getpid(),
             created = format(.proc_created(Sys.getpid()), digits = 15))
  .ai_api_job_write(log, .ai_api_job_fill(st, NA))
  test_frame <- environment()  # (what is made inside testServer() is undone with this test)
  shiny::testServer(jobs_view_server(d), {
    jv <- session$userData$jobs
    invisible(output$api_jobs)
    expect_identical(jv$ended(), 0L)
    st$state <- "done"
    st$ended <- "2026-12-18 11:05:00"
    .ai_api_job_write(log, .ai_api_job_fill(st, "ok"))
    session$elapse(.ai_jobs_poll_ms + 10)
    expect_identical(jv$ended(), 1L)
    for (i in 1:3) session$elapse(.ai_jobs_poll_ms + 10)
    expect_identical(jv$ended(), 1L)
    # another study with a job that was over before: read when it is opened, no end of a send
    p(jobs_view_study("done", env = test_frame))
    session$flushReact()
    expect_identical(jv$ended(), 1L)
  })
  # (its process has not written its pid yet: not over)
  j <- data.frame(job = c("b", "a"), state = "stopped", ended = c(NA, "2026-12-18 10:20:00"))
  local_mocked_bindings(.live_run = function(...) list(what = "b"))
  expect_identical(.ai_jobs_over(d, j), "a")
  local_mocked_bindings(.live_run = function(...) NULL)
  expect_identical(.ai_jobs_over(d, j), c("b", "a"))
})
