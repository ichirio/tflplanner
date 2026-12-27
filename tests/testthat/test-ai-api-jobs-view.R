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
    expect_match(h, "could not be fixed 1", fixed = TRUE)
    # the cost: tfl_ai_api_jobs()'s, from run.csv
    expect_match(h, "0.75", fixed = TRUE)
    expect_match(h, "ai/api/logs/20261218-100000", fixed = TRUE)
    expect_match(h, "After 20261217-090000", fixed = TRUE)
    # read only: no button to send or stop, the lines for R
    expect_no_match(h, "<button", fixed = TRUE)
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
  expect_match(h, "rest = TRUE", fixed = TRUE)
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
