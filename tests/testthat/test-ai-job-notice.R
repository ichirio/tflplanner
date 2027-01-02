# An AI send seen from the whole app (R/ai_job_notice.R; spec 6-6-1-18-1 to
# -4).  No process, no request: the job's log folder is written here as the
# job's process writes it.

# A study with one job, `state` "running" (this R its process), "starting"
# (no pid yet) or "done", and the home's record of it
notice_study <- function(id, state, done = 2L, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  writeLines(paste("study_id:", id), file.path(d, "study.yml"))
  log <- file.path(d, "ai", "api", "logs", "20261225-100000")
  dir.create(log, recursive = TRUE)
  notice_write(log, id, state, done)
  .ai_untold_put(id, d, basename(log))
  d
}

notice_write <- function(log, id, state, done = 2L) {
  st <- list(job = basename(log), study_id = id, state = if (state == "done") "done" else "running",
             started = "2026-12-25 10:00:00", ended = if (state == "done") "2026-12-25 10:20:00" else NA_character_,
             N = 3L, requests = c("r-1", "r-2", "r-3"))
  if (state == "running") {
    st$pid <- Sys.getpid()
    st$created <- format(.proc_created(Sys.getpid()), digits = 15)
  }
  .ai_api_job_write(log, .ai_api_job_fill(st, c(rep("ok", done), rep(NA, 3L - done)), questions = 0L, cost = 0))
}

notice_server <- function(open, dir = NULL, known = function(id) TRUE) {
  function(input, output, session) {
    session$userData$sent <- list()
    session$userData$notes <- list()
    session$userData$seen <- character()
    session$sendCustomMessage <- function(type, message) {
      if (identical(type, "ai-job-marks")) session$userData$sent <- c(session$userData$sent, list(message))
    }
    session$sendNotification <- function(type, message) {
      if (identical(type, "show")) session$userData$notes <- c(session$userData$notes, list(message))
    }
    ai_job_notice_server(input, session, identity, open_id = function() open,
                         jobs = function() if (!is.null(dir)) tfl_ai_api_jobs(dir), known = known,
                         see = function(id) session$userData$seen <- id)
  }
}

test_that("6-6-1-18-1, -2: n of N for the open study's tab and for each study in the list", {
  local_home()
  a <- notice_study("DMY-001", "running", 2L)
  notice_study("DMY-002", "running", 1L)
  shiny::testServer(notice_server("DMY-001", a), {
    session$setInputs(nav = "outputs")
    m <- session$userData$sent[[length(session$userData$sent)]]
    expect_identical(m$tab$text, "2 / 3")
    expect_identical(stats::setNames(vapply(m$studies, `[[`, "", "text"), vapply(m$studies, `[[`, "", "id"))[
      c("DMY-001", "DMY-002")], c(`DMY-001` = "2 / 3", `DMY-002` = "1 / 3"))
    expect_length(session$userData$notes, 0L)
  })
  # another study open: the tab says nothing of it
  shiny::testServer(notice_server("DMY-003"), {
    session$setInputs(nav = "outputs")
    m <- session$userData$sent[[length(session$userData$sent)]]
    expect_null(m$tab)
    expect_length(m$studies, 2L)
  })
})

test_that("6-6-1-18-3: a job that ends while another screen is open is told, with the link to its result", {
  local_home()
  a <- notice_study("DMY-001", "running", 2L)
  log <- file.path(a, "ai", "api", "logs", "20261225-100000")
  shiny::testServer(notice_server("DMY-002"), {
    session$setInputs(nav = "outputs")
    expect_length(session$userData$notes, 0L)
    notice_write(log, "DMY-001", "done", 3L)
    session$elapse(.ai_job_notice_ms + 100)
    expect_length(session$userData$notes, 1L)
    h <- as.character(session$userData$notes[[1L]]$html)
    expect_match(h, "DMY-001: the AI send has ended", fixed = TRUE)
    expect_match(h, "3 / 3 \u00b7 OK 3", fixed = TRUE)
    expect_match(h, "See the result", fixed = TRUE)
    expect_length(session$userData$sent[[length(session$userData$sent)]]$studies, 0L)
    session$elapse(.ai_job_notice_ms + 100)
    expect_length(session$userData$notes, 1L)
    session$setInputs(ai_job_see = "DMY-001")
    expect_identical(session$userData$seen, "DMY-001")
  })
})

test_that("6-6-1-18-3: the message of a fix names its report", {
  local_home()
  notice_study("DMY-001", "done", 3L)
  d <- .ai_untold_job(.ai_untold()[[1L]])
  d$fix <- "14.3.4.2"
  h <- as.character(.ai_job_ended_ui("DMY-001", d, identity))
  expect_match(h, "14.3.4.2 \u00b7 OK 3", fixed = TRUE)
  expect_no_match(h, "3 / 3", fixed = TRUE)
})

test_that("6-6-1-18-3: with requests broken off, the message counts the finished ones and says it stopped", {
  local_home()
  notice_study("DMY-001", "done", 3L)
  d <- .ai_untold_job(.ai_untold()[[1L]])
  expect_match(as.character(.ai_job_ended_ui("DMY-001", d, identity)), "the AI send has ended", fixed = TRUE)
  st <- .ai_api_job_fill(list(requests = paste0("r-", 1:5)), c("ok", "ok", "warning", "stopped", "stopped"))
  d[c("n", "N", "ok", "warning", "stopped")] <- list(st$n, 5L, 2L, 1L, 2L)
  h <- as.character(.ai_job_ended_ui("DMY-001", d, identity))
  expect_match(h, "the AI send stopped before its end", fixed = TRUE)
  expect_match(h, "3 / 5", fixed = TRUE)
  # stopped by the user, none of them broken off
  d[c("state", "stopped")] <- list("cancelled", 0L)
  expect_match(as.character(.ai_job_ended_ui("DMY-001", d, identity)), "stopped before its end", fixed = TRUE)
})

test_that("6-6-1-18-4: a job that ended while the app was closed is told at the next start, once", {
  local_home()
  notice_study("DMY-001", "done", 3L)
  shiny::testServer(notice_server("DMY-001"), {
    session$setInputs(nav = "study")
    expect_length(session$userData$notes, 1L)
  })
  shiny::testServer(notice_server("DMY-001"), {
    session$setInputs(nav = "study")
    expect_length(session$userData$notes, 0L)
  })
})

test_that("6-6-1-18-3: an end seen on the AI tab's jobs or questions is not told again; a study not in the list has no link", {
  local_home()
  notice_study("DMY-001", "done", 3L)
  shiny::testServer(notice_server("DMY-001"), {
    session$setInputs(`ai-step` = "requests", nav = "ai")
    expect_length(session$userData$notes, 0L)
    expect_length(.ai_untold(), 0L)
  })
  notice_study("DMY-009", "done", 3L)
  shiny::testServer(notice_server("DMY-001", known = function(id) FALSE), {
    session$setInputs(nav = "study")
    expect_no_match(as.character(session$userData$notes[[1L]]$html), "See the result", fixed = TRUE)
  })
})

test_that("6-6-1-18-3: a job just started, its process not yet written in its log, has not ended", {
  local_home()
  a <- notice_study("DMY-001", "starting", 0L)
  expect_false(.ai_untold_job(.ai_untold()[[1L]])$going)
  px <- list(get_pid = function() Sys.getpid())
  .record_run(px, list(meta = list(study_id = "DMY-001"), path = a), "20261225-100000", kind = "ai_api")
  expect_true(.ai_untold_job(.ai_untold()[[1L]])$going)
})

test_that("6-6-1-18-3: a study in a long folder with spaces is found again from its record", {
  local_home()
  d <- file.path(withr::local_tempdir(), "One Drive - Example Pharma", strrep("a", 70), "DMY 001")
  .ai_untold_put("DMY-001", d, "20261225-100000")
  expect_identical(.ai_untold()[[1L]]$path, d)
})
