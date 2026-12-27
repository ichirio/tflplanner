# On the Japanese screen no refusal of the AI's send path is English only:
# a send, a question to the AI, a mend.  The errors are the functions' own;
# no request leaves the PC (the transport is a mock) and no process starts.

ja <- function(x) tr(x, "ja")
# (four English words in a row: a sentence left as it was)
english <- "([A-Za-z']+ ){3}[A-Za-z']+"
step0 <- "\u300c0 AI \u306e\u8a2d\u5b9a\u300d"

said <- function(expr) conditionMessage(expect_error(expr))
expect_japanese <- function(m) {
  out <- .error_view(m, ja)
  expect_false(grepl(english, out), info = out)
  expect_identical(grepl("0 AI settings", m, fixed = TRUE), grepl(step0, out, fixed = TRUE), info = out)
  expect_identical(.error_view(m, identity), m)
}

refusal_study <- function(connection = NULL, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  writeLines(c("study_id: DMY-001", if (!is.null(connection)) c("ai:", paste0("  connection: ", connection))),
             file.path(d, "study.yml"))
  d
}

test_that("a study with no connection, or one that is not the person's: said in Japanese", {
  local_home()
  local_api_run_home()
  m <- said(tfl_ai_api_start(refusal_study()))
  expect_match(m, "names no AI API connection", fixed = TRUE)
  expect_japanese(m)
  m <- said(tfl_ai_api_start(refusal_study("somebody.else")))
  expect_match(m, "is not among your connections", fixed = TRUE)
  expect_japanese(m)
  m <- said(tfl_ai_api_start(refusal_study(), connection = "gone.one"))
  expect_match(m, "There is no AI API connection named", fixed = TRUE)
  expect_japanese(m)
})

test_that("no requests, a send going on, a report or a question that is not there: said in Japanese", {
  local_home()
  local_api_run_home()
  d <- refusal_study("claude")
  m <- said(suppressMessages(tfl_ai_api_start(d)))
  expect_match(m, "no AI requests", fixed = TRUE)
  expect_japanese(m)
  m <- said(tfl_ai_api_start(d, fix = "14.3.4.2", dry_run = TRUE))
  expect_identical(m, "No AI request has the report 14.3.4.2.")
  expect_japanese(m)
  expect_match(.error_view(m, ja), "14.3.4.2", fixed = TRUE)
  expect_japanese(said(tfl_ai_api_ask(d, "Q1")))
  expect_japanese(said(tfl_ai_api_draft_back(d, "14.1.1")))
  testthat::local_mocked_bindings(.live_run = function(...) list(started = "2026-12-27 10:00:00"))
  m <- said(tfl_ai_api_start(d))
  expect_match(m, "is going on", fixed = TRUE)
  expect_japanese(m)
})

test_that("a send with no key, or stopped by the transport: the stored reason is said in Japanese", {
  local_home()
  local_api_run_home()
  conn <- .ai_api_connection_get("claude")
  expect_japanese(said(.ai_api_fail_no_key(conn)))
  fail <- function(res) {
    withr::local_options(tflplanner.ai_api_transport = function(connection, body) res)
    said(.ai_api_send(conn, list(), NULL))
  }
  for (res in list(list(error = "curl.err"), list(), list(timeout = TRUE, error = "curl.err"),
                   list(timeout = TRUE), list(status = 418L))) {
    m <- fail(res)
    expect_japanese(m)
    # as a job keeps it, and as its row and the questions' card show it
    job <- list(why = "other", reason = paste0("API error: ", m, "; the checked drafts kept"), stopped = 1L,
                state = "done")
    out <- .ai_jobs_why(job, ja)
    expect_false(grepl(english, out), info = out)
    expect_identical(.ai_jobs_why(job, identity), job$reason)
  }
  m <- paste(fail(list(timeout = TRUE)),
             "Stopped: the same request timed out again after the wait (the service is slow; the network is there).")
  expect_japanese(m)
})

test_that("Ask the AI: what refused it, and the app's own words in a reply, in Japanese", {
  local_home()
  local_api_run_home()
  m <- "study.yml names no AI API connection (ai: connection): choose a connection again in the AI tab's \"0 AI settings\"."
  out <- .ai_ask_error_words(list(stage = "other", message = m), NULL, ja)
  expect_false(grepl(english, out), info = out)
  expect_match(out, step0, fixed = TRUE)
  # (the connection gone since the try)
  out <- .ai_ask_error_words(list(stage = "auth", status = 401L, message = "x"), NULL, ja)
  expect_false(grepl(english, out), info = out)
  for (r in c("(The AI refused to reply.)", "(The AI gave no text.)",
              "abc\n\n(The reply reached the length limit and is cut.)")) {
    expect_false(grepl(english, .ai_ask_reply_words(r, ja)), info = r)
    expect_identical(.ai_ask_reply_words(r, identity), r)
  }
})

test_that("every listed error has a Japanese text, and is said by its own template", {
  for (tp in .error_templates) {
    jp <- ja(tp)
    expect_false(identical(jp, tp), info = tp)
    n <- lengths(regmatches(tp, gregexpr("%s", tp, fixed = TRUE)))
    # (names with dots, as report ids and files have)
    args <- as.list(sprintf("a%d.1.yml", seq_len(n)))
    m <- do.call(sprintf, c(list(tp), args))
    expect_identical(.error_view(m, ja), do.call(sprintf, c(list(jp), args)), info = tp)
  }
})
