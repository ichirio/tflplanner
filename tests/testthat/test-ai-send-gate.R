# A subject's ID of the study's data never goes out (06-ai.md 6-6-4-3-2):
# the whole body is looked at where it is sent, whatever file or part of the
# app put the text there; nothing is sent, and the file and line are said
# (.ai_send_gate(), R/ai_subjects.R).  Fictional study and IDs, no network.

skip_on_cran()

# the fictional study with IDs of its own in the data
gate_study <- function(env = parent.frame()) {
  d <- api_study(env)
  f <- file.path(d, "adam", "adsl.xpt")
  a <- as.data.frame(haven::read_xpt(f))
  a$SUBJID <- sprintf("%04d", seq_len(nrow(a)) + 1000L)
  a$USUBJID <- paste0("ZZTEST-77-", a$SUBJID)
  haven::write_xpt(a, f)
  d
}
gate_id <- "ZZTEST-77-1003"
gate_put <- function(d, rel, text) {
  f <- file.path(d, rel)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  old <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  writeLines(enc2utf8(c(old, text)), f, useBytes = TRUE)
  length(old) + 1L
}
gate_error <- function(expr) tryCatch(suppressMessages(expr), error = function(e) e)

test_that("whatever file of the message holds a subject's ID: nothing is sent, and its line is named", {
  local_api_run_home()
  d <- gate_study()
  seen <- local_api_mock(list(`demographics-1` = list(api_reply("x")), `ae-1` = list(api_reply("x"))))
  conn <- .ai_api_connection_get("claude")
  gate_put(d, "ai/decisions.md", "")
  gate_put(d, "ai/spec/outputs/T-14-1-1.yml", "")
  q <- tfl_ai_requests(d)
  body <- .ai_api_first_bodies(d, conn, q, "medium", 100L)
  # (the study as it is: nothing to say)
  expect_true(.ai_send_gate(d, body))
  text <- unlist(lapply(body, function(b) c(lapply(b$system, `[[`, "text"),
                                            lapply(b$messages, function(m) lapply(m$content, `[[`, "text")))))
  files <- unique(regmatches(text, gregexpr("(?m)^=== FILE: .*(?= ===$)", text, perl = TRUE)) |> unlist())
  files <- sub("^=== FILE: ", "", files)
  expect_true(all(c("AGENTS.md", "decisions.md", "spec/outputs/T-14-1-1.yml") %in% files))
  for (f in files) {
    rel <- file.path("ai", f)
    was <- readBin(file.path(d, rel), "raw", 1e7)
    n <- gate_put(d, rel, paste("Subject", gate_id, "is left out."))
    e <- gate_error(.ai_send_gate(d, .ai_api_first_bodies(d, conn, q, "medium", 100L)))
    expect_s3_class(e, "tflplanner_ai_api_error")
    expect_identical(e$stage, "subject")
    expect_match(conditionMessage(e), sprintf("%s line %d", rel, n), fixed = TRUE, info = f)
    expect_no_match(conditionMessage(e), gate_id, fixed = TRUE)
    writeBin(was, file.path(d, rel))
  }
  expect_length(seen$calls, 0L)
})

test_that("a send, a count, a question and a later round are refused at the one place all go through", {
  local_api_run_home()
  d <- gate_study()
  n <- gate_put(d, "ai/decisions.md", paste("Left out:", gate_id))
  seen <- local_api_mock(list(`demographics-1` = list(api_reply("x")), `ae-1` = list(api_reply("x"))))
  where <- sprintf("ai/decisions.md line %d", n)
  for (f in list(function() tfl_ai_api_run(d, connection = "claude"),
                 function() tfl_ai_api_run(d, connection = "claude", dry_run = TRUE, count_tokens = TRUE),
                 function() tfl_ai_api_start(d, connection = "claude"))) {
    expect_match(conditionMessage(gate_error(f())), where, fixed = TRUE)
  }
  expect_length(seen$calls, 0L)
  # (nothing sent by a dry run: it says what it would send, and goes on)
  expect_s3_class(gate_error(tfl_ai_api_run(d, connection = "claude", dry_run = TRUE)), "tfl_ai_api_run")
  # no job was made of the refused start
  expect_identical(nrow(tfl_ai_api_jobs(d)), 0L)

  # a later round: the ID comes into the talk after the first send
  unlink(file.path(d, "ai", "decisions.md"))
  bad <- sub("method: continuous", "method: nonsense_method", api_study_cache$good[["T-14-1-1"]], fixed = TRUE)
  seen <- local_api_mock(list(`demographics-1` = list(
    api_reply(paste0(draft_reply("T-14-1-1", bad), "\nSubject ", gate_id, " has no age.")))))
  r <- suppressMessages(tfl_ai_api_run(d, "demographics-1", connection = "claude"))
  expect_length(seen$calls, 1L)
  expect_identical(r$status, "stopped")
  expect_match(r$reason, "^Nothing was sent: ")
  expect_no_match(paste(unlist(lapply(list.files(attr(r, "log_dir"), "error[.]txt$", full.names = TRUE), readLines)),
                        collapse = " "), gate_id, fixed = TRUE)
  expect_match(as.character(.ai_jobs_reason(r$reason, function(x) tr(x, "ja"))), "\u9001\u4fe1\u3057\u3066\u3044\u307e\u305b\u3093")
})

test_that("a sender must say which study its text is of", {
  expect_error(.ai_api_send("x", list(model = "x")), "study_dir")
  expect_error(.ai_api_count(list(endpoint = "x"), list(model = "x")), "study_dir")
})

test_that("what names a subject and what is a number or another name", {
  ids <- c("ABC-01-001", "001", "1001", "1002", "24", "N-7731")
  hit <- function(x) length(.ai_id_lines(x, ids)) > 0L
  for (x in c("Leave out ABC-01-001.", "(ABC-01-001)", "subject 1001 has two records", "Subject ID: 1002",
              "patient no. 1001", "USUBJID = 1001", "SUBJID == \"1002\"", "\u88ab\u9a13\u8005 1001 \u3092\u9664\u304f",
              "\u88ab\u9a13\u8005ID\uff1a1002", "exclude 001 here", "N-7731")) {
    expect_true(hit(x), info = x)
  }
  for (x in c("The study ABC-001", "p <0.001", "p < 0.0010", "version 1.001", "ABC-01-0012", "N = 1001",
              "1001 subjects", "subjects 24 weeks", "2026-12-27", "table 14.1.1.001", "subject 1001.5", "XN-7731A",
              "within 24 h", "1002 rows", "")) {
    expect_false(hit(x), info = x)
  }
  expect_identical(.ai_id_lines("a\nb\nABC-01-001\nc\nsubject 1001", ids), c(3L, 5L))
})
