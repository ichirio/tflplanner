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

test_that("an ID written another way than in the data is one: any case, spaces, no study before it", {
  ids <- c("ZZTEST-77-1003", "ZZTEST-77-1004", "ZZTEST-78-S011", "ZZTEST-78-S012")
  hit <- function(x, i = ids) length(.ai_id_lines(x, i)) > 0L
  for (x in c("zztest-77-1003", "ZZTEST 77 1003", "ZZTEST - 77 - 1003", "ZZTEST771003", "zztest_77_1003", "ZZTEST/77/1003",
              "Leave out 77-1003.", "subject 1003", "SUBJECT NO. 1003", "(the first: 1003)", "the first is 1003",
              "only S011", "s012 is out", "78-S011")) {
    expect_true(hit(x), info = x)
  }
  for (x in c("the study ZZTEST-77", "ZZTEST-77-10031", "visit 77", "1003 records", "N = 1003", "the first 1003 rows",
              "177-1003", "2026-77-1003", "S0111", "the shape XS011Y", "\u88ab\u9a13\u8005 1003 \u4eba\u306e\u3046\u3061")) {
    expect_false(hit(x), info = x)
  }
  # one last part for every subject names none
  expect_false(hit("part S011", c("ZZ-101-S011", "ZZ-102-S011")))
  # what stops a send is what is taken out of a message, all of it
  said <- c("line one\nzztest 77 1003, then 77-1004; subject 1003 and (the first: 1004)", "ZZTEST-77-1003ZZTEST-77-1004")
  out <- .ai_no_subjects(said, list(subject = ids, all = ids))
  expect_identical(out[1L], "line one\n<subject>, then <subject>; subject <subject> and (the first: <subject>)")
  expect_length(.ai_id_lines(out[1L], ids), 0L)
})

# texts of tflspec that name a subject (a finding of the check, a stop of a
# run), and the same with the ID in other forms
gate_said <- function(id = gate_id) c(
  sprintf("The header N and the analysis AGE differ for a subject: %s is in \"Placebo\" there and in \"High Dose\" here.", id),
  sprintf("Each subject must be in one group (the first: %s).", id),
  sprintf("Each subject must have one record for each visit; the first is %s.", id),
  sprintf("lab_grade_shift(): records without a grade. The first: subject %s, PARAMCD ALT", id))

test_that("a finding or a run error that names a subject goes without the ID, through every way; the send goes on", {
  local_api_run_home()
  d <- gate_study()
  ids <- .ai_subject_ids(d)$subject
  for (id in c(gate_id, "zztest-77-1003", "ZZTEST 77 1003", "77-1003", "1003")) {
    for (quoted in c(TRUE, FALSE)) {
      out <- .ai_gate(d)(gate_said(id), quoted = quoted)
      expect_true(all(grepl("<subject>", out, fixed = TRUE)), info = id)
      expect_length(.ai_id_lines(out, ids), 0L)
    }
  }
  # "Send to the AI to mend": the findings, by the button's own way
  tfl_ai_api_study_connection_set(d, "claude")
  gate_put(d, "ai/spec/outputs/T-14-1-1.yml", bad_yml("T-14-1-1"))
  x <- suppressMessages(tfl_ai_api_start(d, fix = "T-14-1-1", findings = paste(gate_said(), collapse = "\n"), dry_run = TRUE))
  expect_match(x$text, "(the first: <subject>)", fixed = TRUE)
  conn <- .ai_api_connection_get("claude")
  fx <- .ai_api_fix(d, "T-14-1-1", NULL, paste(gate_said(), collapse = "\n"))
  q <- tfl_ai_requests(d)
  expect_true(.ai_send_gate(d, .ai_api_first_bodies(d, conn, q[q$request == "demographics-1", ], "medium", 100L, fix = fx)))
  # an instruction with one in it is the person's: refused, nothing changed in it
  e <- gate_error(tfl_ai_api_start(d, fix = "T-14-1-1", findings = "x", instruction = paste("Leave out", gate_id)))
  expect_identical(e$stage, "subject")
  expect_match(conditionMessage(e), "in the text you typed", fixed = TRUE)
  unlink(file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml"))

  # the repair of a run that stops with such a text (what the next round is
  # sent), its log and the list the app shows
  out <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  writeLines(api_study_cache$good[["T-14-1-1"]], out)
  testthat::local_mocked_bindings(.ai_review_write = function(...) stop(gate_said()[2L], call. = FALSE))
  r <- suppressMessages(tfl_ai_run(d, requests = "demographics-1"))
  expect_match(r$reports$rtf_problem[r$reports$output_id == "T-14-1-1"], "(the first: <subject>)", fixed = TRUE)
  made <- list.files(file.path(d, "ai"), "[.](md|csv|log|txt)$", recursive = TRUE, full.names = TRUE)
  text <- vapply(made, function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), "")
  expect_true(any(grepl("(the first: <subject>)", text[grepl("/repairs/", made)], fixed = TRUE)))
  expect_false(any(grepl(gate_id, text, fixed = TRUE)))
})

test_that("a question to the AI with a subject's ID is refused, its words left as they are", {
  local_api_run_home()
  d <- gate_study()
  e <- gate_error(.ai_api_ask_text(d, "Is zztest-77-1003 in the SAF?"))
  expect_identical(e$stage, "subject")
  expect_match(.error_view(conditionMessage(e), function(x) tr(x, "ja")), "\u9001\u4fe1\u3057\u3066\u3044\u307e\u305b\u3093")
  # its places too, each in the page's language
  m <- "Nothing was sent: a subject's ID of the study's data is in what would go to the AI. Take it out and send again: ai/decisions.md line 18; the text of this message."
  ja <- .error_view(m, function(x) tr(x, "ja"))
  expect_match(ja, "ai/decisions.md 18 \u884c\u76ee; \u3053\u306e\u9001\u4fe1\u306e\u6587\u3002?", perl = TRUE)
  expect_no_match(ja, " line |the text")
  expect_identical(.error_view(m), m)
  expect_identical(.ai_api_ask_text(d, " Is the SAF right? "), "Is the SAF right?")
})

test_that("a dataset that cannot be read: said by name, sent only when the person said so; none readable: not sent", {
  local_api_run_home()
  d <- gate_study()
  seen <- local_api_mock(list(`demographics-1` = list(api_reply("x")), `ae-1` = list(api_reply("x"))))
  expect_identical(.ai_subject_ids(d)$unread, character())
  f <- file.path(d, "adam", "adae.xpt")
  writeLines("not a dataset", f)
  un <- .ai_subject_ids(d)$unread
  expect_length(un, 1L)
  e <- gate_error(tfl_ai_api_run(d, connection = "claude"))
  expect_identical(e$stage, "subject")
  expect_match(conditionMessage(e), sprintf("were not looked for: %s.", un), fixed = TRUE)
  expect_match(conditionMessage(gate_error(tfl_ai_api_start(d, connection = "claude"))), "were not looked for", fixed = TRUE)
  expect_match(conditionMessage(gate_error(tfl_ai_api_run(d, connection = "claude", unread_ok = "other"))), "were not looked for", fixed = TRUE)
  expect_length(seen$calls, 0L)
  # known: sent, and an ID of the others still stops it
  suppressMessages(tfl_ai_api_run(d, "ae-1", connection = "claude", unread_ok = un))
  expect_gt(length(seen$calls), 0L)
  expect_null(getOption("tflplanner.ai_unread_ok"))
  before <- length(seen$calls)
  gate_put(d, "ai/decisions.md", paste("Left out:", gate_id))
  e <- gate_error(tfl_ai_api_run(d, "ae-1", connection = "claude", unread_ok = un))
  expect_match(conditionMessage(e), "ai/decisions.md line", fixed = TRUE)
  # the dialog's words
  ja <- function(x) tr(x, "ja")
  expect_match(as.character(.ai_unread_said(un, ja)), un, fixed = TRUE)
  expect_match(as.character(.ai_unread_said(un, ja)), "\u8aad\u3081\u307e\u305b\u3093")
  expect_null(.ai_unread_said(character(), ja))
  # none readable
  unlink(file.path(d, "ai", "decisions.md"))
  for (x in list.files(file.path(d, "adam"), "xpt$", full.names = TRUE)) writeLines("not a dataset", x)
  e <- gate_error(tfl_ai_api_run(d, "ae-1", connection = "claude", unread_ok = .ai_subject_ids(d)$unread))
  expect_match(conditionMessage(e), "none of the study's datasets could be read", fixed = TRUE)
  expect_length(seen$calls, before)
})

test_that("an ID as Word, a Japanese keyboard, a file name or a wrapped line writes it is one, and out of a message whole", {
  ids <- c(sprintf("ABC-101-%04d", 7:9), "ABC-101-0010A", "ZZ-\u00c5SA-0012")
  for (x in c("ABC\u2013101\u20130007", "ABC\u2011101\u20110007", "ABC\u2212101\u22120007", "ABC\u00a0101\u00a00007",
              "A\u200bBC-101-00\u00ad07", "\uff21\uff22\uff23\uff0d\uff11\uff10\uff11\uff0d\uff10\uff10\uff10\uff17",
              "x_ABC-101-0007_y", "plot_ABC-101-0007.png", "ABC-101-0007A", "ABC-101-0007_listing.rtf", "ABC-101-\n0007",
              "ABC-101-\r\n  0007", "ABC-101-0010A", "abc 101 0010a", "zz-\u00e5sa-0012", "ZZ-A\u030aSA-0012",
              "plot_101-0007.png")) {
    text <- paste0("\u6700\u5f8c\u306e ", x, " is out")
    expect_length(.ai_id_lines(text, ids), 1L)
    # (nothing of it left, and the words beside it stay)
    out <- .ai_ids_out(text, ids)
    expect_match(out, "^\u6700\u5f8c\u306e (x_|plot_)?<subject>(_y|A|[.]png|_listing[.]rtf)? is out$", info = x)
  }
  # the study's own name stays, whatever the subjects' and the sites' numbers
  ids3 <- list(subject = sprintf("%03d", 1:30), all = c(sprintf("%03d", 1:30), "040"))
  expect_identical(.ai_no_subjects("study DMY-001, DMY-040: site 040, subject 001", ids3),
                   "study DMY-001, DMY-040: site <subject>, subject <subject>")
  # numbers: with the word before them
  num <- c("1003", "1004")
  for (x in c("pt 1003", "Pts. 1003", "id=1003", "ID 1003", "(id: 1003)", "randomization number 1003", "subject no. 1003")) {
    expect_length(.ai_id_lines(x, num), 1L)
  }
  for (x in c("site ID 1003", "analysis_id: 1003", "opt 1003", "1003 subjects", "id: 1003.1", "width 1003")) {
    expect_length(.ai_id_lines(x, num), 0L)
  }
  # ordinary text with the same signs
  for (x in c("Table 14\u20131\u20131", "95%\u00a0CI 10\u201320", "ABC-101", "ABC\u2013101 study", "p\u00a0<\u00a00.0007",
              "10\n0007 of", "\u88ab\u9a13\u8005\u30c7\u30fc\u30bf")) {
    expect_length(.ai_id_lines(x, setdiff(ids, "0007")), 0L)
  }
})

test_that("the study's list of datasets: unreadable, nothing goes; no subject in the data yet, the person decides", {
  local_api_run_home()
  d <- gate_study()
  seen <- local_api_mock(list(`demographics-1` = list(api_reply("x")), `ae-1` = list(api_reply("x"))))
  f <- file.path(d, "spec", "data.yml")
  was <- readBin(f, "raw", 1e7)
  body <- list(system = list(), messages = list(list(role = "user", content = "plain")))
  expect_true(.ai_send_gate(d, body))
  writeLines("datasets: [a: {", f)
  expect_true(is.na(.ai_subject_ids(d)$n))
  old <- options(tflplanner.ai_unread_ok = .ai_no_data)
  on.exit(options(old), add = TRUE)
  expect_match(conditionMessage(gate_error(.ai_send_gate(d, body))), "(spec/data.yml) could not be read", fixed = TRUE)
  options(old)
  writeLines("datasets: []", f)
  expect_identical(.ai_subject_ids(d)$unread, .ai_no_data)
  expect_match(conditionMessage(gate_error(.ai_send_gate(d, body))), "give no subject's ID yet", fixed = TRUE)
  options(tflplanner.ai_unread_ok = .ai_no_data)
  expect_true(.ai_send_gate(d, body))
  options(old)
  expect_match(as.character(.ai_unread_said(.ai_no_data, function(x) tr(x, "ja"))), "\u307e\u3060\u88ab\u9a13\u8005 ID \u304c\u306a\u3044")
  writeBin(was, f)
  expect_true(.ai_send_gate(d, body))
  expect_length(seen$calls, 0L)
})

test_that("every text of a body is looked at, a document's under its title; a dataset put over with the same size and time is read anew", {
  local_api_run_home()
  d <- gate_study()
  body <- function(...) list(model = "m", messages = list(list(role = "user", content = list(...))))
  doc <- function(text) list(type = "document", title = "SAP.txt", source = list(type = "text", media_type = "text/plain", data = text))
  e <- gate_error(.ai_send_gate(d, body(doc(c("one", paste("subject", gate_id))))))
  expect_match(conditionMessage(e), "SAP.txt", fixed = TRUE)
  expect_true(.ai_send_gate(d, body(doc("one"))))
  expect_s3_class(gate_error(.ai_send_gate(d, body(list(type = "tool_result", data = gate_id)))), "tflplanner_ai_api_error")
  # a picture's bytes, and what the model signed
  expect_true(.ai_send_gate(d, body(list(type = "image", source = list(type = "base64", media_type = "image/png", data = gate_id)),
                                    list(type = "thinking", thinking = "", signature = gate_id))))
  f <- file.path(d, "adam", "adsl.xpt")
  at <- file.mtime(f)
  a <- as.data.frame(haven::read_xpt(f))
  a$USUBJID <- sub("^ZZTEST", "QQTEST", a$USUBJID)
  size <- file.size(f)
  haven::write_xpt(a, f)
  Sys.setFileTime(f, at)
  expect_identical(file.size(f), size)
  expect_s3_class(gate_error(.ai_send_gate(d, body(list(type = "text", text = "QQTEST-77-1003")))), "tflplanner_ai_api_error")
})

test_that("a text that named nobody is not looked through again, until the ids or the text are others", {
  local_api_run_home()
  d <- gate_study()
  body <- function(...) list(system = "The guide", messages = list(list(role = "user", content = c(...))))
  looked <- character()
  real <- .ai_send_found
  testthat::local_mocked_bindings(.ai_send_found = function(text, ids) {
    looked <<- c(looked, text)
    real(text, ids)
  })
  expect_true(.ai_send_gate(d, body("About ZZTEST-78-2003")))
  expect_setequal(looked, c("The guide", "About ZZTEST-78-2003"))
  looked <- character()
  expect_true(.ai_send_gate(d, body("About ZZTEST-78-2003")))
  expect_identical(looked, character())
  # a round more: the new text only; one with an ID is refused each time
  expect_true(.ai_send_gate(d, body("About ZZTEST-78-2003", "A new round")))
  expect_identical(looked, "A new round")
  for (i in 1:2) {
    expect_identical(gate_error(.ai_send_gate(d, body("A new round", paste("About", gate_id))))$stage, "subject")
  }
  # the data are others: what was clear is looked at with the ids of now
  f <- file.path(d, "adam", "adsl.xpt")
  a <- as.data.frame(haven::read_xpt(f))
  a$USUBJID <- sub("ZZTEST-77-1", "ZZTEST-78-2", a$USUBJID, fixed = TRUE)
  a$SUBJID <- sub("^1", "2", a$SUBJID)
  haven::write_xpt(a, f)
  expect_identical(gate_error(.ai_send_gate(d, body("About ZZTEST-78-2003")))$stage, "subject")
})
