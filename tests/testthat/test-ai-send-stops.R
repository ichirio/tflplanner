# A send that every request would fail in the same way ends at once
# (6-6-1-13); what comes back must be the service's reply (6-6-2-4-1); a
# review cut off gives back the drafts that had passed (6-6-4-3).  Every
# reply comes from the mock; the key is a fictional string.

two <- c("demographics-1", "ae-1")
refused <- function(status, type, message) {
  list(status = status, body = list(type = "error", error = list(type = type, message = message)))
}
good_replies <- function() {
  list(`demographics-1` = list(api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]]))),
       `ae-1` = list(api_reply(draft_reply("T-14-3-1", api_study_cache$good[["T-14-3-1"]]))))
}

test_that("6-6-1-13: a refused key or an unknown model ends the send at once; the rest is sent later; a 400 ends its request only", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  ja <- function(x) tr(x, "ja")
  cases <- list(
    auth = refused(401L, "authentication_error", "invalid x-api-key"),
    auth = refused(403L, "permission_error", "no access"),
    model = refused(404L, "not_found_error", "model: claude-none"),
    # (Bedrock: an unknown model is a 400)
    model = refused(400L, "ValidationException", "The provided model identifier is invalid."),
    not_service = list(status = 403L, body = "<html><body>Sign in, A. Person</body></html>"))
  for (i in seq_along(cases)) {
    r <- good_replies()
    r[["demographics-1"]] <- cases[i]
    seen <- local_api_mock(r)
    msgs <- capture_messages(res <- tfl_ai_api_run(d, requests = two, connection = "claude"))
    expect_identical(seen$calls, "messages")
    expect_identical(res$status, c("stopped", "stopped"))
    expect_identical(res$reason[1L], res$reason[2L])
    expect_true(any(grepl("1 request(s) not sent", msgs, fixed = TRUE)))
    why <- .ai_api_job_why(res)
    expect_identical(why$kind, names(cases)[i])
    # the screen says it in the app's language, with what to do
    said <- .ai_jobs_why(list(why = why$kind, reason = why$text), ja)
    expect_match(said, "「残りを送る」", fixed = TRUE)
    expect_no_match(said, "stopped at|Person")
  }
  # one request may be wrong by itself: the next one is sent
  # (also when its text has the word model in it)
  for (said in c("messages: too long", "thinking is not supported for this model")) {
    r <- good_replies()
    r[["demographics-1"]] <- list(refused(400L, "invalid_request_error", said))
    seen <- local_api_mock(r)
    res <- suppressMessages(tfl_ai_api_run(d, requests = two, connection = "claude"))
    expect_identical(res$status, c("stopped", "ok"))
    expect_identical(length(seen$calls), 2L)
  }
})

test_that("6-6-1-13: a service busy at every try stops its request; the job's row says so, and the rest is sent later", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  local_mocked_bindings(.ai_api_job_spawn = function(log, study_dir) list(get_pid = function() NA_integer_),
                        .record_run = function(...) NULL)
  busy <- c(refused(529L, "overloaded_error", "Overloaded"), list(headers = list(`retry-after` = "0")))
  r <- good_replies()
  r[["demographics-1"]] <- rep(list(busy), .ai_api_tries)
  seen <- local_api_mock(r)
  suppressMessages({
    j <- tfl_ai_api_start(d, requests = two, connection = "claude")
    .ai_api_job_main(j$log_dir)
    j2 <- tfl_ai_api_start(d, connection = "claude", rest = TRUE)
  })
  # every try made, then the next request
  expect_identical(sum(seen$calls == "messages"), .ai_api_tries + 1L)
  row <- tfl_ai_api_jobs(d)
  row <- row[row$job == basename(j$log_dir), ]
  expect_identical(c(row$ok, row$stopped), c(1L, 1L))
  expect_identical(row$why, "busy")
  said <- .ai_jobs_why(row, function(x) tr(x, "ja"))
  expect_match(said, "\uff08HTTP 529\uff09", fixed = TRUE)
  expect_match(said, "\u300c\u6b8b\u308a\u3092\u9001\u308b\u300d", fixed = TRUE)
  expect_identical(j2$requests, "demographics-1")
  # what ended the whole send is said before it
  out <- data.frame(status = "stopped", reason = c(row$reason, "The connection \"claude\" stopped at: auth refused (HTTP 401)."))
  expect_identical(.ai_api_job_why(out)$kind, "auth")
})

test_that("6-6-1-13, 6-6-1-17: after a refused key 'send the rest' takes every request that has no answer", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  local_mocked_bindings(.ai_api_job_spawn = function(log, study_dir) list(get_pid = function() NA_integer_),
                        .record_run = function(...) NULL)
  r <- good_replies()
  r[["ae-1"]] <- list(refused(401L, "authentication_error", "invalid x-api-key"))
  local_api_mock(r)
  suppressMessages({
    j <- tfl_ai_api_start(d, requests = two, connection = "claude")
    .ai_api_job_main(j$log_dir)
    j2 <- tfl_ai_api_start(d, connection = "claude", rest = TRUE)
  })
  jobs <- tfl_ai_api_jobs(d)
  expect_identical(jobs$why[jobs$job == basename(j$log_dir)], "auth")
  expect_identical(j2$requests, "ae-1")
})

test_that("the reason shown is the one that ended the send, not an earlier request's own", {
  why <- .ai_api_job_why(data.frame(status = c("stopped", "ok", "stopped"), reason = c(
    "refused (cyber)", "", "API error: The connection \"c\" stopped at: model not found (m; HTTP 404).")))
  expect_identical(why$kind, "model")
  expect_match(why$text, "model not found", fixed = TRUE)
})

test_that("6-6-1-13: a check whose R process broke off stops its request only, and the screen says so with what to do", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  real <- processx::run
  local_mocked_bindings(.package = "processx", run = function(command, args, ...) {
    if (!any(grepl("check.R", args, fixed = TRUE)) || readRDS(args[length(args)])$request != "demographics-1") {
      return(real(command, args, ...))
    }
    list(status = -1073741819L, stdout = "", stderr = "", timeout = FALSE)
  })
  seen <- local_api_mock(good_replies())
  res <- suppressMessages(tfl_ai_api_run(d, requests = two, connection = "claude"))
  expect_identical(res$status, c("stopped", "ok"))
  # (the reply is there and paid for: nothing was sent again)
  expect_length(seen$calls, 2L)
  expect_gt(res$cost_usd[1L], 0)
  why <- .ai_api_job_why(res)
  expect_identical(why$kind, "check")
  said <- .ai_jobs_why(list(why = why$kind, reason = why$text), function(x) tr(x, "ja"))
  expect_identical(said, paste0("下書きのチェックが途中で止まりました。",
                                "「残りを送る」を押すと続けられます。（exit status -1073741819）"))
  # what ended the whole send is said before it
  both <- .ai_api_job_why(rbind(res["status"], "stopped") |> cbind(reason = c(
    res$reason, "API error: The connection \"c\" stopped at: auth refused (HTTP 401).")))
  expect_identical(both$kind, "auth")
})

test_that("6-6-2-4-1: an OK status with something else than the service's reply is an error, in the test and in a send", {
  local_api_run_home()
  reply <- NULL
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) reply)
  page <- "<!DOCTYPE html><html><body>Sign in, A. Person</body></html>"
  for (body in list(page, "OK", NULL, list(), list(status = "up"))) {
    reply <- list(status = 200L, body = body)
    for (f in list(function() tfl_ai_api_connection_test("claude"), function() .ai_api_send("claude", list(model = "x"), NULL),
                   function() .ai_api_count("claude", list(model = "x"), NULL))) {
      e <- tryCatch(f(), error = function(e) e)
      expect_s3_class(e, "tflplanner_ai_api_error")
      expect_identical(e$stage, "not_service")
      expect_match(conditionMessage(e), "company proxy", fixed = TRUE)
      # what the page says is not repeated
      expect_no_match(conditionMessage(e), "Person", fixed = TRUE)
    }
  }
  # a reply with no text is one all the same
  reply <- list(status = 200L, body = list(model = "m", content = list(), usage = list(input_tokens = 1L, output_tokens = 0L)))
  expect_true(tfl_ai_api_connection_test("claude")$auth_ok)
  ja <- function(x) tr(x, "ja")
  expect_identical(.ai_settings_stage("not_service", ja), "AI のサービスのものではない返事")
})

test_that("6-6-2-4-1: a page or a plain text with an OK status keeps its text up to the check of its shape", {
  skip_if_not_installed("httr2")
  local_api_run_home()
  local_mocked_bindings(.ai_api_secret = function(conn) list(where = "env", value = "sk-fictional"))
  httr2::local_mocked_responses(function(req) {
    httr2::response(200L, headers = list(`content-type` = "text/html"), body = charToRaw("<html>Sign in</html>"))
  })
  withr::local_options(tflplanner.ai_api_transport = NULL)
  e <- tryCatch(tfl_ai_api_connection_test("claude"), error = function(e) e)
  expect_identical(e$stage, "not_service")
  expect_match(conditionMessage(e), "web page", fixed = TRUE)
})

decisions_reply <- "<file path=\"decisions.md\">\n- demographics-1: read again\n</file>\n<questions></questions>\n<summary>done</summary>"

# A send whose review writes a draft that does not pass (or what `review`
# says), and whose next round is `last`; `at(round, file)` is called when a
# round is sent.  `first`: the first reply, the draft being there already
reviewed_send <- function(last, at = function(round, file) NULL, env = parent.frame(),
                          review = draft_reply("T-14-1-1", bad_yml("T-14-1-1")), first = NULL) {
  d <- api_study(env)
  local_api_run_home(env)
  y <- yaml::read_yaml(file.path(d, "study.yml"))
  y$ai$review <- NULL
  write_study_yml(d, y)
  f <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  if (!is.null(first)) {
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    writeLines(api_study_cache$good[["T-14-1-1"]], f)
  }
  local_api_mock(list(`demographics-1` = list(
    api_reply(first %||% draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])), api_reply(review), last)), env)
  hook <- getOption("tflplanner.ai_api_transport")
  round <- 0L
  passed <- NULL
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) {
    round <<- round + 1L
    if (round == 2L) passed <<- readLines(f)
    at(round, f)
    hook(connection, body)
  }, .local_envir = env)
  res <- tryCatch(suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude")),
                  error = function(e) e)
  list(d = d, res = res, now = readLines(f), passed = passed, rounds = round)
}

test_that("6-6-4-3: a review cut off by an error or the length limit gives back the draft that had passed", {
  skip_on_cran()
  skip_if_not_installed("haven")
  for (last in list(refused(400L, "invalid_request_error", "too long"), api_reply("", stop_reason = "max_tokens"))) {
    x <- reviewed_send(last)
    expect_identical(x$rounds, 3L)
    expect_identical(x$res$status, "stopped")
    expect_match(x$res$reason, "the checked drafts kept", fixed = TRUE)
    expect_identical(x$now, x$passed)
    # it is the AI's own draft: no change of a person is told
    expect_identical(nrow(tfl_ai_api_rewritten(x$d)), 0L)
    expect_null(.ai_api_mends(x$d, "T-14-1-1", "demographics-1"))
  }
})

test_that("6-6-4-3: a draft that a person changed since is never written over", {
  skip_on_cran()
  skip_if_not_installed("haven")
  err <- refused(400L, "invalid_request_error", "too long")
  mine <- "# changed by hand"
  # after the review's reply was written
  x <- reviewed_send(err, function(round, f) if (round == 3L) write(mine, f, append = TRUE))
  expect_identical(x$now[length(x$now)], mine)
  expect_no_match(x$res$reason, "the checked drafts kept", fixed = TRUE)
  # before it: the reply took its place, the changed draft is kept beside it
  x <- reviewed_send(err, function(round, f) if (round == 2L) write(mine, f, append = TRUE))
  expect_false(identical(x$now, x$passed))
  expect_no_match(x$res$reason, "the checked drafts kept", fixed = TRUE)
  old <- list.files(file.path(x$d, "ai", ".backup"), "^T-14-1-1[.]yml$", recursive = TRUE, full.names = TRUE)
  expect_true(any(vapply(old, function(g) mine %in% readLines(g), NA)))
})

test_that("6-6-4-3: a person's draft that the review's reply did not write is never written over", {
  skip_on_cran()
  skip_if_not_installed("haven")
  # changed by hand, half done, while the review is on its way; its reply
  # writes the notes only, the check does not pass, the next round is an error
  # or there is none
  half <- function(round, f) if (round == 2L) writeLines(bad_yml("T-14-1-1"), f)
  for (last in list(refused(400L, "invalid_request_error", "too long"), api_reply(decisions_reply))) {
    x <- reviewed_send(last, half, review = decisions_reply)
    expect_identical(x$rounds, 3L)
    expect_match(paste(x$now, collapse = "\n"), "nonsense_method", fixed = TRUE)
    expect_no_match(x$res$reason, "the checked drafts kept", fixed = TRUE)
  }
})

test_that("6-6-4-3: an error in the check after the review's reply gives the draft that had passed back", {
  skip_on_cran()
  skip_if_not_installed("haven")
  real <- .ai_api_check
  n <- 0L
  local_mocked_bindings(.ai_api_check = function(...) {
    n <<- n + 1L
    if (n == 2L) stop("the check broke off")
    real(...)
  })
  x <- reviewed_send(api_reply(""))
  expect_identical(x$rounds, 2L)
  expect_identical(x$now, x$passed)
})

test_that("6-6-4-3: a draft that was there before the send and passed is given back too", {
  skip_on_cran()
  skip_if_not_installed("haven")
  x <- reviewed_send(refused(400L, "invalid_request_error", "too long"), first = decisions_reply)
  expect_identical(x$rounds, 3L)
  expect_match(x$res$reason, "the checked drafts kept", fixed = TRUE)
  expect_identical(x$now, x$passed)
})

test_that("6-6-4-3: a draft that never passed is left as the last reply wrote it", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  local_api_mock(list(`demographics-1` = list(
    api_reply(draft_reply("T-14-1-1", bad_yml("T-14-1-1"))), refused(400L, "invalid_request_error", "too long"))))
  res <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_identical(res$status, "stopped")
  expect_no_match(res$reason, "the checked drafts kept", fixed = TRUE)
  expect_match(paste(readLines(file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")), collapse = "\n"),
               "nonsense_method", fixed = TRUE)
})

test_that("6-6-1-13: a check whose R process dies says its step and leaves its last lines, with no subject", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  id <- .ai_subject_ids(d)$all[1L]
  expect_true(nzchar(id))
  real <- processx::run
  # the check as it runs, its R gone before it could give its result
  local_mocked_bindings(run = function(command, args, ...) {
    got <- real(command, args, ...)
    unlink(readRDS(args[length(args)])$out)
    got$status <- -1073741819L
    got$stdout <- paste0(got$stdout, "at subject ", id, "\n")
    got
  }, .package = "processx")
  local_api_mock(list(`demographics-1` = list(api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])))))
  res <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_identical(res$status, "stopped")
  expect_match(res$reason, "exit status -1073741819 (in the step: write what was found)", fixed = TRUE)
  f <- list.files(file.path(d, "ai"), "round1-check[.]md$", recursive = TRUE, full.names = TRUE)
  expect_length(f, 1L)
  said <- readLines(f, encoding = "UTF-8")
  expect_true("## What the check's R said last" %in% said)
  expect_true(any(grepl("[tflplanner step] build T-14-1-1", said, fixed = TRUE)))
  expect_false(any(grepl(id, said, fixed = TRUE)))
})

# The study's folder as it is on disk while round 3 is waited for, the
# review's reply written: what is left when the process ends there ("Stop the
# send", the PC off).  A send of before had written another draft.  `more`:
# done just before
cut_off_send <- function(more = function(f) NULL, env = parent.frame()) {
  cut <- withr::local_tempdir(.local_envir = env)
  x <- reviewed_send(refused(400L, "invalid_request_error", "too long"), function(round, f) {
    d <- dirname(dirname(dirname(dirname(f))))
    if (round == 1L) {
      w <- .ai_api_written_file(d, "T-14-1-1")
      dir.create(dirname(w), recursive = TRUE, showWarnings = FALSE)
      writeLines(sub("(?m)^label:.*$", "label: Of the send before", api_study_cache$good[["T-14-1-1"]], perl = TRUE), w)
    }
    if (round == 3L) {
      more(f)
      file.copy(d, cut, recursive = TRUE)
    }
  }, env = env)
  d <- file.path(cut, basename(x$d))
  # (this process is not gone: the record as one that is has it)
  rec <- .ai_api_passed_file(d, "demographics-1")
  alive <- readRDS(rec)
  saveRDS(utils::modifyList(alive, list(created = "1")), rec)
  list(d = d, f = file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml"), passed = x$passed, rec = rec, alive = alive,
       whole = x$d)
}

test_that("6-6-4-3, 6-6-1-16-2: a send whose process ends while the review's reply is mended gives the passed draft back", {
  skip_on_cran()
  skip_if_not_installed("haven")
  x <- cut_off_send()
  expect_match(paste(readLines(x$f), collapse = "\n"), "nonsense_method", fixed = TRUE)
  # as long as the send goes on, nothing is touched
  gone <- readRDS(x$rec)
  saveRDS(x$alive, x$rec)
  expect_identical(.ai_api_passed_back(x$d), character())
  expect_match(paste(readLines(x$f), collapse = "\n"), "nonsense_method", fixed = TRUE)
  saveRDS(gone, x$rec)
  expect_message(back <- .ai_api_passed_back(x$d), "T-14-1-1", fixed = TRUE)
  expect_identical(back, "T-14-1-1")
  expect_identical(readLines(x$f), x$passed)
  expect_false(file.exists(x$rec))
  # it is the AI's own text: no change of a person is told, nor sent along
  expect_null(.ai_api_mends(x$d, "T-14-1-1", "demographics-1"))
  # a send that came to its end leaves no record
  expect_length(list.files(file.path(x$whole, "ai", "api", "passed")), 0L)
})

test_that("6-6-4-3: the draft a person changed before the process ended stays, and is told as theirs", {
  skip_on_cran()
  skip_if_not_installed("haven")
  x <- cut_off_send(function(f) writeLines(sub("^label:.*$", "label: My own title", readLines(f)), f))
  was <- readLines(x$f)
  expect_identical(suppressMessages(.ai_api_passed_back(x$d)), character())
  expect_identical(readLines(x$f), was)
  m <- .ai_api_mends(x$d, "T-14-1-1", "demographics-1")
  expect_identical(m$where, "label")
  expect_identical(m$mine, "My own title")
})

test_that("6-6-1-16-2: \"Stop the send\" itself gives it back, and so does the job list after the PC went off", {
  skip_on_cran()
  skip_if_not_installed("haven")
  for (how in c("stop", "off")) {
    x <- cut_off_send()
    log <- file.path(x$d, "ai", "api", "logs", "20261218-100000")
    dir.create(log, recursive = TRUE)
    .ai_api_job_write(log, .ai_api_job_fill(list(job = basename(log), state = "running", N = 1L,
                                                 requests = "demographics-1", pid = 1L, created = "1"),
                                            NA_character_, current = "demographics-1"))
    if (how == "stop") {
      saveRDS(x$alive, x$rec)
      local_mocked_bindings(.live_run = function(...) list(pid = NA, what = basename(log), file = tempfile()))
      suppressMessages(tfl_ai_api_stop(x$d))
    } else {
      expect_identical(suppressMessages(tfl_ai_api_jobs(x$d))$state[1L], "stopped")
    }
    expect_identical(readLines(x$f), x$passed, info = how)
    expect_null(.ai_api_mends(x$d, "T-14-1-1", "demographics-1"), info = how)
  }
})

test_that("6-6-1-2-7: what a person changes while the send goes on is theirs after it, not the AI's", {
  skip_on_cran()
  skip_if_not_installed("haven")
  x <- reviewed_send(refused(400L, "invalid_request_error", "too long"), function(round, f) {
    if (round == 3L) writeLines(sub("^label:.*$", "label: My own title", readLines(f)), f)
  })
  expect_identical(.ai_api_mends(x$d, "T-14-1-1", "demographics-1")$mine, "My own title")
})
