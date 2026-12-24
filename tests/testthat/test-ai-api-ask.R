# A question of the AI asked about (spec 6-6-6-5, 6-6-6-5-1, 6-6-1-18-6) and
# the questions' form (6-6-6-1).  The study, the key and the mock transport:
# helper-ai-api.R.  No request leaves the PC.

ask_question <- paste0(
  "Q1 [demographics-1] T-14-1-1: 投与群はどちらの変数で分けますか。\n",
  "  where: シェル T-DM の 3 行目: 「by treatment」\n    SAP 5.5: \"as treated\"\n",
  "  choices: (a) TRT01A: 列の (N) が実投与の人数になる; (b) TRT01P: 列の (N) が割付の人数になる\n",
  "  -- default taken: TRT01A")

ask_study <- function(question = ask_question, env = parent.frame()) {
  d <- api_study(env)
  dir.create(file.path(d, "ai", "api"), showWarnings = FALSE)
  put_question(d, question)
  d
}
put_question <- function(d, question) {
  yaml::write_yaml(list(request = "demographics-1", questions = list(
    list(id = "Q1", text = question, blocker = grepl("BLOCKER", question)))),
    file.path(d, "ai", "api", "questions-demographics-1.yml"))
}
ask_mock <- function(replies, env = parent.frame()) {
  seen <- new.env()
  seen$bodies <- list()
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) {
    seen$bodies[[length(seen$bodies) + 1L]] <- body
    replies[[min(length(seen$bodies), length(replies))]]
  }, .local_envir = env)
  seen
}
said <- function(m) paste(vapply(m$content, function(b) b$text, ""), collapse = "\n")

test_that("6-6-6-5, 6-6-6-5-1: a talk of two turns: what is sent, kept and billed; nothing answered by it", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- ask_study()
  local_api_run_home()
  files <- function() {
    f <- list.files(d, recursive = TRUE, all.files = TRUE)
    f <- f[!startsWith(f, "ai/api/ask-")]
    stats::setNames(tools::md5sum(file.path(d, f)), f)
  }
  before <- files()
  # (the reply tries to write a draft: not written)
  seen <- ask_mock(list(
    api_reply(paste0("Unclear: the variable.\n<file path=\"spec/outputs/T-14-1-1.yml\">\nx: 1\n</file>\n",
                     "<answer>TRT01A</answer>")),
    api_reply("No, it does not.")))
  r <- tfl_ai_api_ask(d, "Q1", connection = "claude")
  expect_identical(r$answer, "TRT01A")
  expect_match(r$reply, "^Unclear: the variable")
  expect_no_match(r$reply, "<answer>")
  id <- as.character(haven::read_xpt(file.path(d, "adam", "adsl.xpt"))$USUBJID[1L])
  r2 <- tfl_ai_api_ask(d, "demographics-1:Q1", paste("Does the SAP name", id, "?"), connection = "claude")
  expect_identical(r2$answer, NA_character_)
  expect_identical(files(), before)

  # the shared text is the job's, byte for byte
  rq <- tfl_ai_requests(d)
  sys <- .ai_api_system(d, rq$type[rq$request == "demographics-1"])
  for (b in seen$bodies) expect_identical(b$system, sys)
  one <- seen$bodies[[1L]]$messages
  expect_length(one, 1L)
  expect_match(said(one[[1L]]), "=== FILE: requests/demographics-1.md ===", fixed = TRUE)
  expect_match(said(one[[1L]]), ask_question, fixed = TRUE)
  two <- seen$bodies[[2L]]$messages
  expect_identical(vapply(two, `[[`, "", "role"), c("user", "assistant", "user"))
  expect_identical(said(two[[1L]]), said(one[[1L]]))
  # no subject: none of the data's IDs, the one typed neither
  ids <- as.character(haven::read_xpt(file.path(d, "adam", "adsl.xpt"))$USUBJID)
  own <- paste(vapply(two, said, ""), collapse = "\n")
  expect_false(any(vapply(ids, grepl, NA, x = own, fixed = TRUE)))
  # nor a draft or a result
  expect_false(grepl("=== FILE: (spec|output|status)", own))

  a <- tfl_ai_api_asks(d)
  expect_identical(a$current, c(TRUE, TRUE))
  expect_identical(a$answer, c("TRT01A", NA))
  # (300 input + 20,000 written to the cache at 2.5, 800 output at 10 USD per million)
  cost <- (300 * 2 + 20000 * 2.5 + 800 * 10) / 1e6
  expect_equal(a$cost_usd, c(cost, cost))
  q <- tfl_ai_api_questions(d)
  expect_equal(q$ask_cost_usd, 2 * cost)
  expect_equal(q$ask_tokens, 2 * 21100)
  expect_false(q$answered)
})

test_that("6-6-6-5: a new question of the same number has no old talk; its cost stays in the list", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- ask_study()
  local_api_run_home()
  seen <- ask_mock(list(api_reply("One.<answer>TRT01A</answer>")))
  tfl_ai_api_ask(d, "Q1", connection = "claude")
  put_question(d, "Q1 [demographics-1] T-14-1-1: mean or median? -- default taken: mean")
  expect_identical(tfl_ai_api_questions(d)$ask_cost_usd, 0)
  expect_identical(tfl_ai_api_asks(d)$current, FALSE)
  tfl_ai_api_ask(d, "Q1", connection = "claude")
  expect_length(seen$bodies[[2L]]$messages, 1L)
  expect_identical(sort(tfl_ai_api_asks(d)$current), c(FALSE, TRUE))
})

test_that("6-6-6-5: errors stop with their words, the talk stays; a dry run and a wrong id send nothing", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- ask_study()
  local_api_run_home()
  seen <- ask_mock(list(list(status = 401L, body = list(error = list(message = "invalid x-api-key")))))
  e <- tryCatch(tfl_ai_api_ask(d, "Q1", connection = "claude"), error = function(e) e)
  expect_s3_class(e, "tflplanner_ai_api_error")
  expect_identical(e$stage, "auth")
  expect_identical(nrow(tfl_ai_api_asks(d)), 0L)
  n <- length(seen$bodies)
  est <- tfl_ai_api_ask(d, "Q1", connection = "claude", dry_run = TRUE)
  expect_gt(est$tokens, 1000)
  expect_gt(est$cost_usd, 5 * est$cost_again_usd)
  expect_error(tfl_ai_api_ask(d, "Q9", connection = "claude"), "No question Q9", fixed = TRUE)
  expect_error(tfl_ai_api_ask(d, "Q1", " ", connection = "claude"), "`text`", fixed = TRUE)
  expect_length(seen$bodies, n)
  # a model with no price: tokens, no USD
  tfl_ai_api_connection_save("gw", "other", endpoint = "http://127.0.0.1:9/v1/messages", auth = "bearer",
                             model = "own-model")
  expect_identical(tfl_ai_api_ask(d, "Q1", connection = "gw", dry_run = TRUE)$cost_usd, NA_real_)
})

test_that("6-6-1-18-6: in the background: asking, then the reply or the error, a dead process said", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- ask_study()
  local_api_run_home()
  # (the process is not started: its main is called here, the transport the mock's)
  run <- NULL
  local_mocked_bindings(.ai_api_ask_spawn = function(dir, study_dir) run <<- dir)
  q <- tfl_ai_api_questions(d)
  st <- function() .ai_api_ask_state(d, q)
  .ai_api_ask_start(d, "Q1", connection = "claude")
  expect_identical(st()$asking, .ai_api_ask_explain)
  expect_error(.ai_api_ask_start(d, "Q1", connection = "claude"), "still being asked", fixed = TRUE)
  expect_false(any(grepl(fake_key, unlist(lapply(list.files(run, full.names = TRUE), function(f) {
    unlist(lapply(readRDS(f), as.character))
  })), fixed = TRUE)))
  ask_mock(list(list(status = 403L, body = list(message = "no access"))))
  .ai_api_ask_main(run)
  expect_null(st()$asking)
  expect_identical(st()$error$stage, "auth")
  expect_identical(st()$error$text, .ai_api_ask_explain)
  expect_false(dir.exists(run))
  .ai_api_ask_start(d, "Q1", "Why?", connection = "claude")
  expect_null(st()$error)
  ask_mock(list(api_reply("Because.")))
  .ai_api_ask_main(run)
  expect_identical(st()$turns[[1L]]$reply, "Because.")
  expect_null(st()$asking)
  # a process gone without a word
  .ai_api_ask_start(d, "Q1", "And?", connection = "claude")
  f <- .ai_api_ask_file(d, q$request, q$id, q$text)
  x <- .ai_api_ask_read(f)
  x$asking$pid <- 999999L
  x$asking$created <- 1
  .ai_api_ask_write(f, x)
  expect_identical(st()$error[c("stage", "text")], list(stage = "gone", text = "And?"))
  expect_length(st()$turns, 1L)
})

test_that("6-6-1-18-6: the background process itself runs and says its error", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- ask_study()
  local_api_run_home()
  # (its request is gone, so it stops before it looks for a key or sends; a closed port of this PC all the same)
  unlink(file.path(d, "ai", "requests", "demographics-1.md"))
  tfl_ai_api_connection_save("local", "other", endpoint = "http://127.0.0.1:9/v1/messages", auth = "x-api-key",
                             model = "claude-sonnet-5-5")
  .ai_api_ask_start(d, "Q1", connection = "local")
  q <- tfl_ai_api_questions(d)
  t0 <- Sys.time()
  while (is.null(.ai_api_ask_state(d, q)$error) && difftime(Sys.time(), t0, units = "secs") < 90) Sys.sleep(0.5)
  e <- .ai_api_ask_state(d, q)$error
  expect_identical(e$stage, "other")
  expect_match(e$message, "requests/demographics-1.md", fixed = TRUE)
})

test_that("6-6-6-1: a question in the new form, taken apart", {
  p <- .ai_api_question_parts(ask_question)
  expect_identical(p$question, "投与群はどちらの変数で分けますか。")
  expect_match(p$where, "\nSAP 5.5: \"as treated\"", fixed = TRUE)
  expect_identical(p$choices$text, c("TRT01A", "TRT01P"))
  expect_match(p$choices$effect[1L], "(N)", fixed = TRUE)
  expect_identical(p$choices$default, c(TRUE, FALSE))
  # the default named by its letter, and not the first: it comes first
  p <- .ai_api_question_parts(paste0("Q2 [ae-1] T-14-3-1, T-14-3-2: Which?\nwhere: SAP 9.2: x\nchoices:\n(a) one: 1\n",
                                     "(b) TRTEMFL == \"Y\": 2\n-- default taken: (b)"))
  expect_identical(p$question, "Which?")
  expect_identical(p$choices$text, c("TRTEMFL == \"Y\"", "one"))
  expect_identical(p$choices$default, c(TRUE, FALSE))
  # a BLOCKER
  b <- .ai_api_question_parts(paste0("Q3 BLOCKER [labs-1] T-14-3-5: Which parameters?\n  where: shell: none\n",
                                     "  choices: (a) all: 6 pages; (b) ALT and AST: 2 pages\n  no default: neither says it"), NA)
  expect_identical(b$no_default, "neither says it")
  expect_false(any(b$choices$default))
  expect_identical(b$question, "Which parameters?")
})

test_that("6-6-6-1: a question that keeps to the form by half, and the old form", {
  # no where:, five choices in full-width brackets, the default not among them
  half <- paste0("Q4 [labs-1] T-14-3-5：桁数は？\n  choices: ",
                 paste0("（", letters[1:5], "）", 0:4, " 桁：小数 ", 0:4, " 桁", collapse = "；"),
                 "\n  default taken: 収集桁")
  p <- .ai_api_question_parts(half)
  expect_identical(p$where, NA_character_)
  expect_identical(p$choices$text, paste0(0:4, " 桁"))
  expect_identical(p$choices$effect[3L], "小数 2 桁")
  expect_false(any(p$choices$default))
  expect_identical(.ai_api_default_taken(half), "収集桁")
  expect_identical(p$question, "桁数は？")
  # choices with no letters: the question is shown as it stands, no buttons
  p <- .ai_api_question_parts("Q5 [labs-1] X: Which?\nwhere: SAP 1: x\nchoices: one or two")
  expect_identical(nrow(p$choices), 0L)
  expect_identical(p$question, "Which?")
  # the old form
  old <- "Q1 [demographics-1] T-14-1-1: TRT01A or TRT01P? (a) one: x -- default taken: TRT01A"
  p <- .ai_api_question_parts(old)
  expect_identical(c(p$question, p$where, p$no_default), rep(NA_character_, 3L))
  expect_identical(nrow(p$choices), 0L)
  expect_identical(.ai_api_default_taken(old), "TRT01A")
})

test_that("6-6-6-7: the choice that is the default changes nothing, also when the AI named it by its letter", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- ask_study(sub("default taken: TRT01A", "default taken: (a)", ask_question, fixed = TRUE))
  q <- tfl_ai_api_questions(d)
  expect_identical(q$default_taken, "TRT01A")
  expect_identical(q$choices[[1L]]$text[1L], "TRT01A")
  expect_false(suppressMessages(tfl_ai_api_answer(d, list(Q1 = q$choices[[1L]]$text[1L])))$differs)
  expect_true(suppressMessages(tfl_ai_api_answer(d, list(Q1 = q$choices[[1L]]$text[2L])))$differs)
})
