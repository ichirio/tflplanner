# The answers to a request's questions when the request is sent again and
# writes its questions anew (6-6-6-4-2), and an answer's text in the one
# line a decision has (R/ai_api_answers.R).  No request is sent: the
# questions are written as a reply's are.

kept_study <- function(env = parent.frame()) {
  d <- api_study(env)
  local_api_run_home(env)
  d
}
ask <- function(d, request, texts, blocker = FALSE) {
  qs <- lapply(texts, function(x) list(id = regmatches(x, regexpr("^Q[0-9]+", x)), text = x, blocker = blocker))
  .ai_api_questions_write(d, withr::local_tempdir(.local_envir = parent.frame()), request, qs)
}

test_that("6-6-6-4-2: an answer stays with its question when the new reply asks the same text, under its new number; the others are 'given before' and still decisions", {
  d <- kept_study()
  ask(d, "demographics-1", c("Q1 [demographics-1] T-14-1-1: TRT01A or TRT01P? -- default taken: TRT01A",
                             "Q2 [demographics-1] T-14-1-1: which population?"))
  ask(d, "ae-1", "Q1 [ae-1] T-14-3-1: which events are treatment-emergent?")
  suppressMessages(tfl_ai_api_answer(d, data.frame(
    request = c("demographics-1", "demographics-1", "ae-1"), id = c("Q1", "Q2", "Q1"),
    answer = c("TRT01P", "the safety population", "TRTEMFL == \"Y\""), stringsAsFactors = FALSE)))
  expect_identical(nrow(.ai_api_answers_before(d)), 0L)
  # the request sent again: Q1 is another question now, the old Q2 comes as Q3 (blanks, case and its default aside)
  ask(d, "demographics-1", c("Q1 [demographics-1] T-14-1-1: mean or median first?",
                             "Q3 [demographics-1]  T-14-1-1: Which  POPULATION? -- default taken: SAFFL"))
  q <- tfl_ai_api_questions(d)
  dm <- q[q$request == "demographics-1", ]
  expect_identical(dm$id, c("Q1", "Q3"))
  expect_identical(dm$answered, c(FALSE, TRUE))
  expect_identical(dm$answer, c(NA, "the safety population"))
  # the other request's Q1 is untouched
  expect_identical(q$answer[q$request == "ae-1"], "TRTEMFL == \"Y\"")
  b <- .ai_api_answers_before(d)
  expect_identical(b[c("request", "id", "answer")],
                   data.frame(request = "demographics-1", id = "Q1", answer = "TRT01P", stringsAsFactors = FALSE))
  expect_match(b$question, "TRT01A or TRT01P?", fixed = TRUE)
  # every answer is still a decision of the file (the prompt reads it)
  dec <- tfl_ai_decisions_read(d)
  expect_true(all(c("TRT01P", "the safety population", "TRTEMFL == \"Y\"") %in% dec$decision))
  expect_identical(anyDuplicated(dec$id), 0L)
  # the same questions written once more (a repair round): nothing moves
  ask(d, "demographics-1", c("Q1 [demographics-1] T-14-1-1: mean or median first?",
                             "Q3 [demographics-1]  T-14-1-1: Which  POPULATION? -- default taken: SAFFL"))
  expect_identical(tfl_ai_api_questions(d)$answer[tfl_ai_api_questions(d)$request == "demographics-1"],
                   c(NA, "the safety population"))
  expect_identical(nrow(.ai_api_answers_before(d)), 1L)
  # the new Q1 answered: its own line, the answer given before stays in the list
  suppressMessages(tfl_ai_api_answer(d, data.frame(request = "demographics-1", id = "Q1", answer = "mean")))
  expect_identical(.ai_api_answers_before(d)$answer, "TRT01P")
  expect_true("mean" %in% tfl_ai_decisions_read(d)$decision)
})

test_that("6-6-6-4-2: a question answered before and asked again: the newer answer replaces the older", {
  d <- kept_study()
  pop <- "Q1 [demographics-1] T-14-1-1: which population?"
  other <- "Q1 [demographics-1] T-14-1-1: mean or median first?"
  answer <- function(id, x) suppressMessages(tfl_ai_api_answer(d, stats::setNames(list(x), paste0("demographics-1:", id))))
  tfl_ai_decisions_write(d, data.frame(scope = "all", topic = "mine", decision = "my own", source = "person"))
  ask(d, "demographics-1", pop)
  answer("Q1", "the safety population")
  # the next reply does not ask it (its answer is given before), the one after does
  ask(d, "demographics-1", other)
  answer("Q1", "mean")
  expect_identical(.ai_api_answers_before(d)$answer, "the safety population")
  ask(d, "demographics-1", c(other, "Q2 [demographics-1] T-14-1-1: Which population? -- default taken: SAF"))
  answer("Q2", "the ITT population")
  # (asked again in the same words it has its answer again; this one changes it, and the older line stays, replaced)
  dec <- tfl_ai_decisions_read(d)
  expect_identical(dec$decision, c("my own", "the safety population", "mean", "the ITT population"))
  expect_match(dec$source[2L], "^replaced, ")
  expect_identical(nrow(.ai_api_answers_before(d)), 0L)
  expect_identical(tfl_ai_api_questions(d)$answer, c("mean", "the ITT population"))
})

test_that("6-6-6-4-2: an answer line of before the question's text was kept is listed with its number and topic", {
  d <- kept_study()
  ask(d, "demographics-1", "Q1 [demographics-1] T-14-1-1: mean or median first?")
  tfl_ai_decisions_write(d, data.frame(scope = "T-14-1-1", topic = "demographics-1 Q9", decision = "old answer",
                                       source = "answer, Q9, demographics-1", stringsAsFactors = FALSE))
  b <- .ai_api_answers_before(d)
  expect_identical(b$id, "Q9")
  expect_identical(b$topic, "demographics-1 Q9")
  expect_true(is.na(b$question))
  expect_identical(b$answer, "old answer")
})

test_that("6-6-6-4-3: an answer goes into its one line and comes back as typed: quotes, |, colon, #, a leading -, full-width signs, 1,000 characters; line breaks become ' / '", {
  d <- kept_study()
  ans <- c("\"quoted\" and 'single' and `code`", "a | b || c", "x: y: z", "# not a comment", "- a leading dash",
           "（全角）：と「引用」、＃｜", strrep("あ", 1000L),
           "use TRT01P (planned)", "line one\nline two\r\n   line three\n")
  ids <- paste0("Q", seq_along(ans))
  ask(d, "demographics-1", sprintf("%s [demographics-1] T-14-1-1: question %s?", ids, ids))
  suppressMessages(tfl_ai_api_answer(d, data.frame(request = "demographics-1", id = ids, answer = ans,
                                                   stringsAsFactors = FALSE)))
  want <- ans
  want[length(want)] <- "line one / line two / line three"
  q <- tfl_ai_api_questions(d)
  expect_identical(q$answer, want)
  expect_identical(nchar(q$answer[7L]), 1000L)
  # each a line of the file, the file's other lines as they were
  expect_identical(nrow(tfl_ai_decisions_read(d)), length(ans))
  # answered again with the same text: the same lines, none added
  suppressMessages(tfl_ai_api_answer(d, data.frame(request = "demographics-1", id = ids, answer = ans,
                                                   stringsAsFactors = FALSE)))
  expect_identical(tfl_ai_api_questions(d)$answer, want)
  expect_identical(nrow(tfl_ai_decisions_read(d)), length(ans))
})

test_that("6-6-6-4-2: in the questions' new form the question alone, with its reports, decides whether it is the same", {
  form <- function(id, report, question, choices, default) {
    sprintf("%s [demographics-1] %s: %s\n  where: shell, row 3: x\n  choices: %s\n  -- default taken: %s",
            id, report, question, choices, default)
  }
  a <- form("Q1", "T-14-1-1", "TRT01A or TRT01P?", "(a) TRT01A: as treated; (b) TRT01P: as planned", "TRT01A")
  b <- form("Q4", "T-14-1-1", "TRT01A or TRT01P?", "(a) TRT01P: the planned arm; (b) TRT01A: the actual arm", "TRT01P")
  expect_identical(.ai_api_question_key(a), .ai_api_question_key(b))
  # the same sentence about another report, and another question: not the same
  expect_false(.ai_api_question_key(a) == .ai_api_question_key(sub("T-14-1-1", "T-14-1-2", a, fixed = TRUE)))
  expect_false(.ai_api_question_key(a) == .ai_api_question_key(sub("TRT01P?", "ARM?", a, fixed = TRUE)))
  # the page's row is made anew when the choices are others: its buttons are those of the question
  q <- data.frame(request = "demographics-1", id = "Q1", text = c(a, sub("as treated", "actual", a, fixed = TRUE)))
  expect_length(unique(.ai_questions_key(q)), 2L)
  d <- kept_study()
  ask(d, "demographics-1", a)
  suppressMessages(tfl_ai_api_answer(d, list(Q1 = "TRT01P")))
  ask(d, "demographics-1", b)
  q <- tfl_ai_api_questions(d)
  expect_identical(q$id, "Q4")
  expect_identical(q$answer, "TRT01P")
  # the default is the answer now: not sent again
  expect_length(.ai_api_answered(d)$send, 0L)
})

# A send whose reply asks `reply`; `before_reply(d)` is what the person does
# after the request went out and before the reply came
late_send <- function(d, reply, before_reply = function(d) NULL) {
  local_api_mock(list(`demographics-1` = list(api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]], reply)))))
  mock <- getOption("tflplanner.ai_api_transport")
  done <- FALSE
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) {
    if (!done) before_reply(d)
    done <<- TRUE
    mock(connection, body)
  })
  suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
}
late_q1 <- "Q1 [demographics-1] T-14-1-1: TRT01A or TRT01P? -- default taken: TRT01A"
late_q2 <- "Q2 [demographics-1] T-14-1-1: which population?"
late_answer <- function(...) {
  a <- list(...)
  function(d) suppressMessages(tfl_ai_api_answer(d, a))
}

test_that("6-6-6-4-2: an answer the request was sent with is 'given before'; one saved before the reply came keeps its question, and its request can be sent again", {
  skip_if_not_installed("haven")
  d <- kept_study()
  ask(d, "demographics-1", c(late_q1, late_q2))
  late_answer(Q1 = "TRT01P")(d)
  # Q1 went with the request, Q2 is answered while the AI writes; the reply has a question of its own under that number
  late_send(d, "\nQ2 [demographics-1] T-14-1-1: race order? -- default taken: as data\n", late_answer(Q2 = "SAFFL"))
  q <- tfl_ai_api_questions(d)
  expect_identical(q$id, c("Q2", "Q3"))
  expect_identical(q$late, c(FALSE, TRUE))
  expect_identical(q$answer, c(NA, "SAFFL"))
  expect_match(q$text[2L], "^Q3 .*which population")
  expect_identical(.ai_api_answers_before(d)$answer, "TRT01P")
  expect_identical(.ai_api_answered(d)$send, "demographics-1")
  # sent again it goes with the request: used, so "given before"
  late_send(d, "")
  expect_identical(nrow(tfl_ai_api_questions(d)), 0L)
  expect_setequal(.ai_api_answers_before(d)$answer, c("TRT01P", "SAFFL"))
  expect_length(.ai_api_answered(d)$send, 0L)
})

test_that("6-6-6-4-2: an answer changed after the send is not the one the draft was written with, the default neither", {
  skip_if_not_installed("haven")
  d <- kept_study()
  ask(d, "demographics-1", late_q1)
  late_answer(Q1 = "TRT01P")(d)
  late_send(d, "", late_answer(Q1 = "TRT01A"))
  q <- tfl_ai_api_questions(d)
  expect_identical(q[c("id", "late", "answer")],
                   data.frame(id = "Q1", late = TRUE, answer = "TRT01A", stringsAsFactors = FALSE))
  expect_identical(.ai_api_answered(d)$send, "demographics-1")
})

test_that("6-6-6-4-2: the AI asks the same question again: one row, with the late answer", {
  skip_if_not_installed("haven")
  d <- kept_study()
  ask(d, "demographics-1", late_q1)
  late_send(d, "\nQ1 [demographics-1] T-14-1-1: which population? -- default taken: SAFFL\nQ2 [demographics-1] T-14-1-1: TRT01A or TRT01P? -- default taken: TRT01A\n",
            late_answer(Q1 = "TRT01P"))
  q <- tfl_ai_api_questions(d)
  expect_identical(q$id, c("Q1", "Q2"))
  expect_identical(q$late, c(FALSE, FALSE))
  expect_identical(q$answer, c(NA, "TRT01P"))
  expect_identical(.ai_api_answered(d)$send, "demographics-1")
})

test_that("6-6-6-4-2: not known what a request was sent with, and a questions file of before: as ever", {
  d <- kept_study()
  ask(d, "demographics-1", late_q2)
  expect_identical(tfl_ai_api_questions(d)$late, FALSE)
  late_answer(Q2 = "SAFFL")(d)
  ask(d, "demographics-1", character())
  expect_identical(nrow(tfl_ai_api_questions(d)), 0L)
  expect_identical(.ai_api_answers_before(d)$answer, "SAFFL")
})
