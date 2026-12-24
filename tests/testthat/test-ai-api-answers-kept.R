# An answer's text in the one line a decision has (6-6-6-4-3;
# R/ai_api_answers.R).  No request is sent: the questions are written as
# a reply's are.

kept_study <- function(env = parent.frame()) {
  d <- api_study(env)
  local_api_run_home(env)
  d
}
ask <- function(d, request, texts, blocker = FALSE) {
  qs <- lapply(texts, function(x) list(id = regmatches(x, regexpr("^Q[0-9]+", x)), text = x, blocker = blocker))
  .ai_api_questions_write(d, withr::local_tempdir(.local_envir = parent.frame()), request, qs)
}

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
