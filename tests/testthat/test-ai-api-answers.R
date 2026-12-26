# The AI API's questions answered (spec 6-6-6-3, 6-6-6-4, 6-6-6-6,
# 6-6-6-7).  The study, the key and the mock transport: helper-ai-api.R.

# The request a body was for (its batch line)
api_body_request <- function(b) {
  sub("^.*This run's batch is this one request: ([^ ]+)[.] .*$", "\\1", b$messages[[1L]]$content[[1L]]$text)
}
api_file <- function(path, lines) sprintf("<file path=\"%s\">\n%s\n</file>\n", path, paste(lines, collapse = "\n"))

test_that("6-6-6-3, 6-6-6-4, 6-6-6-6, 6-6-6-7: answers into decisions.md; only the changed requests sent again", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  local_mocked_bindings(.ai_api_repair_rounds = function(study_dir) 0L)
  head <- readLines(file.path(d, "ai", "decisions.md"), encoding = "UTF-8")
  d1 <- "- D1 [T-14-1-1] treatment_var.SAF: TRT01A (default, Q1)"
  d2 <- "- D2 [T-14-3-1] teae.where: TRTEMFL == \"Y\" (default, Q2)"
  good <- api_study_cache$good
  dm <- paste0(api_file("spec/outputs/T-14-1-1.yml", good[["T-14-1-1"]]), api_file("decisions.md", c(head, d1)),
               "<questions>\nQ1 [demographics-1] T-14-1-1: TRT01A or TRT01P? -- default taken: TRT01A\n",
               "</questions>\n<summary>done</summary>")
  ae <- paste0(api_file("spec/outputs/T-14-3-1.yml", good[["T-14-3-1"]]), api_file("decisions.md", c(head, d1, d2)),
               "<questions>\nQ2 [ae-1] T-14-3-1: which events are treatment-emergent? ",
               "-- default taken: TRTEMFL == \"Y\"\n</questions>\n<summary>done</summary>")
  lb <- paste0("<questions>\nQ3 BLOCKER [labs-1] T-14-3-5: which parameters? ALT, AST or all\n",
               "</questions>\n<summary>not written</summary>")
  # (demographics-1's second reply: an older decisions.md, sent before the answers)
  seen <- local_api_mock(list(
    `demographics-1` = list(api_reply(dm), api_reply(paste0(api_file("decisions.md", c(head, d1, d2)),
                                                             "<questions></questions>"))),
    `ae-1` = list(api_reply(ae), api_reply(draft_reply("T-14-3-1", good[["T-14-3-1"]]))),
    `labs-1` = list(api_reply(lb), api_reply("<questions></questions><summary>done</summary>"))))
  suppressMessages(tfl_ai_api_run(d, requests = c("demographics-1", "ae-1", "labs-1"), connection = "claude"))
  expect_length(seen$bodies, 3L)

  q <- tfl_ai_api_questions(d)
  expect_identical(q$request, c("demographics-1", "ae-1", "labs-1"))
  expect_identical(q$id, c("Q1", "Q2", "Q3"))
  expect_identical(q$blocker, c(FALSE, FALSE, TRUE))
  expect_identical(q$default_taken, c("TRT01A", "TRTEMFL == \"Y\"", NA))
  expect_identical(q$answered, c(FALSE, FALSE, FALSE))

  # 6-6-6-4: the defaults' lines replaced, the BLOCKER's added; 6-6-6-6: nothing sent
  msgs <- capture_messages(res <- tfl_ai_api_answer(d, list(Q1 = "TRT01A", Q2 = "TRTEMFL == \"Y\" & AESER == \"Y\"",
                                                            Q3 = "ALT and AST")))
  expect_length(seen$bodies, 3L)
  expect_true(any(grepl("Nothing was sent", msgs, fixed = TRUE)))
  expect_identical(res$request, c("demographics-1", "ae-1", "labs-1"))
  expect_identical(res$differs, c(FALSE, TRUE, TRUE))
  answered <- c("- D1 [T-14-1-1] treatment_var.SAF: TRT01A (answer, Q1, demographics-1)",
                "- D2 [T-14-3-1] teae.where: TRTEMFL == \"Y\" & AESER == \"Y\" (answer, Q2, ae-1)",
                "- D3 [T-14-3-5] labs-1 Q3: ALT and AST (answer, Q3, labs-1)")
  expect_identical(readLines(file.path(d, "ai", "decisions.md"), encoding = "UTF-8"), c(head, answered))
  q <- tfl_ai_api_questions(d)
  expect_identical(q$answered, c(TRUE, TRUE, TRUE))
  expect_identical(q$answer[2L], "TRTEMFL == \"Y\" & AESER == \"Y\"")

  # 6-6-6-7: demographics-1 (the default) is not sent; ae-1 and labs-1 (a BLOCKER) are
  res <- suppressMessages(tfl_ai_api_resend_answered(d, connection = "claude"))
  sent <- vapply(seen$bodies[-(1:3)], api_body_request, "")
  expect_identical(sent, c("ae-1", "labs-1"))
  expect_identical(res$request, c("ae-1", "labs-1"))
  expect_identical(attr(res, "skipped"),
                   data.frame(request = "demographics-1", reason = "every answer is the default it took",
                              stringsAsFactors = FALSE))
  expect_match(seen$bodies[[4L]]$messages[[1L]]$content[[1L]]$text, answered[2L], fixed = TRUE)
  # (sent again, their questions are written anew)
  expect_identical(tfl_ai_api_questions(d)$request, "demographics-1")
  # 6-6-6-4-2: the new replies ask nothing: their answers are "given before", still lines of the file
  before <- sub("(answer,", "(answered before,", answered, fixed = TRUE)
  expect_identical(readLines(file.path(d, "ai", "decisions.md"), encoding = "UTF-8"),
                   c(head, answered[1L], before[2:3]))
  expect_identical(.ai_api_answers_before(d)$answer, c("TRTEMFL == \"Y\" & AESER == \"Y\"", "ALT and AST"))

  # 6-6-6-3: a reply whose decisions.md is older than the answers keeps them
  suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_identical(readLines(file.path(d, "ai", "decisions.md"), encoding = "UTF-8"), c(head, before))
})
