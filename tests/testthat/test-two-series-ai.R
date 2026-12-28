# The AI's work in a study of two template series: a request is for one
# (tflspec_v1), said before anything is written; a draft is checked and taken
# over as in a study of one, one of the other series too.

skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

test_that("requests are for tflspec_v1, said first; drafts of either series are checked and adopted", {
  acme_series(local_home())
  path <- ai_study()
  suppressMessages(tfl_copy_templates(path, series = "acme_v1"))
  expect_identical(.ai_study_series(path), "tflspec_v1")
  said <- character()
  withCallingHandlers(utils::capture.output(tfl_ai_prepare(
    path, file.path(ai_example, "onco_toc_shell.xlsx"), study_id = "XYZ-1", size = 3, overwrite = TRUE, add = TRUE)),
    message = function(m) {
      said <<- c(said, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
  expect_match(said[[1L]], "Series for the AI: tflspec_v1", fixed = TRUE)
  asked <- unlist(lapply(list.files(file.path(path, "ai"), "[.]md$", recursive = TRUE, full.names = TRUE), readLines,
                         encoding = "UTF-8", warn = FALSE))
  expect_true(any(grepl("tflspec_v1/t_summary", asked, fixed = TRUE)))
  expect_false(any(grepl("acme_v1", asked, fixed = TRUE)))
  # a draft of each series, checked together
  ai_drafts_of(path, "demographics-1")
  r <- .ai_requests(path)
  id <- trimws(strsplit(r$outputs[r$request == "demographics-1"], ",", fixed = TRUE)[[1L]])[[1L]]
  f <- file.path(path, "ai", "spec", "outputs", paste0(id, ".yml"))
  y <- readLines(f, encoding = "UTF-8", warn = FALSE)
  expect_true(any(grepl("tflspec_v1/", y, fixed = TRUE)))
  one <- suppressMessages(tfl_ai_collect_answers(path))
  state <- function(x) x$reports[x$reports$output_id == id, c("status", "problems_text")]
  expect_true(state(one)$status %in% c("ok", "warning"))
  writeLines(gsub("tflspec_v1/", "acme_v1/", y, fixed = TRUE), f, useBytes = TRUE)
  two <- suppressMessages(tfl_ai_collect_answers(path))
  expect_identical(state(two)$status, state(one)$status)
  ai_adopt_all(path)
  p <- open_study(path)$planner
  expect_identical(.report_series(p, id), "acme_v1")
})

test_that("a study whose series are both others: the AI's stop names them, before anything is written", {
  home <- local_home()
  acme_series(home)
  acme_series(home, "beta_v1")
  s <- new_study("S1")
  unlink(file.path(.series_copy_root(s$path), "tflspec_v1"), recursive = TRUE)
  suppressMessages(tfl_copy_templates(s$path, series = c("acme_v1", "beta_v1")))
  expect_error(.ai_series_said(s$path), "several series (acme_v1, beta_v1), and the AI writes for one: tflspec_v1", fixed = TRUE)
  expect_error(suppressMessages(tfl_ai_prepare(s$path, file.path(ai_example, "onco_toc_shell.xlsx"))), "the AI writes for one")
  expect_false(dir.exists(file.path(s$path, "ai", "requests")))
})
