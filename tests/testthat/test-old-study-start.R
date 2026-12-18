# Old studies at the start (1-1-8-3, 1-1-8-4, 1-1-8-6): no study opened to
# find out, the list's row from a small summary, its version from study.yml's
# head, and an old study opened last not opened when a session starts.

old_spec_form <- function(path) {
  f <- file.path(path, "study.yml")
  l <- readLines(f, encoding = "UTF-8")
  writeLines(sub("^spec_version:.*$", "spec_version: 1", l), f, useBytes = TRUE)
}

test_that("the list reads a summary kept beside the state, and follows the state", {
  local_home()
  two_studies()
  l <- list_studies()
  expect_setequal(l$study_id, c("S1", "S2"))
  expect_false(any(l$old))
  expect_identical(l$saved_with[[1L]], as.character(utils::packageVersion("tflplanner")))
  expect_equal(l$reports, c(1L, 1L))
  expect_true(file.exists(.summary_file("S1")))
  # (the state saved again: the summary made again from it)
  s1 <- open_study("S1")
  s1$planner <- add_output(s1$planner, "C", process_code = "c <- 3")
  save_study(s1)
  expect_equal(list_studies()$reports[list_studies()$study_id == "S1"], 2L)
  # (a summary that cannot be read: made again)
  writeLines("{", .summary_file("S2"))
  expect_equal(list_studies()$reports[list_studies()$study_id == "S2"], 1L)
})

test_that("a study of another SPEC form is marked old, from study.yml's head", {
  local_home()
  two_studies()
  s1 <- open_study("S1")
  old_spec_form(s1$path)
  l <- list_studies()
  expect_true(l$old[l$study_id == "S1"])
  expect_false(.opens_at_start("S1"))
  expect_true(.opens_at_start("S2"))
  expect_false(.opens_at_start("NONE"))
  ids <- .study_list_ids(l, t = identity)
  expect_match(ids[l$study_id == "S1"], "(old, last saved with ", fixed = TRUE)
  expect_false(grepl("old", ids[l$study_id == "S2"], fixed = TRUE))
})

test_that("a state of an earlier form is old", {
  expect_true(.study_is_old(list(files = TRUE, format = .state_format - 1L), list(found = FALSE)))
  expect_true(.study_is_old(list(files = FALSE, format = .state_format), list(found = FALSE)))
  expect_false(.study_is_old(list(files = TRUE, format = .state_format), list(found = FALSE)))
  d <- data.frame(study_id = "A", folder = TRUE, old = TRUE, saved_with = NA_character_)
  expect_identical(.study_list_ids(d), "A (old)")
})

test_that("an old study opened last is not opened when a session starts", {
  skip_on_cran()
  local_home()
  two_studies()
  s1 <- open_study("S1")
  old_spec_form(s1$path)
  .set_config("last_study", "S1")
  shiny::testServer(function(input, output, session)
    app_server(input, output, session, NULL), {
    expect_null(session$userData$rv$study)
  })
})
