# The reports' code lists are one thing for the page, the ARD program, the
# preview and the fingerprint: .study_codelists() gives what tflspec gives
# for the study and its reports (SR1546, SR1548) -- the study's own lists
# (defaults.yml) by a variable's name where the report does not define it.

test_that(".study_codelists(): the study's lists by name, a report that names its own list untouched", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  cl <- .study_codelists(s$planner)
  open <- cl[!is.na(cl$open) & cl$open, , drop = FALSE]
  # (14.1.1 counts by TRT01P and names no list for it: the study's list)
  expect_true(any(open$output_id == "14.1.1" & open$variable == "TRT01P"))
  # (14.1.6 has a list of its own for RACE: not the study's)
  expect_false(any(open$output_id == "14.1.6" & open$variable == "RACE"))
  expect_true(any(cl$output_id == "14.1.6" & cl$variable == "RACE" & is.na(cl$open)))
})

test_that("a study's list changed makes the ARD program another (the ARD is old)", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  p <- s$planner
  code <- function(p) ard_program_code(.with_figures(.ard_spec(p$ard), p), "14.1.1", dir = s$path,
                                       codelists = .study_codelists(p),
                                       date = as.Date("2026-12-28"))
  before <- code(p)
  expect_true(any(grepl("cl_trt01p", before, fixed = TRUE)))
  arms <- study_codelist(p, "TRT01P")
  p2 <- set_study_codelist(p, "TRT01P", data.frame(value = rev(arms$value), label = rev(arms$label)))
  expect_false(identical(code(p2), before))
  # the same list again: the same program
  expect_identical(code(set_study_codelist(p2, "TRT01P", data.frame(value = arms$value, label = arms$label))), before)
})

test_that("a study with no lists: no code lists, as before", {
  skip_on_cran()
  local_home()
  s <- new_study("NOLISTS")
  expect_null(.study_codelists(s$planner))
})
