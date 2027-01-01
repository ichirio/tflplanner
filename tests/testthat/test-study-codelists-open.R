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

test_that("one report whose ARD definition is not valid leaves the others' lists and fingerprints as they are", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  cl0 <- .study_codelists(s$planner)
  h0 <- .ard_hash_now(s, "14.1.1")
  expect_false(is.na(h0))
  # 14.1.2 gets the analyses of 14.1.1 without their data: not valid
  p <- s$planner
  full <- tflspec::tfl_template_to_spec(p$spec$outputs[["14.1.1"]], p$spec$study)
  o <- p$spec$outputs[["14.1.2"]]
  o$template <- c("tflspec_v1/page_standard", "tflspec_v1/style_table")
  o$ard <- full$ard["analyses"]
  p$spec$outputs[["14.1.2"]] <- o
  expect_error(.ard_spec(p$ard), class = "tflspec_spec_error")
  s$planner <- p
  cl1 <- expect_no_error(.study_codelists(p))
  # (the invalid report's part is left out; the others' rows are the same)
  expect_false("14.1.2" %in% cl1$output_id)
  keep <- cl0$output_id != "14.1.2"
  key <- function(x) sort(do.call(paste, c(lapply(x, as.character), sep = "\r")))
  expect_identical(key(cl1), key(cl0[keep, , drop = FALSE]))
  expect_identical(.ard_hash_now(s, "14.1.1"), h0)
})

test_that("the study's facts for a draft say a report takes a list by its variable's name (SR1546)", {
  local_home()
  s <- new_study("S1")
  facts <- paste(.ai_study_facts(s$path), collapse = "\n")
  expect_match(facts, "takes the list without naming it", fixed = TRUE)
})
