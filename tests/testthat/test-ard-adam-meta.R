# The ARD programs are written from the definition the preview runs: the
# study's ADaM metadata (define.xml: a variable's code list) is on it, so a
# program keeps the zero rows of a listed variable as the preview does.

test_that("SR1389: the definition the ARD programs are written from has the study's adam_meta", {
  skip_on_cran()
  home <- withr::local_tempdir()
  withr::local_options(tflplanner.home = home)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(create_sample_study(run = FALSE))
  p <- s$planner
  spec <- .with_figures(.ard_spec(p$ard), p)
  expect_true("RACE" %in% spec$adam_meta$variables$variable)
  # (the program of T-14-1-1C is written with it: its RACE keeps its zero rows)
  code <- paste(.ard_program_code(.ard_specs_by_report(spec)("T-14-1-1C"), "T-14-1-1C", dir = s$path), collapse = "\n")
  expect_match(code, "RACE", fixed = TRUE)
  expect_false(grepl("any_of(\"RACE\") & where(is.factor), droplevels", gsub("\\s+", " ", code), fixed = TRUE))
})
