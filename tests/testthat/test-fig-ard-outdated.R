# #1389: a template figure's ARD (f_forest_hr) is shown as outdated when its
# definition changed: the one decision of .batch_reads_one(), as the official
# run and run_study() have

test_that("a template figure's ARD is built, outdated when its subgroups changed, built again after run_study()", {
  skip_on_cran()
  home <- withr_tempdir()
  old <- options(tflplanner.home = home)
  on.exit(options(old), add = TRUE)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  id <- "F-14-2-4"
  expect_identical(.fig_ard_reads(s$planner, id), id)
  suppressMessages(run_study(s, id))
  expect_identical(unname(.fig_ard_why(s, id)), "")
  # its subgroups changed in the report's file: the ARD is not made from the definition now
  f <- file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
  txt <- readLines(f)
  expect_true(any(grepl("subgroup_vars: [SEX, AGEGR1]", txt, fixed = TRUE)))
  writeLines(sub("subgroup_vars: [SEX, AGEGR1]", "subgroup_vars: [SEX]", txt, fixed = TRUE), f)
  s2 <- suppressMessages(open_study(s$path))
  expect_identical(unname(.fig_ard_why(s2, id)), paste0("ard:", id))
  st <- study_status(s2)
  expect_identical(st$why[st$output_id == id], paste0("ard:", id))
  # run_study() makes it again
  suppressMessages(run_study(s2, id))
  expect_identical(unname(.fig_ard_why(s2, id)), "")
})
