# #1389: a report is outdated when the ARD recorded in the run folder that
# made its RTF is not the definition now -- a table (an "ARD only" run
# after an analysis edit must not make it current) and a template figure
# (f_forest_hr).  One decision: .fig_ard_why(roots = the runs' folders),
# which study_status(), the report list and the picker read through
# .report_run_state().

fo_study <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  withr::local_options(tflplanner.home = home, .local_envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))
}
fo_row <- function(s, id) {
  st <- study_status(s)
  as.list(st[st$output_id == id, c("status", "why")])
}

test_that("a table is outdated after an analysis edit, an ARD-only run does not make it current, a run of the report does", {
  skip_on_cran()
  s <- fo_study()
  s <- suppressMessages(save_study(s))
  id <- "T-14-1-1"
  b <- suppressMessages(run_batch(s, parts = c("ard", "tfl"), only = id))
  expect_true(b$ok)
  s <- suppressMessages(open_study(s$path))
  expect_identical(fo_row(s, id)$status, "ok")
  # Ethnicity taken out of the categorical analysis, in the report's file
  f <- file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
  x <- readLines(f)
  i <- grep("^      - ETHNIC$", x)
  expect_length(i, 1L)
  writeLines(x[-i], f)
  s <- suppressMessages(save_study(suppressMessages(open_study(s$path))))
  expect_identical(fo_row(s, id), list(status = "outdated", why = paste0("ard:", id)))
  # the ARD made again alone: the RTF is still of the run before the edit
  Sys.sleep(1.1)
  suppressMessages(run_batch(s, parts = "ard", only = id))
  s <- suppressMessages(open_study(s$path))
  expect_identical(fo_row(s, id), list(status = "outdated", why = paste0("ard:", id)))
  # the report run (ARD, then the report): current
  Sys.sleep(1.1)
  suppressMessages(run_batch(s, parts = c("ard", "tfl"), only = id))
  s <- suppressMessages(open_study(s$path))
  expect_identical(fo_row(s, id)$status, "ok")
})

test_that("a template figure's ARD is built, outdated when its subgroups changed, ok again after the run", {
  skip_on_cran()
  s <- fo_study()
  s <- suppressMessages(save_study(s))
  id <- "F-14-2-4"
  expect_identical(.fig_ard_reads(s$planner, id), id)
  suppressMessages(run_batch(s, parts = c("ard", "tfl"), only = id))
  s <- suppressMessages(open_study(s$path))
  expect_identical(fo_row(s, id)$status, "ok")
  f <- file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
  txt <- readLines(f)
  expect_true(any(grepl("subgroup_vars: [SEX, AGEGR1]", txt, fixed = TRUE)))
  writeLines(sub("subgroup_vars: [SEX, AGEGR1]", "subgroup_vars: [SEX]", txt, fixed = TRUE), f)
  s <- suppressMessages(save_study(suppressMessages(open_study(s$path))))
  row <- fo_row(s, id)
  expect_identical(row$status, "outdated")
  expect_match(row$why, paste0("ard:", id), fixed = TRUE)
  Sys.sleep(1.1)
  suppressMessages(run_batch(s, parts = c("ard", "tfl"), only = id))
  s <- suppressMessages(open_study(s$path))
  expect_identical(fo_row(s, id)$status, "ok")
})
