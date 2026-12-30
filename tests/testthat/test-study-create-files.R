# 1-2-3-1, 1-2-4, 1-2-4-1: what creating a study writes

sc_series <- function(env = parent.frame()) {
  src <- tflspec::tfl_series_dir(test_series)
  tmp <- withr_tempdir(env)
  file.copy(src, tmp, recursive = TRUE)
  tmp
}

test_that("1-2-3-1: the company series' values: are in the study's copy of the series", {
  skip_on_cran()
  local_home()
  tmp <- sc_series()
  f <- file.path(tmp, test_series, tflspec::.series_spec_file())
  lines <- .values_block_set(readLines(f, warn = FALSE), list(any_row_label = "Company label"))
  writeLines(lines, f)
  # (undone before local_home() is: on.exit(add = TRUE) would put the removed
  # home's folder back after it, for every later file of this R)
  withr::local_options(tflspec.series_dir = tmp)
  s <- suppressMessages(new_study("VAL1"))
  y <- yaml::read_yaml(file.path(s$path, "spec", "series", test_series, tflspec::.series_spec_file()))
  expect_identical(y$values$any_row_label, "Company label")
  # a value changed in the company series afterwards does not change the study's
  writeLines(.values_block_set(readLines(f, warn = FALSE), list(any_row_label = "Changed later")), f)
  y2 <- yaml::read_yaml(file.path(s$path, "spec", "series", test_series, tflspec::.series_spec_file()))
  expect_identical(y2$values$any_row_label, "Company label")
})

test_that("1-2-4, 1-2-4-1: a new study has study.yml, spec/toc.yml and the series copy's copied.yml, and no format key in study.yml", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(new_study("FILES1"))
  expect_true(file.exists(file.path(s$path, "study.yml")))
  expect_true(file.exists(file.path(s$path, "spec", "toc.yml")))
  expect_true(file.exists(file.path(s$path, "spec", "series", test_series, "copied.yml")))
  y <- yaml::read_yaml(file.path(s$path, "study.yml"))
  keys <- names(unlist(y))
  expect_false(any(grepl("font|rounding|decimal|margin|orientation|paper|style|page", keys, ignore.case = TRUE)))
})
