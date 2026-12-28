# add_standard_defaults() writes the study's object (tflplanner#1513, step 8):
# what it adds is what the files give when read, and the file's own words stay.

# the study's parts of the object, without the stamps of a save
study_said <- function(p) {
  st <- p$spec$study
  y <- st$study
  y$updated <- y$tflplanner <- NULL
  list(study = y, data = st$data, options = st$options)
}

bare_study <- function(id, env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(create_study(id, series = "tflspec_v1", planner = new_planner(), home = home))
}
reopened <- function(id) suppressMessages(open_study(id, home = getOption("tflplanner.home")))
saved <- function(s, p) {
  s$planner <- p
  suppressMessages(save_study(s, home = getOption("tflplanner.home")))
}

test_that("the company's defaults are in the study's object, identical to what its files give", {
  skip_on_cran()
  s <- bare_study("SD1")
  s <- reopened("SD1")
  p <- add_standard_defaults(s$planner, "SD1")
  expect_true(all(c("report", "tokens", "populations", "datasets") %in% attr(p, "added")))
  saved(s, p)
  a <- reopened("SD1")
  expect_identical(study_said(p), study_said(a$planner))
  # nothing left to add: nothing written
  again <- add_standard_defaults(a$planner, "SD1")
  expect_length(attr(again, "added"), 0L)
  expect_identical(again$spec$text, a$planner$spec$text)
})

test_that("the company's defaults leave the file's own words", {
  skip_on_cran()
  s <- bare_study("SD2")
  yml <- file.path(s$path, "study.yml")
  x <- readLines(yml, encoding = "UTF-8")
  x <- append(x, "  file: mine-{output_id}.rtf  # the study's own", after = grep("^settings:$", x))
  writeLines(x, yml, useBytes = TRUE)
  opt <- file.path(s$path, "spec", "options.yml")
  writeLines(c(readLines(opt, encoding = "UTF-8"), "# our words", "tokens:", "  COMPANY: Mine"), opt, useBytes = TRUE)
  s <- reopened("SD2")
  p <- add_standard_defaults(s$planner, "SD2")
  expect_false(any(c("report", "tokens") %in% attr(p, "added")))
  saved(s, p)
  expect_true("  file: mine-{output_id}.rtf  # the study's own" %in% readLines(yml, encoding = "UTF-8"))
  expect_true(all(c("# our words", "  COMPANY: Mine") %in% readLines(opt, encoding = "UTF-8")))
})

test_that("the report's file names and the company's tokens are in the object as soon as they are added", {
  skip_on_cran()
  s <- bare_study("SD4")
  std <- .standard_planner("SD4")
  # (the analysis sets and data catalog already there: nothing else to add)
  p <- reopened("SD4")$planner
  p <- set_ard_rows(p, "populations", "", std$ard$populations)
  p <- set_ard_rows(p, "datasets", NA, std$ard$datasets)
  s <- saved(reopened("SD4"), p)
  p <- add_standard_defaults(reopened("SD4")$planner, "SD4")
  expect_identical(sort(attr(p, "added")), c("report", "tokens"))
  saved(reopened("SD4"), p)
  expect_identical(study_said(p), study_said(reopened("SD4")$planner))
})
