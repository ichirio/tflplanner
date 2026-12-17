# The company's series are in the home's standards/series wherever the home
# is (canon 11-12, 11-16; tflplanner#996): the screens and the R functions
# read the same folder, .home_series_dir().  Fictional series only.

# a home that is not R_user_dir(), with a company series acme_v1 (tflspec_v1
# under another name) in its standards/series; the option tflspec reads put
# back after the test
hs_home <- function(env = parent.frame()) {
  was <- .series_opt[["tflspec.series_dir"]]
  withr::defer(.series_opt[["tflspec.series_dir"]] <- was, envir = env)
  withr::local_options(tflspec.series_dir = NULL, .local_envir = env)
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  withr::defer(options(old), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  sdir <- file.path(home, "standards", "series")
  dir.create(sdir, recursive = TRUE, showWarnings = FALSE)
  file.copy(tflspec::tfl_series_dir("tflspec_v1"), sdir, recursive = TRUE)
  file.rename(file.path(sdir, "tflspec_v1"), file.path(sdir, "acme_v1"))
  f <- file.path(sdir, "acme_v1", "series.yml")
  writeLines(sub("^name: tflspec_v1$", "name: acme_v1", readLines(f, encoding = "UTF-8")), f,
             useBytes = TRUE)
  home
}

test_that("the home's series folder is <home>/standards/series, the home moved or not", {
  home <- withr_tempdir()
  expect_identical(.home_series_dir(home), file.path(home, "standards", "series"))
  withr::local_options(tflplanner.home = home)
  expect_identical(.home_series_dir(), file.path(normalizePath(home, "/", mustWork = FALSE),
                                                 "standards", "series"))
})

test_that("R functions: a moved home's series is listed, copied by create_study() and in the programs' folders", {
  skip_on_cran()
  home <- hs_home()
  sdir <- .home_series_dir()
  # (no screen opened: tflplanner tells tflspec its home itself, #1047 step 1)
  expect_true("acme_v1" %in% .series_names())
  src <- .copy_find("acme_v1")
  expect_identical(src$path, normalizePath(file.path(sdir, "acme_v1"), "/"))
  expect_identical(src$source, "user")
  expect_true(normalizePath(sdir, "/", mustWork = FALSE) %in%
                normalizePath(.program_series_dirs(), "/", mustWork = FALSE))
  s <- suppressMessages(create_study("HS-001", series = "acme_v1"))
  expect_true(file.exists(file.path(s$path, "spec", "series", "acme_v1", "series.yml")))
  expect_setequal(list.files(file.path(s$path, "spec", "series", "acme_v1", "templates")),
                  list.files(file.path(sdir, "acme_v1", "templates")))
})

test_that("screens: the new-study dialog offers a moved home's series", {
  hs_home()
  sel <- as.character(.series_select_input("new_series"))
  expect_match(sel, "acme_v1", fixed = TRUE)
})
