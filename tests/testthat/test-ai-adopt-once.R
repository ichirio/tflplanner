# The check of a draft's R functions and the read of its YAML, made when the
# list is shown, at the click, at the copy and after it (6-5-1-6): one
# check for a draft that has not changed, with what the check reads the
# same; a changed draft, study file, option or version is checked again.
# The results are kept in the R session only.

# The example study with the demographics request's draft
aco_study <- function(root, where = NULL) {
  ad <- file.path(root, "adam")
  dir.create(ad, recursive = TRUE)
  for (x in c("adsl", "adae", "adrs", "adlb", "adtte")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(ad, paste0(x, ".xpt")))
  }
  d <- file.path(root, "study")
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner"),
                 adam = normalizePath(ad, winslash = "/"), quiet = TRUE, size = 3L)
  invisible(tfl_ai_migrate(d))
  ai_drafts_from_fixtures(d, only = "demographics-1")
  f <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  if (!is.null(where)) aco_where(f, where)
  d
}

aco_where <- function(f, where) {
  y <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
  y2 <- sub("  - id: AGE\n    method: continuous\n",
            sprintf("  - id: AGE\n    method: continuous\n    where: !r '%s'\n", where),
            y, fixed = TRUE)
  stopifnot(!identical(y, y2))
  writeLines(y2, f, useBytes = TRUE)
}

# how many times the check of the R ran in `code`
aco_count <- function(code) {
  n <- 0L
  orig <- tflplanner::tfl_ai_check_r
  testthat::local_mocked_bindings(tfl_ai_check_r = function(...) {
    n <<- n + 1L
    orig(...)
  }, .package = "tflplanner")
  force(code)
  n
}

test_that("6-5-1-6: an unchanged draft is checked once, with the same result", {
  skip_on_cran()
  skip_if_not_installed("haven")
  rm(list = ls(tflplanner:::.ai_check_cache), envir = tflplanner:::.ai_check_cache)
  d <- aco_study(withr::local_tempdir(), 'nchar(Sys.getenv(\"HOME\")) > 0')
  f <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  r1 <- NULL
  n1 <- aco_count(r1 <- tflplanner:::.ai_adopt_refused(d, f, "T-14-1-1"))
  expect_gte(n1, 1L)
  expect_match(r1[["T-14-1-1"]], "Sys.getenv", fixed = TRUE)
  r2 <- NULL
  n2 <- aco_count(r2 <- tflplanner:::.ai_adopt_refused(d, f, "T-14-1-1"))
  expect_identical(n2, 0L)
  expect_identical(r2, r1)
})

test_that("6-5-1-6: a changed draft is checked again, a refused one stays refused", {
  skip_on_cran()
  skip_if_not_installed("haven")
  rm(list = ls(tflplanner:::.ai_check_cache), envir = tflplanner:::.ai_check_cache)
  d <- aco_study(withr::local_tempdir())
  f <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  expect_length(tflplanner:::.ai_adopt_refused(d, f, "T-14-1-1"), 0L)
  clean <- readLines(f, encoding = "UTF-8")
  # (the draft changed to one that calls a function it may not)
  aco_where(f, 'nchar(Sys.getenv(\"HOME\")) > 0')
  r <- NULL
  n <- aco_count(r <- tflplanner:::.ai_adopt_refused(d, f, "T-14-1-1"))
  expect_gte(n, 1L)
  expect_match(r[["T-14-1-1"]], "Sys.getenv", fixed = TRUE)
  # (put back as it was, to the byte, LF on Windows too, as the app writes it:
  # its old md5, its old result -- and no check)
  con <- file(f, "wb")
  writeLines(clean, con, useBytes = TRUE)
  close(con)
  n_back <- aco_count(r_back <- tflplanner:::.ai_adopt_refused(d, f, "T-14-1-1"))
  expect_identical(n_back, 0L)
  expect_length(r_back, 0L)
})

test_that("6-5-1-6: a changed study file, option or version is checked again", {
  skip_on_cran()
  skip_if_not_installed("haven")
  rm(list = ls(tflplanner:::.ai_check_cache), envir = tflplanner:::.ai_check_cache)
  d <- aco_study(withr::local_tempdir())
  f <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  tflplanner:::.ai_adopt_refused(d, f, "T-14-1-1")
  expect_identical(aco_count(tflplanner:::.ai_adopt_refused(d, f, "T-14-1-1")), 0L)
  # (a file of the study's definition changed)
  y <- list.files(file.path(d, "spec"), "[.]yml$", full.names = TRUE)
  y <- y[!grepl("outputs", y)][1L]
  writeLines(c(readLines(y, warn = FALSE), "# changed"), y)
  expect_gte(aco_count(tflplanner:::.ai_adopt_refused(d, f, "T-14-1-1")), 1L)
  expect_identical(aco_count(tflplanner:::.ai_adopt_refused(d, f, "T-14-1-1")), 0L)
  # (an option tflspec reads)
  withr::local_options(tflspec.ard_functions = data.frame(call = "stats::sd", stringsAsFactors = FALSE))
  expect_gte(aco_count(tflplanner:::.ai_adopt_refused(d, f, "T-14-1-1")), 1L)
  # (a file in the study's own functions)
  fd <- file.path(d, "programs", "ard", "functions")
  dir.create(fd, recursive = TRUE)
  tflplanner:::.ai_adopt_refused(d, f, "T-14-1-1")
  writeLines("f <- function(x) x", file.path(fd, "f.R"))
  expect_gte(aco_count(tflplanner:::.ai_adopt_refused(d, f, "T-14-1-1")), 1L)
})

test_that("6-5-1-6: a draft that does not read is reported each time, and read once", {
  skip_on_cran()
  skip_if_not_installed("haven")
  rm(list = ls(tflplanner:::.ai_check_cache), envir = tflplanner:::.ai_check_cache)
  d <- aco_study(withr::local_tempdir())
  a <- file.path("ai", "spec", "outputs")
  f <- file.path(d, a, "T-14-1-1.yml")
  good <- readLines(f, encoding = "UTF-8")
  writeLines(c(good, "note: \"never closed"), f)
  n <- 0L
  orig <- tflspec::tfl_read_output
  testthat::local_mocked_bindings(tfl_read_output = function(...) {
    n <<- n + 1L
    orig(...)
  }, .package = "tflspec")
  e1 <- tflplanner:::.ai_adopt_errors(d, a, f, "T-14-1-1")
  e2 <- tflplanner:::.ai_adopt_errors(d, a, f, "T-14-1-1")
  expect_match(e1[["T-14-1-1"]], "cannot be read")
  expect_identical(e2, e1)
  expect_identical(n, 1L)
  # (mended: read again, no error)
  writeLines(good, f, useBytes = TRUE)
  expect_length(tflplanner:::.ai_adopt_errors(d, a, f, "T-14-1-1"), 0L)
  expect_identical(n, 2L)
})
