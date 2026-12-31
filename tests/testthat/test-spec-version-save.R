# SR0011: a SPEC file with no `spec_version:` is read as it is and is not
# written for that line alone; a file written for another change gets the
# line.  A number a person wrote stays as it is.

skip_if_quick()

sv_study <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  list(study = s, home = home, path = s$path)
}

sv_raw <- function(f) readBin(f, "raw", file.size(f))

test_that("a file without spec_version, nothing changed: not written, no notice (SR0011)", {
  skip_on_cran()
  k <- sv_study()
  rel <- c("data.yml", "defaults.yml", "options.yml", "toc.yml")
  for (r in rel) {
    f <- file.path(k$path, "spec", r)
    l <- readLines(f, encoding = "UTF-8", warn = FALSE)
    writeLines(c("# checked by the statistician", "", l[!grepl("^spec_version:", l)], "", "# end"), f, useBytes = TRUE)
  }
  was <- lapply(file.path(k$path, "spec", rel), sv_raw)
  s <- suppressMessages(open_study("SAMPLE-01", home = k$home))
  # (only a report is changed: its title)
  p <- s$planner
  id <- p$outputs$output_id[1L]
  p <- .set_report_label(p, p$outputs$output_id[1L], "An edited description")
  s$planner <- p
  s <- suppressMessages(save_study(s, home = k$home))
  # (the toc has the changed report's own entry: the other three as they were)
  expect_identical(lapply(file.path(k$path, "spec", rel), sv_raw)[1:3], was[1:3])
})

test_that("a file without spec_version that is changed: the change and the one line, nothing else (SR0011)", {
  skip_on_cran()
  k <- sv_study()
  f <- file.path(k$path, "spec", "options.yml")
  l <- readLines(f, encoding = "UTF-8", warn = FALSE)
  writeLines(l[!grepl("^spec_version:", l)], f, useBytes = TRUE, sep = "\r\n")
  s <- suppressMessages(open_study("SAMPLE-01", home = k$home))
  before <- readLines(f, encoding = "UTF-8", warn = FALSE)
  now <- tflspec::tfl_study_rounding(s$planner$spec$study)
  s$planner <- .spec_set_rounding(s$planner, if (identical(now, "r")) "sas" else "r")
  s <- suppressMessages(save_study(s, home = k$home))
  after <- readLines(f, encoding = "UTF-8", warn = FALSE)
  expect_identical(after[1L], paste0("spec_version: ", tflspec::.spec_version))
  expect_identical(sum(grepl("^spec_version:", after)), 1L)
  # (two lines differ: the version and the rounding)
  expect_length(setdiff(after, before), 2L)
  expect_length(setdiff(before, after), 1L)
  # (a file with CRLF line ends keeps them)
  r <- sv_raw(f)
  expect_identical(sum(r == as.raw(13L)), sum(r == as.raw(10L)))
})

test_that("a number a person wrote stays unless the file is changed; no notice for it (SR0011)", {
  skip_on_cran()
  k <- sv_study()
  f <- file.path(k$path, "spec", "defaults.yml")
  l <- readLines(f, encoding = "UTF-8", warn = FALSE)
  l[grepl("^spec_version:", l)] <- "spec_version: 2"
  writeLines(l, f, useBytes = TRUE)
  was <- sv_raw(f)
  expect_true(.spec_file_same(k$path, file.path("spec", "defaults.yml"), l))
  expect_false(.spec_file_same(k$path, file.path("spec", "defaults.yml"),
                               c("spec_version: 3", l[!grepl("^spec_version:", l)])))
  expect_identical(sv_raw(f), was)
})
