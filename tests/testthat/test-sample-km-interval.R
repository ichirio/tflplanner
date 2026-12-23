# T-14-2-2 (the KM table of the sample) has the median's interval by the log-log
# transformation (SR0391); a median not estimable with a lower limit prints
# "NE (192, NE)", as the KM figure does, not "NE" alone.

test_that("the KM table prints the median's log-log interval, and NE with its lower limit", {
  skip_on_cran()
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if(length(tflplanner:::.sample_missing()) > 0L, "packages the sample's programs need are missing")
  home <- withr_tempdir()
  old <- options(tflplanner.home = home)
  on.exit(options(old), add = TRUE)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(create_sample_study(run = FALSE))
  b <- suppressMessages(run_batch(s, c("ard", "tfl"), only = "T-14-2-2"))
  expect_true(b$ok)
  rtf <- list.files(s$path, "T-14-2-2[.]rtf$", recursive = TRUE, full.names = TRUE)
  expect_length(rtf, 1L)
  txt <- paste(readLines(rtf[[1L]], warn = FALSE), collapse = "\n")
  expect_match(txt, "173 (87, 345)", fixed = TRUE)
  expect_match(txt, "NE (192, NE)", fixed = TRUE)
  expect_match(txt, "log-log transformation", fixed = TRUE)
})
