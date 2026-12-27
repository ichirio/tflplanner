# 5-2-6-1, 8-5-5-1: a run's ZIP and the study's ZIP as R functions, the ones
# the Run tab and the Study tab download

za_study <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "ws")))
  s <- new_study("ZA", planner = add_output(new_planner(), "DM", process_code = "x <- 1"))
  d <- file.path(s$path, "runs", "20260101_100000_all")
  put <- function(f, x = "x") {
    dir.create(dirname(file.path(d, f)), recursive = TRUE, showWarnings = FALSE)
    writeLines(x, file.path(d, f))
  }
  put("output/tfl/DM.rtf", "{\\rtf1 DM}")
  put("logs/tfl/DM.log")
  put("code/programs/tfl/DM.R")
  utils::write.csv(data.frame(part = "tfl", program = "programs/tfl/DM.R", status = "OK",
                              errors = 0L, warnings = 0L, seconds = 1.5, note = ""),
                   file.path(d, "run.csv"), row.names = FALSE)
  writeLines(c("Batch : test", "Finished : 2026-01-01 10:00:30"), file.path(d, "batch.txt"))
  dir.create(file.path(s$path, "data", "adam"), recursive = TRUE, showWarnings = FALSE)
  writeLines("a,b", file.path(s$path, "data", "adam", "adsl.csv"))
  s
}

test_that("5-2-6-1: zip_batch() writes the run's output, or all its files, as a ZIP", {
  skip_on_cran()
  s <- za_study()
  b <- "20260101_100000_all"
  f <- tempfile(fileext = ".zip")
  zip_batch(s, b, f)
  nm <- utils::unzip(f, list = TRUE)$Name
  expect_true(paste0(b, "/output/tfl/DM.rtf") %in% nm)
  expect_true(paste0(b, "/run.csv") %in% nm)
  expect_false(any(grepl("/code/", nm)))
  g <- tempfile(fileext = ".zip")
  zip_batch(s, b, g, what = "all")
  expect_true(any(grepl("/code/programs/tfl/DM.R$", utils::unzip(g, list = TRUE)$Name)))
  expect_error(zip_batch(s, "nope", f), "has no run")
  testthat::local_mocked_bindings(.zip_limit_mb = function(...) 0)
  expect_error(zip_batch(s, b, f, what = "all"), "Over the ZIP download limit")
})

test_that("8-5-5-1: export_study_zip() writes the study folder, its data only with data = TRUE", {
  skip_on_cran()
  s <- za_study()
  f <- tempfile(fileext = ".zip")
  expect_identical(export_study_zip(s, f), f)
  nm <- utils::unzip(f, list = TRUE)$Name
  expect_true(any(grepl("study.yml$", nm)))
  expect_false(any(grepl("adsl.csv$", nm)))
  g <- tempfile(fileext = ".zip")
  export_study_zip(s, g, data = TRUE)
  expect_true(any(grepl("adsl.csv$", utils::unzip(g, list = TRUE)$Name)))
  expect_error(export_study_zip(new_planner(), f), "is a study")
})

test_that("6-6-6-4-1: a write of ai/decisions.md going on is not in the study's ZIP: no lock folder, no file beside it", {
  skip_on_cran()
  s <- za_study()
  ai <- file.path(s$path, "ai")
  dir.create(file.path(ai, ".decisions.lock"), recursive = TRUE)
  writeLines("# Decisions", file.path(ai, "decisions.md"))
  writeLines("half", file.path(ai, ".decisions-1a2b.tmp"))
  writeLines("half", file.path(ai, ".decisions-now-1a2b"))
  f <- tempfile(fileext = ".zip")
  export_study_zip(s, f)
  nm <- utils::unzip(f, list = TRUE)$Name
  expect_true(any(grepl("ai/decisions[.]md$", nm)))
  expect_false(any(grepl("[.]decisions", nm)))
  # with the data: the same
  g <- tempfile(fileext = ".zip")
  export_study_zip(s, g, data = TRUE)
  nm <- utils::unzip(g, list = TRUE)$Name
  expect_true(any(grepl("ai/decisions[.]md$", nm)))
  expect_false(any(grepl("[.]decisions", nm)))
})
