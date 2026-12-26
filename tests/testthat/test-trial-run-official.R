# 4-1-7-1: a trial runs the same program as an official run does: its RTF is
# the official run's, byte for byte but for the time stamp and the program's
# path in the footer; its ARD file is the run's.

tro_held <- new.env()
tro_study <- function() {
  if (is.null(tro_held$id)) {
    tro_held$id <- suppressMessages(sample_study_copy())$meta$study_id
  }
  s <- suppressMessages(open_study(tro_held$id))
  unlink(file.path(s$path, "trial"), recursive = TRUE, force = TRUE)
  s
}
tro_wait <- function(s, id, secs = 300) {
  t0 <- Sys.time()
  repeat {
    x <- .trial_state(s, id)
    if (!x$state %in% c("waiting", "running")) return(x)
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > secs) stop("the trial did not end")
    Sys.sleep(0.3)
  }
}
# an RTF without what differs by run: the time stamp and the program's path
tro_rtf <- function(f) {
  x <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  x <- gsub("[0-9]{2}[A-Za-z]{3}[0-9]{4}(:| )?([0-9]{2}:[0-9]{2}(:[0-9]{2})?)?", "<time>", x)
  x <- gsub("[0-9]{4}-[0-9]{2}-[0-9]{2}[ T][0-9]{2}:[0-9]{2}(:[0-9]{2})?", "<time>", x)
  gsub("[^ \\\\{}\"]*programs/tfl/[^ \\\\{}\"]*", "<program>", x)
}
tro_official <- function(s, ids) {
  b <- suppressMessages(run_batch(s, c("ard", "tfl"), only = ids))
  expect_true(b$ok)
  b$batch
}
tro_ard <- function(dir, id) readRDS(file.path(dir, "output", "ard", "report", paste0(id, ".rds")))

test_that("a table: the trial's RTF and ARD are the official run's, with an ARD given or not", {
  skip_on_cran()
  withr::defer(.trial_end())
  id <- "T-14-1-3"
  s <- tro_study()
  run <- tro_official(s, id)
  rtf <- file.path(run, report_info(s$planner, id)$file)
  official <- tro_ard(run, id)
  # the ARD program runs in the trial
  .trial_start(s, id, NULL)
  x <- tro_wait(s, id)
  expect_identical(x$state, "done")
  expect_identical(tro_rtf(x$rtf), tro_rtf(rtf))
  mine <- tro_ard(dirname(dirname(dirname(x$rtf))), id)
  expect_identical(mine, official)
  # the preview's ARD given: the trial's file is the run's (columns, order,
  # classes, values, population_id included)
  given <- official
  given$output_id <- NULL
  given$population_id <- NULL
  .trial_start(s, id, given)
  y <- tro_wait(s, id)
  expect_identical(y$state, "done")
  expect_identical(tro_rtf(y$rtf), tro_rtf(rtf))
  expect_identical(tro_ard(dirname(dirname(dirname(y$rtf))), id), official)
})

test_that("a figure and a listing: the trial's RTF is the official run's", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("TFLPLANNER_HEAVY"), "true"), "heavy test: set TFLPLANNER_HEAVY=true")
  withr::defer(.trial_end())
  s <- tro_study()
  ids <- c("F-14-2-4", "L-16-2-7")
  run <- tro_official(s, ids)
  for (id in ids) {
    .trial_start(s, id, NULL)
    x <- tro_wait(s, id)
    expect_identical(x$state, "done")
    expect_identical(tro_rtf(x$rtf), tro_rtf(file.path(run, report_info(s$planner, id)$file)), label = id)
  }
})

test_that("unsaved changes -- a series value, the report's page and an argument -- are in the trial's RTF", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("TFLPLANNER_HEAVY"), "true"), "heavy test: set TFLPLANNER_HEAVY=true")
  withr::defer(.trial_end())
  id <- "T-14-1-3"
  s <- tro_study()
  p <- s$planner
  p$series_edits <- list(tflspec_v1 = list(count_cell = "\"{n} [{p:.1f%}]\""))
  p <- set_page_arg(p, id, "rtf_page", "margin_left_in", "0.6")
  p <- set_card_arg(p, id, "plan_paginate_rows", "max_rows", "5")
  s$planner <- p
  .trial_start(s, id, NULL)
  x <- tro_wait(s, id)
  expect_identical(x$state, "done")
  txt <- paste(readLines(x$rtf, warn = FALSE), collapse = "\n")
  expect_match(txt, "[", fixed = TRUE)
  # what a save and an official run make of the same changes
  s <- suppressMessages(save_study(s))
  run <- tro_official(s, id)
  expect_identical(tro_rtf(x$rtf), tro_rtf(file.path(run, report_info(s$planner, id)$file)))
})
