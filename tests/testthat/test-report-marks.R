# The report list's rows an edit at a time (R/report_marks.R): what is kept
# is what working all of them out gives, and anything a row reads that
# changed is seen.

test_that("an edit of one report works out its row alone, and gives the rows a whole pass gives", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_sample_study())
  ids <- s$planner$outputs$output_id
  asked <- list()
  real <- .report_marks_rows
  testthat::local_mocked_bindings(.report_marks_rows = function(study, ids, ard) {
    asked <<- c(asked, list(ids))
    real(study, ids, ard)
  })
  same <- function(m) expect_equal(m$d, real(s, ids, TRUE))
  m <- .report_marks_next(s)
  expect_identical(asked, list(ids))
  same(m)
  # nothing changed: nothing worked out
  asked <- list()
  m <- .report_marks_next(s, was = m)
  expect_length(asked, 0L)
  same(m)
  # a report's title; its analysis (the report and those that read its ARD)
  k <- 1L
  id <- ids[k]
  s$planner$outputs$description[k] <- "Another title"
  m <- .report_marks_next(s, was = m)
  expect_identical(asked, list(id))
  same(m)
  expect_identical(m$d$title[k], real(s, id, TRUE)$title)
  asked <- list()
  a <- which(s$planner$ard$analyses$output_id %in% ids)
  makes <- unique(s$planner$ard$analyses$output_id[a])
  need <- Filter(function(i) any(setdiff(makes, i) %in% .report_ard_ids(s$planner, i)), ids)
  from <- if (length(need)) intersect(.report_ard_ids(s$planner, need[1L]), makes)[1L] else makes[1L]
  r <- match(from, s$planner$ard$analyses$output_id)
  s$planner$ard$analyses$label[r] <- "Another label"
  m <- .report_marks_next(s, was = m)
  expect_true(from %in% asked[[1L]])
  if (length(need)) expect_true(need[1L] %in% asked[[1L]])
  expect_lt(length(asked[[1L]]), length(ids))
  same(m)
})

test_that("a change of anything shared works out every row", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_sample_study())
  ids <- s$planner$outputs$output_id
  n <- 0L
  real <- .report_marks_rows
  testthat::local_mocked_bindings(.report_marks_rows = function(study, ids, ard) {
    n <<- length(ids)
    real(study, ids, ard)
  })
  m <- .report_marks_next(s)
  all_again <- function(study, ..., what) {
    n <<- 0L
    got <- .report_marks_next(study, ..., was = m)
    expect_identical(n, nrow(study$planner$outputs), info = what)
    expect_equal(got$d, real(study, study$planner$outputs$output_id, TRUE), info = what)
  }
  with_p <- function(f) {
    x <- s
    x$planner <- f(x$planner)
    x
  }
  all_again(with_p(function(p) {
    p$ard$populations$label[1L] <- "Another set"
    p
  }), what = "an analysis set")
  all_again(with_p(function(p) {
    p$ard$study$value[1L] <- paste0(p$ard$study$value[1L], " ")
    p
  }), what = "a setting of the study")
  all_again(with_p(function(p) {
    p$outputs <- p$outputs[-1L, ]
    p
  }), what = "a report taken out")
  all_again(with_p(function(p) {
    p$spec$study$dir <- paste0(p$spec$study$dir, "/")
    p
  }), what = "the study's spec")
  x <- s
  x$meta$title <- "Another title"
  all_again(x, what = "the study's fields")
  all_again(s, ver = 2L, what = "what the caller counts")
  # each file a mark reads: a program, what it sources, the series, the
  # preview's log
  for (f in c(list.files(file.path(s$path, "programs"), "[.]R$", recursive = TRUE, full.names = TRUE)[1:2],
              list.files(file.path(s$path, "spec", "series"), recursive = TRUE, full.names = TRUE)[1L])) {
    m <- .report_marks_next(s)
    Sys.setFileTime(f, Sys.time() + 60)
    all_again(s, what = f)
  }
  m <- .report_marks_next(s)
  log <- file.path(s$path, study_layout()[["logs_preview"]], "new.log")
  dir.create(dirname(log), recursive = TRUE, showWarnings = FALSE)
  writeLines("Error", log)
  all_again(s, what = "a preview's log")
  # what cannot be told apart is worked out too
  testthat::local_mocked_bindings(.body_changed_reports = function(a, b) stop("no"))
  m <- .report_marks_next(s)
  all_again(with_p(function(p) {
    p$outputs$description[1L] <- "x"
    p
  }), what = "a comparison that stops")
})

test_that("the base kept for a report's next edit gives what a new one gives", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
  p <- s$planner
  n <- 0L
  real <- .spec_bridge
  testthat::local_mocked_bindings(.spec_bridge = function(...) {
    n <<- n + 1L
    real(...)
  })
  clear <- function() rm(list = ls(.spec_cut_cache), envir = .spec_cut_cache)
  id <- p$outputs$output_id[1L]
  sync <- function(p) .spec_sync_run(p, p$spec$meta, only = id)
  k <- 1L
  clear()
  for (i in 1:3) {
    p$outputs$description[k] <- paste("Title", i)
    n <- 0L
    got <- sync(p)
    expect_identical(n, if (i == 1L) 2L else 1L)
    clear()
    want <- sync(p)
    expect_identical(got$spec[c("outputs", "text", "where")], want$spec[c("outputs", "text", "where")])
    expect_identical(attr(got, "changed"), attr(want, "changed"))
  }
  # the series' copy changed: bridged again
  f <- list.files(file.path(s$path, "spec", "series"), recursive = TRUE, full.names = TRUE)[1L]
  Sys.setFileTime(f, Sys.time() + 60)
  p$outputs$description[k] <- "Title 4"
  n <- 0L
  sync(p)
  expect_identical(n, 2L)
})

test_that("a pass that could not read a run's record is not kept", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_sample_study())
  n <- 0L
  real <- .report_run_light
  bad <- TRUE
  testthat::local_mocked_bindings(.report_run_light = function(study, ids) {
    n <<- n + 1L
    if (bad) stop("cannot open the file") else real(study, ids)
  })
  expect_message(m <- .report_marks_next(s), "cannot open the file")
  bad <- FALSE
  m <- .report_marks_next(s, was = m)
  expect_identical(n, 2L)
  expect_equal(m$d, .report_marks_rows(s, s$planner$outputs$output_id, TRUE))
  n <- 0L
  .report_marks_next(s, was = m)
  expect_identical(n, 0L)
})

test_that("a file a program sources from another folder of the study counts", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_sample_study())
  dir.create(file.path(s$path, "macros"))
  f <- file.path(s$path, "macros", "x.R")
  writeLines("x <- 1", f)
  prog <- list.files(file.path(s$path, study_layout()[["programs_tfl"]]), "[.]R$", full.names = TRUE)
  if (!length(prog)) {
    dir.create(file.path(s$path, study_layout()[["programs_tfl"]]), recursive = TRUE, showWarnings = FALSE)
    prog <- file.path(s$path, study_layout()[["programs_tfl"]], "mine.R")
  }
  cat("source(\"macros/x.R\")\n", file = prog[1L], append = TRUE)
  m <- .report_marks_next(s)
  n <- 0L
  real <- .report_marks_rows
  testthat::local_mocked_bindings(.report_marks_rows = function(study, ids, ard) {
    n <<- length(ids)
    real(study, ids, ard)
  })
  m <- .report_marks_next(s, was = m)
  expect_identical(n, 0L)
  writeLines(c("x <- 1", "y <- 2"), f)
  .report_marks_next(s, was = m)
  expect_identical(n, nrow(s$planner$outputs))
})
