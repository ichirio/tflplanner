# fetch_ard() in two halves (8-7-7-1): the run is started and not waited for

test_that("a started ARD run is read by its finish, as fetch_ard() reads it", {
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  job <- tflplanner:::.fetch_ard_start(s, "14.1.1")
  withr::defer(tflplanner:::.fetch_ard_drop(job))
  # (nothing is kept before the finish)
  expect_false(file.exists(tflplanner:::.meta_file(s, "14.1.1", tflplanner:::tflplanner_home())))
  expect_true(tflplanner:::.fetch_ard_going(job))
  expect_error(tflplanner:::.fetch_ard_finish(job), "The ARD of '14.1.1' is still being made.",
               fixed = TRUE)
  # (asked too early, it stays)
  expect_true(dir.exists(job$tmp))
  job$w$p$wait(300000L)
  expect_false(tflplanner:::.fetch_ard_going(job))
  m <- suppressMessages(tflplanner:::.fetch_ard_finish(job))
  expect_false(dir.exists(job$tmp))
  f <- suppressMessages(fetch_ard(s, "14.1.1"))
  keep <- setdiff(names(f), c("fetched", "log", "made"))
  expect_identical(m[keep], f[keep])
})

test_that("a dropped ARD run leaves no process and no folder; dropped again, nothing happens", {
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  job <- tflplanner:::.fetch_ard_start(s, "14.1.1")
  tflplanner:::.fetch_ard_drop(job)
  job$w$p$wait(10000L)
  expect_false(job$w$p$is_alive())
  expect_false(dir.exists(job$tmp))
  expect_silent(tflplanner:::.fetch_ard_drop(job))
})

test_that("two ARD runs at once keep to their own folders", {
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  a <- tflplanner:::.fetch_ard_start(s, "14.1.1")
  withr::defer(tflplanner:::.fetch_ard_drop(a))
  b <- tflplanner:::.fetch_ard_start(s, "14.3.5")
  withr::defer(tflplanner:::.fetch_ard_drop(b))
  expect_false(identical(a$tmp, b$tmp))
  b$w$p$wait(300000L)
  mb <- suppressMessages(tflplanner:::.fetch_ard_finish(b))
  expect_true(dir.exists(a$tmp))
  a$w$p$wait(300000L)
  ma <- suppressMessages(tflplanner:::.fetch_ard_finish(a))
  expect_false(identical(ma$variables, mb$variables))
  expect_false(dir.exists(a$tmp))
})

test_that("asked not to make an ARD, a start takes the kept rows or stops: it never makes one", {
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  start <- function() tflplanner:::.fetch_ard_start(s, "14.1.1", make = FALSE)
  started <- 0L
  real <- tflplanner:::.rscript_start
  local_mocked_bindings(.rscript_start = function(...) {
    started <<- started + 1L
    real(...)
  }, .package = "tflplanner")
  # (nothing kept yet)
  expect_error(start(), "The ARD of '14.1.1' is not made yet, or not up to date.", fixed = TRUE,
               class = "tflplanner_no_kept_ard")
  expect_identical(started, 0L)
  # (a data step with code of its own)
  local({
    local_mocked_bindings(.ard_from_definition = function(...) FALSE, .package = "tflplanner")
    expect_error(start(), class = "tflplanner_no_kept_ard")
  })
  expect_identical(started, 0L)
  # (kept rows: read as fetch_ard() reads them; empty ones, and ones not read: no making)
  rows <- suppressMessages(tflplanner:::.preview_ard(s, "14.1.1"))$ard
  local_mocked_bindings(.ard_rows_where = function(...) "work", .package = "tflplanner")
  local({
    local_mocked_bindings(study_ard_rows = function(...) rows, .package = "tflplanner")
    job <- start()
    withr::defer(tflplanner:::.fetch_ard_drop(job))
    job$w$p$wait(300000L)
    expect_identical(suppressMessages(tflplanner:::.fetch_ard_finish(job))$made, "study")
  })
  n <- started
  local({
    local_mocked_bindings(study_ard_rows = function(...) rows[0L, ], .package = "tflplanner")
    expect_error(start(), class = "tflplanner_no_kept_ard")
  })
  local({
    local_mocked_bindings(study_ard_rows = function(...) stop("the file is damaged"), .package = "tflplanner")
    expect_error(start(), "the file is damaged", fixed = TRUE)
  })
  expect_identical(started, n)
})

test_that("a run dropped while it goes has the next R started ahead, once; at the session's end none", {
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  ahead <- character()
  local_mocked_bindings(.pv_worker_start = function(wd) ahead <<- c(ahead, wd), .package = "tflplanner")
  job <- tflplanner:::.fetch_ard_start(s, "14.1.1")
  tflplanner:::.fetch_ard_drop(job)
  job$w$p$wait(10000L)
  tflplanner:::.fetch_ard_drop(job)
  expect_identical(ahead, s$path)
  tflplanner:::.fetch_ard_drop(tflplanner:::.fetch_ard_start(s, "14.1.1"), ahead = FALSE)
  expect_length(ahead, 1L)
})
