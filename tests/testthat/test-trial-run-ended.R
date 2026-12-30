# A run that ends while the line is looking at it (4-1-7): the look says what
# is there, not "no RTF yet" or "stopped".  The run's folder is written by hand.

re_run <- function(s, id, end = TRUE) {
  run <- file.path(.trial_rd(s, id), "1")
  dir.create(run, recursive = TRUE, showWarnings = FALSE)
  .trial_put_dcf(list(state = "running", started = .trial_time(), id = id, rtf = "x.rtf",
                      pid = "999999999", created = "0"), file.path(run, "start.dcf"))
  if (end) re_end(run)
  run
}
re_end <- function(run) {
  writeLines("rtf", file.path(run, "x.rtf"))
  .trial_put_dcf(list(state = "done", message = "", made = .trial_time(), log = "", step = ""),
                 file.path(run, "end.dcf"))
}

test_that("a run that ended after the folders were settled is said as made", {
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  run <- re_run(s, "14.1.1")
  # (the first look at the folders finds the run not yet ended)
  settle <- .trial_settle
  seen <- 0L
  local_mocked_bindings(.trial_settle = function(rd, key) {
    seen <<- seen + 1L
    if (seen == 1L) FALSE else settle(rd, key)
  })
  x <- .trial_state(s, "14.1.1")
  expect_identical(x$state, "done")
  expect_identical(x$rtf, file.path(run, "x.rtf"))
  # (kept as the report's latest: the download and "Changed since" read it)
  expect_identical(.trial_latest(.trial_rd(s, "14.1.1")), 1L)
})

test_that("a run that ended between its end file being read and its process being asked is not 'stopped'", {
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  run <- re_run(s, "14.1.1", end = FALSE)
  # (it writes its end and goes just as it is asked after)
  local_mocked_bindings(.trial_alive = function(pid, created) {
    re_end(run)
    FALSE
  })
  expect_identical(.trial_info(.trial_rd(s, "14.1.1"), 1L, FALSE)$state, "done")
})

test_that("a run whose end file cannot be read is said as stopped, looked at once more only", {
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  run <- re_run(s, "14.1.1", end = FALSE)
  file.create(file.path(run, "end.dcf"))
  expect_identical(.trial_info(.trial_rd(s, "14.1.1"), 1L, FALSE)$state, "error")
})
