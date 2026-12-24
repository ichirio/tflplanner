# ai/decisions.md has two writers at a time -- a send's own process, which
# merges a reply's decisions, and the person, who saves answers (6-6-6-3):
# one writes at a time (.ai_decisions_locked(), R/ai_route_spec.R).

lock_study <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "ai"))
  writeLines("# Decisions", file.path(d, "ai", "decisions.md"))
  d
}
one_decision <- function(topic, decision = "x") {
  data.frame(scope = "all", topic = topic, decision = decision, stringsAsFactors = FALSE)
}

test_that("6-6-6-4-1: a write waits while another process holds the lock, and goes on when it is released", {
  d <- lock_study()
  lock <- file.path(d, "ai", ".decisions.lock")
  dir.create(lock)
  waited <- 0L
  testthat::local_mocked_bindings(.ai_decisions_lock_wait = function() {
    waited <<- waited + 1L
    # nothing is written while it is held
    expect_identical(nrow(tfl_ai_decisions_read(d)), 0L)
    if (waited == 3L) unlink(lock, recursive = TRUE)
  })
  tfl_ai_decisions_write(d, one_decision("a.b"))
  expect_identical(waited, 3L)
  expect_identical(tfl_ai_decisions_read(d)$topic, "a.b")
  expect_false(dir.exists(lock))
})

test_that("a lock a stopped process left is taken over; one held too long stops the write with nothing written", {
  d <- lock_study()
  lock <- file.path(d, "ai", ".decisions.lock")
  dir.create(lock)
  Sys.setFileTime(lock, Sys.time() - 60)
  tfl_ai_decisions_write(d, one_decision("a.b"))
  expect_identical(tfl_ai_decisions_read(d)$topic, "a.b")
  expect_false(dir.exists(lock))
  dir.create(lock)
  testthat::local_mocked_bindings(.ai_decisions_lock_wait = function() NULL)
  expect_error(.ai_decisions_locked(d, function() stop("not reached"), wait = 0), "being written by another process")
  expect_identical(nrow(tfl_ai_decisions_read(d)), 1L)
  # the other's lock is not removed by the one who gave up
  expect_true(dir.exists(lock))
})

test_that("an error inside releases the lock; the lock is held once within a process", {
  d <- lock_study()
  lock <- file.path(d, "ai", ".decisions.lock")
  expect_error(.ai_decisions_locked(d, function() stop("boom")), "boom")
  expect_false(dir.exists(lock))
  out <- .ai_decisions_locked(d, function() {
    expect_true(dir.exists(lock))
    tfl_ai_decisions_write(d, one_decision("in.side"))
    expect_true(dir.exists(lock))
    "done"
  })
  expect_identical(out, "done")
  expect_false(dir.exists(lock))
  expect_identical(tfl_ai_decisions_read(d)$topic, "in.side")
})

test_that("6-6-6-4-1: two processes writing at the same time lose no line and give no id twice", {
  skip_on_cran()
  d <- lock_study()
  n <- 30L
  # the second writer: an R process of its own with this tflplanner, as a send's is
  dev <- .ai_api_dev_path()
  script <- c(
    "a <- commandArgs(TRUE)",
    if (!is.null(dev)) sprintf("suppressMessages(pkgload::load_all(%s, quiet = TRUE, helpers = FALSE, export_all = FALSE))", deparse(dev))
    else "invisible(loadNamespace('tflplanner'))",
    "while (!file.exists(file.path(a[1L], 'go'))) Sys.sleep(0.01)",
    "for (i in seq_len(as.integer(a[2L]))) {",
    "  tflplanner::tfl_ai_decisions_write(a[1L], data.frame(scope = 'all', topic = paste0('job.', i), decision = 'x',",
    "                                                    source = 'AI', stringsAsFactors = FALSE))",
    "}")
  f <- withr::local_tempfile(fileext = ".R")
  writeLines(script, f)
  px <- processx::process$new(
    file.path(R.home("bin"), "Rscript"), c("--no-init-file", "--no-environ", f, d, n),
    env = c("current", R_LIBS = paste(unique(c(.ai_api_own_lib(), .libPaths())), collapse = .Platform$path.sep)),
    stdout = "|", stderr = "2>&1")
  withr::defer(px$kill())
  Sys.sleep(2)   # (the package loads there)
  file.create(file.path(d, "go"))
  for (i in seq_len(n)) tfl_ai_decisions_write(d, one_decision(paste0("person.", i)))
  px$wait(60000)
  expect_identical(px$get_exit_status(), 0L, info = paste(px$read_all_output_lines(), collapse = "\n"))
  got <- tfl_ai_decisions_read(d)
  expect_setequal(got$topic, c(paste0("job.", seq_len(n)), paste0("person.", seq_len(n))))
  expect_identical(anyDuplicated(got$id), 0L)
  expect_false(dir.exists(file.path(d, "ai", ".decisions.lock")))
})

test_that("6-6-6-4-1: the file is written whole or not at all; a rename refused for good stops the write with the file as it was", {
  d <- lock_study()
  f <- file.path(d, "ai", "decisions.md")
  tfl_ai_decisions_write(d, one_decision("a.b"))
  before <- readLines(f)
  # refused twice (a program holding the file open), then let through
  n <- 0L
  real <- .ai_decisions_rename
  testthat::local_mocked_bindings(
    .ai_decisions_lock_wait = function() NULL,
    .ai_decisions_rename = function(from, to) {
      n <<- n + 1L
      # the file is whole while the new one waits beside it
      expect_identical(readLines(to), before)
      if (n < 3L) FALSE else real(from, to)
    })
  tfl_ai_decisions_write(d, one_decision("c.d"))
  expect_identical(n, 3L)
  expect_identical(tfl_ai_decisions_read(d)$topic, c("a.b", "c.d"))
  # refused every time: an error, the file as it was, nothing left beside it, the lock released
  now <- readLines(f)
  testthat::local_mocked_bindings(.ai_decisions_rename = function(from, to) FALSE)
  expect_error(tfl_ai_decisions_write(d, one_decision("e.f")), "another program holds it open")
  expect_identical(readLines(f), now)
  expect_identical(list.files(file.path(d, "ai"), all.files = TRUE, no.. = TRUE), "decisions.md")
})

test_that("6-6-6-4-1: a lock's age is counted by the drive's own time, not this PC's clock", {
  d <- lock_study()
  lock <- file.path(d, "ai", ".decisions.lock")
  dir.create(lock)
  # the drive's clock an hour behind this PC's: the fresh lock is not taken over
  testthat::local_mocked_bindings(.ai_decisions_now = function(dir) file.mtime(lock) + 1,
                                  .ai_decisions_lock_wait = function() NULL)
  expect_error(.ai_decisions_locked(d, function() "in", wait = 0), "being written by another process")
  testthat::local_mocked_bindings(.ai_decisions_now = function(dir) file.mtime(lock) + 60)
  expect_identical(.ai_decisions_locked(d, function() "in"), "in")
})
