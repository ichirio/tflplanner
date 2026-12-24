# An answer and a send's defaults written into ai/decisions.md at the same
# time, each by its own R: no line is lost (R/ai_route_spec.R, the lock).

skip_on_cran()

.dl_study <- function() {
  d <- file.path(tempfile("declock"), "study")
  dir.create(file.path(d, "ai"), recursive = TRUE)
  d
}
.dl_row <- function(topic, decision) data.frame(scope = "all", topic = topic, decision = decision,
                                                source = "person", stringsAsFactors = FALSE)

test_that("two R processes writing decisions at the same time lose none", {
  skip_if_not_installed("processx")
  d <- .dl_study()
  tfl_ai_decisions_write(d, .dl_row("start", "yes"))
  code <- paste(
    "a <- commandArgs(TRUE); ns <- asNamespace('tflplanner')",
    "for (i in 1:15) ns$.ai_api_merge(a[1], 'decisions.md', sprintf('- D%d [T-1] job.%d: x (AI)', 900 + i, i))",
    sep = "\n")
  f <- tempfile(fileext = ".R")
  writeLines(code, f)
  px <- processx::process$new(file.path(R.home("bin"), "Rscript"), c("--no-init-file", f, d),
                              env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
                              stderr = "|")
  i <- 0L
  while (px$is_alive() && i < 2000L) {
    i <- i + 1L
    tfl_ai_decisions_write(d, .dl_row(paste0("mine.", i), "y"))
    if (length(grep("job[.]", tfl_ai_decisions_read(d)$topic)) == 0L) Sys.sleep(0.05)
  }
  px$wait()
  expect_identical(px$get_exit_status(), 0L, info = px$read_all_error())
  got <- tfl_ai_decisions_read(d)
  expect_true(all(c("start", paste0("job.", 1:15), paste0("mine.", seq_len(i))) %in% got$topic))
  expect_identical(anyDuplicated(got$id), 0L)
  expect_length(list.files(file.path(d, "ai"), "lock|tmp", all.files = TRUE), 0L)
})

test_that("a lock is waited for, let go, and one left behind is taken over", {
  d <- .dl_study()
  free <- .ai_decisions_lock(d)
  # (its holder writes under it)
  tfl_ai_decisions_write(d, .dl_row("a", "1"))
  expect_true(dir.exists(file.path(d, "ai", ".decisions.lock")))
  free()
  expect_false(dir.exists(file.path(d, "ai", ".decisions.lock")))
  # another R's
  dir.create(file.path(d, "ai", ".decisions.lock"))
  expect_error(.ai_decisions_lock(d, wait = 0.1), "another R")
  .ai_decisions_lock(d, wait = 0.5, old = 0)()
  expect_false(dir.exists(file.path(d, "ai", ".decisions.lock")))
})

test_that("6-6-6-4-1: the file is written whole or not at all; a rename refused for good stops the write with the file as it was", {
  d <- .dl_study()
  f <- file.path(d, "ai", "decisions.md")
  tfl_ai_decisions_write(d, .dl_row("a.b", "x"))
  before <- readLines(f)
  # refused twice (a program holding the file open), then let through
  n <- 0L
  real <- .ai_decisions_rename
  testthat::local_mocked_bindings(
    .ai_decisions_wait = function() NULL,
    .ai_decisions_rename = function(from, to) {
      n <<- n + 1L
      # the file is whole while the new one waits beside it
      expect_identical(readLines(to), before)
      if (n < 3L) FALSE else real(from, to)
    })
  tfl_ai_decisions_write(d, .dl_row("c.d", "x"))
  expect_identical(n, 3L)
  expect_identical(tfl_ai_decisions_read(d)$topic, c("a.b", "c.d"))
  # refused every time: an error, the file as it was, nothing left beside it, the lock let go
  now <- readLines(f)
  testthat::local_mocked_bindings(.ai_decisions_rename = function(from, to) FALSE)
  expect_error(tfl_ai_decisions_write(d, .dl_row("e.f", "x")), "another program holds it open")
  expect_identical(readLines(f), now)
  expect_identical(list.files(file.path(d, "ai"), all.files = TRUE, no.. = TRUE), "decisions.md")
})

test_that("6-6-6-4-1: a lock's age is counted by the drive's own time, not this PC's clock", {
  d <- .dl_study()
  lock <- file.path(d, "ai", ".decisions.lock")
  dir.create(lock)
  # the drive's clock far from this PC's: a fresh lock is not taken over, an old one is
  testthat::local_mocked_bindings(.ai_decisions_now = function(dir) file.mtime(lock) + 1,
                                  .ai_decisions_wait = function() NULL)
  expect_error(.ai_decisions_lock(d, wait = 0), "another R")
  testthat::local_mocked_bindings(.ai_decisions_now = function(dir) file.mtime(lock) + 60)
  .ai_decisions_lock(d)()
  expect_false(dir.exists(lock))
})
