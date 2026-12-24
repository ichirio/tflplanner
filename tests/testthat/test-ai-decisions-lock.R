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
