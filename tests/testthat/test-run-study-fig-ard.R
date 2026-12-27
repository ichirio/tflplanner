# #1368: run_study() makes the ARD a template figure reads (f_forest_hr),
# as run_batch() does: the one decision of .batch_reads_one()

test_that("run_study() makes the study ARD a template figure reads, and does not make it again when it is there and current", {
  skip_on_cran()
  home <- withr_tempdir()
  old <- options(tflplanner.home = home)
  on.exit(options(old), add = TRUE)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  id <- "F-14-2-4"
  rds <- file.path(s$path, "output", "ard", "report", paste0(id, ".rds"))
  unlink(rds)
  # the same decision as the official run's: the figure reads its own ARD
  r <- .batch_reads_one(s$planner, id)
  expect_identical(unique(r$reads), id)
  st <- suppressMessages(run_study(s, id))
  expect_false(st$preview_error[st$output_id == id])
  expect_true(file.exists(rds))
  expect_true(file.exists(file.path(s$path, "output", "tfl", paste0(id, ".rtf"))))
  # current: not made again
  t1 <- file.mtime(rds)
  Sys.sleep(1.1)
  suppressMessages(run_study(s, id))
  expect_identical(file.mtime(rds), t1)
})

test_that("an ARD that cannot be made again: its report is not made from the one before, and the error is said", {
  skip_on_cran()
  home <- withr_tempdir()
  old <- options(tflplanner.home = home)
  on.exit(options(old), add = TRUE)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  id <- "F-14-2-4"
  suppressMessages(run_study(s, id))
  rtf <- file.path(s$path, "output", "tfl", paste0(id, ".rtf"))
  was <- tools::md5sum(rtf)
  at <- file.mtime(rtf)
  # the data come without the variables the analysis reads
  f <- list.files(file.path(s$path, "data", "adam"), "[.]rds$", full.names = TRUE)
  expect_gt(length(f), 0L)
  for (x in f) saveRDS(readRDS(x)[1L], x)
  Sys.sleep(1.1)
  said <- capture_messages(st <- run_study(s, id))
  expect_match(paste(said, collapse = ""), "F-14-2-4 was not made: its analysis (ARD) stopped with an error.", fixed = TRUE)
  expect_true(st$preview_error[st$output_id == id])
  expect_identical(tools::md5sum(rtf), was)
  expect_identical(file.mtime(rtf), at)
})
