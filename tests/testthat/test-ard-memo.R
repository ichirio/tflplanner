# A report's ARD file is read once (study_ard_rows() is asked by every
# report as a study opens); a file written again is read again.
test_that("a report's ARD file is read once, and again when it changes", {
  d <- withr_tempdir()
  f <- file.path(d, "output", "ard", "report", "DM.rds")
  dir.create(dirname(f), recursive = TRUE)
  study <- list(path = d, planner = list(ard = list()))
  expect_null(study_ard_rows(study, "DM"))
  one <- data.frame(output_id = c("DM", "DM"), stat = c(1, 2))
  saveRDS(one, f)
  saveRDS(data.frame(output_id = "AE", stat = 3), file.path(dirname(f), "AE.rds"))
  expect_equal(study_ard_rows(study, "DM")$stat, c(1, 2))
  slot <- normalizePath(f, "/")
  key1 <- tflplanner:::.ard_memo[[slot]]$key
  expect_type(key1, "character")
  # each report its own file: AE's rows from AE.rds, DM's key unchanged
  expect_equal(study_ard_rows(study, "AE")$stat, 3)
  expect_equal(study_ard_rows(study, c("DM", "AE"))$stat, c(1, 2, 3))
  expect_identical(tflplanner:::.ard_memo[[slot]]$key, key1)
  # written again (a later time, another size): the new rows
  saveRDS(data.frame(output_id = "DM", stat = 10), f)
  Sys.setFileTime(f, Sys.time() + 60)
  expect_equal(study_ard_rows(study, "DM")$stat, 10)
  expect_false(identical(tflplanner:::.ard_memo[[slot]]$key, key1))
  # the file gone: no rows, nothing stale
  unlink(f)
  expect_null(study_ard_rows(study, "DM"))
})

test_that("an ARD without output_id gives no rows", {
  d <- withr_tempdir()
  f <- file.path(d, "output", "ard", "report", "DM.rds")
  dir.create(dirname(f), recursive = TRUE)
  saveRDS(data.frame(stat = 1), f)
  Sys.setFileTime(f, Sys.time() + 120)
  study <- list(path = d, planner = list(ard = list()))
  expect_null(study_ard_rows(study, "DM"))
})
