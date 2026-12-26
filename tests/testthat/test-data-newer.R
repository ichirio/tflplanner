# A new delivery of the data: the numbers read for the builder and the
# preview are made from it, never the ones made before it

test_that("after the data are replaced, Update preview makes the report's ARD again", {
  skip_on_cran()
  skip_if_quick()
  local_home()
  s <- suppressMessages(sample_study_copy())
  id <- "T-14-1-1"
  expect_true(suppressMessages(update_study_ard(s, id))$ok)
  n_of <- function() {
    a <- study_ard_rows(s, id)
    max(unlist(a$stat[a$stat_name == "N"]))
  }
  fetched_n <- function() {
    a <- ard_view(ard_raw(s, id))
    max(as.numeric(a$stat[a$stat_name == "N"]), na.rm = TRUE)
  }
  # the ARD made from the data as they are: read, no program runs
  m <- suppressMessages(fetch_ard(s, id))
  expect_identical(m$made, "study")
  before <- fetched_n()
  expect_equal(before, n_of())
  # (a file system may keep whole seconds)
  Sys.sleep(1.1)
  path <- .data_file(s$path, s$planner$ard$datasets$path[s$planner$ard$datasets$dataset == "ADSL"])
  d <- readRDS(path)
  saveRDS(d[seq_len(100L), , drop = FALSE], path)
  expect_false(.ard_rows_ready(s, id, .ard_status(s, only = id)))
  m <- suppressMessages(fetch_ard(s, id))
  expect_identical(m$made, "here")
  expect_lt(fetched_n(), before)
  expect_identical(ard_preview_state(s, id), "current")
})

test_that("a data file put in place with an older time: the ARD made before is not read", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  id <- "T-14-1-1"
  f <- file.path(s$path, .report_ard_rel(id))
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  saveRDS(1, f)
  # no record of what it was made from (run in the R console, say)
  unlink(.work_ard_kept(s, id))
  expect_false(.work_ard_same(s, id))
  .keep_work_ard(s, id, .ard_print(s, id))
  expect_true(.work_ard_same(s, id))
  # another delivery, moved in: its own time is a year ago
  path <- .data_file(s$path, s$planner$ard$datasets$path[s$planner$ard$datasets$dataset == "ADSL"])
  new <- paste0(path, ".new")
  d <- readRDS(path)
  saveRDS(d[seq_len(100L), , drop = FALSE], new)
  Sys.setFileTime(new, Sys.time() - 365 * 86400)
  unlink(path)
  file.rename(new, path)
  expect_false(.work_ard_same(s, id))
  # the ARD file itself written by something else
  .keep_work_ard(s, id, .ard_print(s, id))
  expect_true(.work_ard_same(s, id))
  saveRDS(2, f)
  expect_false(.work_ard_same(s, id))
  # a program that failed: no record
  .keep_work_ard(s, id, NULL)
  expect_false(.work_ard_same(s, id))
})
