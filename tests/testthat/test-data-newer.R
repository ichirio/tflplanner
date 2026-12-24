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

test_that("a data file copied in with its old time is newer than an ARD made before the copy", {
  d <- withr_tempdir()
  ard <- file.path(d, "ard.rds")
  data <- file.path(d, "adsl.rds")
  study <- function(p) list(path = d, planner = list(ard = list(datasets = data.frame(path = p))))
  saveRDS(1, data)
  Sys.sleep(1.1)
  saveRDS(1, ard)
  expect_false(.data_newer(study("adsl.rds"), ard))
  Sys.sleep(1.1)
  # (the delivery's own time is a year ago)
  unlink(data)
  saveRDS(2, data)
  Sys.setFileTime(data, Sys.time() - 365 * 86400)
  expect_true(.data_newer(study("adsl.rds"), ard))
  # no data file named, or one that is not there: nothing to compare
  expect_false(.data_newer(study(NA_character_), ard))
  expect_false(.data_newer(study("none.rds"), ard))
})
