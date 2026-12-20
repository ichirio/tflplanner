# The index of a study's official runs (tfl_run_index()) and each report's
# latest run (tfl_latest_run(), over .latest_ok()), moved from tflspec.
# Fictional data only; every study is a tempdir() folder removed at the end
# of the test.

ri_study <- function(study_yml = "study_id: S-1", env = parent.frame()) {
  s <- tempfile("ri-study")
  dir.create(s)
  do.call(on.exit, list(bquote(unlink(.(s), recursive = TRUE)), add = TRUE), envir = env)
  if (!is.null(study_yml)) write_study_yml(s, study_yml)
  s
}

ri_rows <- function(part = "tfl", id = "T-1", status = "OK", md5 = "0a1b") {
  data.frame(part = part, program = paste0("programs/", part, "/", id, ".R"),
             output_id = id, status = status, md5 = md5, stringsAsFactors = FALSE)
}

# batch.txt of a good official run
ri_good <- function(started = "2026-11-20 10:00:00", finished = "2026-11-20 10:05:00",
                    study = "S-1") {
  c(paste("Study    :", study), paste("Started  :", started),
    paste("Finished :", finished), "Kind     : run", "Verified : yes")
}

# a batch folder: `rows` the run.csv (`csv`: FALSE none, a character vector
# its lines), `lines` batch.txt as it is (FALSE: none)
ri_run <- function(study, run, rows = ri_rows(), lines = ri_good(), csv = TRUE) {
  d <- file.path(study, "runs", run)
  dir.create(d, recursive = TRUE)
  if (isTRUE(csv)) utils::write.csv(rows, file.path(d, "run.csv"), row.names = FALSE)
  if (is.character(csv)) writeLines(csv, file.path(d, "run.csv"))
  if (!identical(lines, FALSE)) writeLines(lines, file.path(d, "batch.txt"))
  d
}

ri_cols <- c("run", "started", "finished", "part", "program", "output_id",
             "status", "md5", "path")

# ---- the latest run of each report ---------------------------------------

test_that("per report, the newest run that made it; an ARD-only run answers for the ARD only", {
  s <- ri_study()
  ri_run(s, "20261120_100000_all",
         rbind(ri_rows("ard", "T-1"), ri_rows("ard", "T-2"),
               ri_rows("tfl", "T-1"), ri_rows("tfl", "T-2")))
  # a later run where T-2 failed: T-1 is its, T-2 stays the earlier run's
  ri_run(s, "20261121_100000_all",
         rbind(ri_rows("ard", "T-1"), ri_rows("tfl", "T-1"),
               ri_rows("tfl", "T-2", "ERROR")),
         lines = ri_good(started = "2026-11-21 10:00:00"))
  ri_run(s, "20261122_100000_ard", ri_rows("ard", "T-2"),
         lines = ri_good(started = "2026-11-22 10:00:00"))
  r <- tfl_latest_run(s, c("T-1", "T-2", "T-9"))
  expect_identical(r$output_id, c("T-1", "T-2", "T-9"))
  expect_identical(r$run, c("20261121_100000_all", "20261120_100000_all", NA))
  expect_s3_class(r$finished, "POSIXct")
  a <- tfl_latest_run(s, c("T-1", "T-2"), part = "ard")
  expect_identical(a$run, c("20261121_100000_all", "20261122_100000_ard"))
  expect_identical(unique(tfl_run_index(s)$run),
                   c("20261122_100000_ard", "20261121_100000_all", "20261120_100000_all"))
})

test_that("a status other than exactly OK, or an output_id of \"\", makes no report", {
  s <- ri_study()
  ri_run(s, "r1", rows = rbind(ri_rows(id = "T-1", status = "ok"),
                               ri_rows(id = "T-2", status = "ERROR"),
                               ri_rows(id = "T-3", status = "OK"),
                               ri_rows(id = "", status = "OK")))
  expect_identical(tfl_latest_run(s, c("T-1", "T-2", "T-3", ""))$run, c(NA, NA, "r1", NA))
  expect_identical(tfl_latest_run(s, character())$output_id, character())
  expect_identical(tfl_latest_run(s, 1)$output_id, "1")
})

test_that("tfl_latest_run(): its columns; the part is matched, a bad part stops", {
  s <- ri_study()
  ri_run(s, "r_tfl", rows = ri_rows("tfl", "T-1"))
  ri_run(s, "r_ard", rows = ri_rows("ard", "T-1"), lines = ri_good(started = "2026-11-21 10:00:00"))
  r <- tfl_latest_run(s, "T-1")
  expect_named(r, c("output_id", "run", "path", "finished", "md5"))
  expect_identical(r$run, "r_tfl")
  expect_identical(tfl_latest_run(s, "T-1", part = "a")$run, "r_ard")
  expect_error(tfl_latest_run(s, "T-1", part = "all"), "should be one of")
  expect_identical(tfl_latest_run(s, character())$run, character())
})

test_that("the answer has the run's folder, time and md5", {
  s <- ri_study()
  ri_run(s, "r1", rows = ri_rows(md5 = "ff00"))
  r <- tfl_latest_run(s, "T-1")
  idx <- tfl_run_index(s)
  expect_identical(r$md5, "ff00")
  expect_identical(r$path, idx$path)
  expect_identical(r$finished, idx$finished)
})

test_that("a run.csv row with no status, part or output id makes no report", {
  s <- ri_study()
  ri_run(s, "r_old", rows = rbind(ri_rows(id = "T-1"), ri_rows(id = "T-2")),
         lines = ri_good(started = "2026-11-18 10:00:00"))
  # (NA in run.csv: written as NA, read back as NA)
  rows <- rbind(ri_rows(id = "T-1"), ri_rows(id = "T-2"), ri_rows(id = "T-3"))
  rows$status[1L] <- NA
  rows$part[2L] <- NA
  rows$output_id[3L] <- NA
  ri_run(s, "r_new", rows = rows, lines = ri_good(started = "2026-11-19 10:00:00"))
  r <- tfl_latest_run(s, c("T-1", "T-2", NA))
  expect_identical(r$run, c("r_old", "r_old", NA))
  expect_identical(r$md5, c("0a1b", "0a1b", NA))
})

test_that("a report asked for twice is answered twice; with no run, every report is NA but its id", {
  s <- ri_study()
  r <- tfl_latest_run(s, c("T-1", "T-2"))
  expect_identical(r$output_id, c("T-1", "T-2"))
  expect_true(all(is.na(r$path)))
  expect_true(all(is.na(r$md5)))
  expect_s3_class(r$finished, "POSIXct")
  ri_run(s, "r1")
  expect_identical(tfl_latest_run(s, c("T-1", "T-1"))$run, c("r1", "r1"))
})

# ---- which runs count ----------------------------------------------------

test_that("no study.yml, a study.yml that is not YAML or has no study_id: an empty index", {
  s <- ri_study(study_yml = NULL)
  ri_run(s, "r1")
  expect_identical(nrow(tfl_run_index(s)), 0L)
  write_study_yml(s, c("study_id: [", "x"))
  expect_identical(nrow(tfl_run_index(s)), 0L)
  write_study_yml(s, "title: A study")
  expect_identical(nrow(tfl_run_index(s)), 0L)
  write_study_yml(s, "study_id: ~")
  expect_identical(nrow(tfl_run_index(s)), 0L)
})

test_that("no study folder, no runs/ or an empty runs/: the empty index with its columns", {
  idx <- tfl_run_index(file.path(tempdir(), "ri-no-such-study"))
  expect_identical(nrow(idx), 0L)
  expect_named(idx, ri_cols)
  s <- ri_study()
  idx <- tfl_run_index(s)
  expect_named(idx, ri_cols)
  expect_s3_class(idx$started, "POSIXct")
  dir.create(file.path(s, "runs"))
  expect_identical(nrow(tfl_run_index(s)), 0L)
})

test_that("a run of another study, a run going on and a run of an older runner do not count", {
  s <- ri_study()
  ri_run(s, "20261120_100000_all")
  ri_run(s, "20261123_100000_all", lines = ri_good("2026-11-23 10:00:00", study = "S-2"))
  ri_run(s, "20261124_100000_all", lines = ri_good("2026-11-24 10:00:00")[-3L])
  old <- ri_rows()
  old$output_id <- NULL
  ri_run(s, "20261125_100000_all", old, lines = ri_good("2026-11-25 10:00:00"))
  expect_identical(tfl_run_index(s)$run, "20261120_100000_all")
})

test_that("only a verified official run that was not run again counts", {
  s <- ri_study()
  base <- ri_good()[2:3]
  ri_run(s, "r_ok")
  ri_run(s, "unverified", lines = ri_good()[1:4])
  ri_run(s, "verified_empty", lines = c(ri_good()[1:4], "Verified :"))
  ri_run(s, "verified_YES", lines = c("Study : S-1", base, "Kind : run", "Verified : YES"))
  ri_run(s, "kind_Run", lines = c("Study : S-1", base, "Kind : Run", "Verified : yes"))
  ri_run(s, "preview", lines = c("Study : S-1", base, "Kind : preview", "Verified : yes"))
  ri_run(s, "no_kind", lines = c("Study : S-1", base, "Verified : yes"))
  ri_run(s, "no_study", lines = ri_good()[-1L])
  ri_run(s, "study_lower", lines = c("Study : s-1", base, "Kind : run", "Verified : yes"))
  ri_run(s, "rerun", lines = c(ri_good(), "Re-run : 2026-11-21 09:00:00"))
  expect_identical(tfl_run_index(s)$run, "r_ok")
})

test_that("a batch folder without batch.txt or run.csv, or a run.csv that is empty, has no rows or lacks a column, does not count", {
  s <- ri_study()
  ri_run(s, "no_batch", lines = FALSE)
  ri_run(s, "no_csv", csv = FALSE)
  ri_run(s, "empty_file", csv = character())
  ri_run(s, "header_only", csv = "\"part\",\"program\",\"output_id\",\"status\",\"md5\"")
  no_md5 <- ri_rows()
  no_md5$md5 <- NULL
  ri_run(s, "no_md5", rows = no_md5)
  writeLines("notes", file.path(s, "runs", "notes.txt"))
  expect_identical(nrow(tfl_run_index(s)), 0L)
})

test_that("a Finished line whose time cannot be read, or is empty, is not a finished run", {
  s <- ri_study()
  ri_run(s, "not_a_time", lines = c(ri_good()[1:2], "Finished : not a time", ri_good()[4:5]))
  ri_run(s, "empty", lines = c(ri_good()[1:2], "Finished :", ri_good()[4:5]))
  ri_run(s, "r_ok")
  idx <- tfl_run_index(s)
  expect_identical(idx$run, "r_ok")
  expect_false(anyNA(idx$finished))
})

test_that("a numeric study_id is compared as text; a list of two takes the first", {
  s <- ri_study(study_yml = "study_id: 1234")
  ri_run(s, "r1", lines = ri_good(study = "1234"))
  expect_identical(tfl_run_index(s)$run, "r1")
  write_study_yml(s, "study_id: [1234, 999]")
  expect_identical(tfl_run_index(s)$run, "r1")
})

# ---- how batch.txt and run.csv are read ----------------------------------

test_that("a field's first line counts; spaces around the colon and after the value are allowed", {
  s <- ri_study()
  ri_run(s, "r1", lines = c("Study:S-1    ", "Study : S-2", "Started   :   2026-11-20 10:00:00  ",
                            "Finished:2026-11-20 10:05:00", "Kind:run", "Verified:yes"))
  idx <- tfl_run_index(s)
  expect_identical(idx$run, "r1")
  expect_identical(format(idx$started), "2026-11-20 10:00:00")
})

test_that("a batch.txt with Windows line ends is read", {
  s <- ri_study()
  d <- ri_run(s, "r1")
  writeBin(charToRaw(paste0(paste(ri_good(), collapse = "\r\n"), "\r\n")),
           file.path(d, "batch.txt"))
  idx <- tfl_run_index(s)
  expect_identical(idx$run, "r1")
  expect_identical(format(idx$finished), "2026-11-20 10:05:00")
})

test_that("the index has the documented columns only; the md5 stays text", {
  s <- ri_study()
  rows <- ri_rows(md5 = "0012345")
  rows$errors <- 0L
  rows$warnings <- 2L
  ri_run(s, "r1", rows = rows)
  idx <- tfl_run_index(s)
  expect_named(idx, ri_cols)
  expect_s3_class(idx$finished, "POSIXct")
  expect_identical(idx$md5, "0012345")
})

test_that("a run that made several programs has one row each, sharing the run's times and folder", {
  s <- ri_study()
  ri_run(s, "r1", rows = rbind(ri_rows("ard", "T-1"), ri_rows("ard", "T-2"),
                               ri_rows("tfl", "T-1"), ri_rows("tfl", "T-2", "ERROR")))
  idx <- tfl_run_index(s)
  expect_identical(nrow(idx), 4L)
  expect_identical(unique(idx$run), "r1")
  expect_length(unique(idx$path), 1L)
  expect_length(unique(idx$started), 1L)
  expect_identical(sum(idx$status == "ERROR"), 1L)
})

test_that("newest start first, then by name; no Started line comes last; row names 1, 2, ...", {
  s <- ri_study()
  ri_run(s, "zzz_early", lines = ri_good(started = "2026-11-18 09:00:00"))
  ri_run(s, "aaa_late", lines = ri_good(started = "2026-11-22 09:00:00"))
  ri_run(s, "20261120_100000_ard")
  ri_run(s, "20261120_100000_all")
  ri_run(s, "a_no_start", lines = ri_good()[-2L])
  idx <- tfl_run_index(s)
  expect_identical(idx$run, c("aaa_late", "20261120_100000_ard", "20261120_100000_all",
                              "zzz_early", "a_no_start"))
  expect_true(is.na(idx$started[[5L]]))
  expect_identical(attr(idx, "row.names"), 1:5)
})

test_that("the index's path is the batch folder, with forward slashes", {
  s <- ri_study()
  ri_run(s, "r1")
  idx <- tfl_run_index(paste0(s, "/"))
  expect_identical(idx$path, normalizePath(file.path(s, "runs", "r1"), winslash = "/"))
  expect_false(grepl("\\", idx$path, fixed = TRUE))
})

test_that("a time is read as year-month-day hour:minute:second, other forms are NA", {
  expect_identical(format(.as_time("2026-11-20 10:05:00")), "2026-11-20 10:05:00")
  expect_true(is.na(.as_time("20/11/2026 10:05")))
  expect_true(is.na(.as_time(NA_character_)))
  expect_s3_class(.as_time(character()), "POSIXct")
  expect_length(.as_time(character()), 0L)
})
