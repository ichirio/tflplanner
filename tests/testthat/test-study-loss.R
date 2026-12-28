# Nothing of the user's is lost or sent out by the way: the study zip without
# the data, unregistering a study whose folder is out of reach, a save beside
# the user's own programs.  Fictional studies.

sl_home <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "ws")))
  home
}

test_that("the study zip without the data holds no copy of it, wherever it is", {
  sl_home()
  s <- suppressMessages(new_study("ZP", planner = add_output(new_planner(), "DM", process_code = "x <- 1")))
  id <- "SUBJ-90001"
  put <- function(f, x = id) {
    f <- file.path(s$path, f)
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    writeLines(x, f)
  }
  # (the reader takes the spec as it is: data.yml written by hand, one
  # dataset in a folder of the user's)
  writeLines(c("datasets:", "  - dataset: ADSL", "    path: data/adam/adsl.csv",
               "  - {dataset: ADAE, path: 'delivery/2026/events.txt'}"),
             file.path(s$path, "spec", "data.yml"))
  held <- c("data/adam/adsl.csv", "delivery/2026/events.txt",
            "runs/20260101_100000_all/data/adsl.csv",
            "runs/20260101_100000_all/data/adam/adsl.xpt",
            "runs/20260101_100000_all/delivery/2026/events.txt",
            "docs/old/ADSL.rds", "docs/adsl_20260101.csv", "docs/adae (2).xlsx", "docs/adsl.csv.gz",
            "docs/lb.sas7bdat", "docs/dm.XPT", "docs/work.RData", "adlb.parquet")
  for (f in held) put(f)
  # the same file under a name that says nothing
  put("docs/copy_of_it.bin")
  # a run folder's ZIP of all its files, and an archive that cannot be read
  zip::zip(file.path(s$path, "runs", "20260101_100000_all.zip"), "20260101_100000_all",
           root = file.path(s$path, "runs"))
  put("docs/transfer.7z")
  keep <- c("runs/20260101_100000_all/output/tfl/DM.rtf", "runs/20260101_100000_all/data_manifest.csv",
            "docs/toc.xlsx", "docs/adsl_notes.docx", "programs/tfl/adsl.R", "programs/.edited/DM.R")
  for (f in keep) put(f, "no subject")
  put("docs/plain.txt", "no subject")
  zip::zip(file.path(s$path, "docs", "shells.zip"), "plain.txt", root = file.path(s$path, "docs"))
  dir.create(file.path(s$path, "docs", "empty"))

  f <- tempfile(fileext = ".zip")
  on.exit(unlink(f), add = TRUE)
  .study_zip(s$path, f)
  got <- sub("/$", "", zip::zip_list(f)$filename)
  base <- basename(s$path)
  expect_identical(setdiff(file.path(base, c(keep, "docs/shells.zip", "docs/empty", "study.yml", "spec/data.yml")),
                           got), character())
  expect_identical(intersect(file.path(base, held), got), character())
  expect_identical(anyDuplicated(got), 0L)
  # the subject is searched for in every file of the zip
  d <- tempfile("unzipped")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  zip::unzip(f, exdir = d)
  files <- list.files(d, recursive = TRUE, all.files = TRUE, full.names = TRUE)
  has <- vapply(files, function(x) {
    length(grepRaw(id, readBin(x, "raw", file.size(x)), fixed = TRUE)) > 0L
  }, NA)
  expect_identical(basename(files[has]), character())
  # with the data: the folder as it is
  .study_zip(s$path, f, data = TRUE)
  expect_true(all(file.path(base, c(held, "docs/transfer.7z")) %in% zip::zip_list(f)$filename))
})

test_that("a study whose data.yml names no dataset: the data folders and the dataset formats stay out", {
  expect_identical(
    .zip_is_data(c("data/a.txt", "runs/r1/data/b.txt", "x.xpt", "output/data.txt", "docs/a.csv"), tempfile()),
    c(TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_identical(.zip_is_data(character(), tempfile()), logical())
})

test_that("unregistering a study whose folder is out of reach keeps its history and draft", {
  home <- sl_home()
  s <- suppressMessages(new_study("UL", planner = add_output(new_planner(), "DM", process_code = "x <- 1")))
  s$planner$outputs$description[1] <- "second save"
  s <- suppressMessages(save_study(s, home = home))
  hist <- list.files(file.path(.store_dir("UL", home), "history"))
  expect_true(length(hist) >= 1L)
  s$planner$outputs$description[1] <- "not saved yet"
  .write_draft(s, home)
  moved <- paste0(s$path, "-moved")
  file.rename(s$path, moved)
  unregister_study("UL")
  expect_false("UL" %in% list_studies()$study_id)
  r <- suppressMessages(register_study(moved))
  expect_identical(r$path, normalizePath(moved, "/"))
  # (registering may add the state it found)
  expect_identical(setdiff(hist, list.files(file.path(.store_dir("UL", home), "history"))), character())
  expect_identical(.read_draft("UL", home)$planner$outputs$description[1], "not saved yet")
  expect_false(dir.exists(.kept_home_dir("UL", home)))
})

test_that("a kept state that cannot be copied back whole: registering stops, and it is all still there", {
  skip_on_os("windows")
  home <- sl_home()
  s <- suppressMessages(new_study("UC", planner = add_output(new_planner(), "DM", process_code = "x <- 1")))
  s$planner$outputs$description[1] <- "second save"
  s <- suppressMessages(save_study(s, home = home))
  s$planner$outputs$description[1] <- "not saved yet"
  .write_draft(s, home)
  unregister_study("UC")
  kept <- .kept_dir(s$path)
  files <- list.files(kept, recursive = TRUE)
  f <- file.path(kept, "history", list.files(file.path(kept, "history"))[1L])
  Sys.chmod(f, "000")
  on.exit(Sys.chmod(f, "644"), add = TRUE)
  skip_if(file.access(f, 4L) == 0L, "this user reads every file")
  expect_error(suppressWarnings(suppressMessages(register_study(s$path))), basename(f), fixed = TRUE)
  expect_identical(list.files(kept, recursive = TRUE), files)
  expect_false("UC" %in% list_studies()$study_id)
  # the file reads again: the study comes back with its history and draft
  Sys.chmod(f, "644")
  suppressMessages(register_study(s$path))
  expect_true(basename(f) %in% list.files(file.path(.store_dir("UC", home), "history")))
  expect_identical(.read_draft("UC", home)$planner$outputs$description[1], "not saved yet")
  expect_false(dir.exists(kept))
})

test_that("a study whose state can be kept nowhere stays registered", {
  home <- sl_home()
  s <- suppressMessages(new_study("UK"))
  local_mocked_bindings(.copy_store = function(from, to) FALSE)
  expect_error(unregister_study("UK"), "stays registered", fixed = TRUE)
  expect_true("UK" %in% list_studies()$study_id)
  expect_true(file.exists(file.path(.store_dir("UK", home), "state.json")))
})

test_that("a save leaves the user's own programs in programs/ alone", {
  home <- sl_home()
  s <- suppressMessages(new_study("OP", planner = add_output(new_planner(), "DM", process_code = "x <- 1")))
  own <- file.path(s$path, "programs", c("make_ard.R", "autoexec_report.R", "DM.R"))
  for (f in own) writeLines("# mine", f)
  s$planner$outputs$description[1] <- "changed"
  suppressMessages(save_study(s, home = home))
  expect_true(all(file.exists(own)))
  expect_identical(unique(unlist(lapply(own, readLines))), "# mine")
})
