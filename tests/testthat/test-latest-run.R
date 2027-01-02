# The screens read the latest official run (G4, slice A''): a report's state,
# its RTF, the report list's marks and the ARD state the list shows come
# from the batch folders of runs/ (R/latest_run.R); the working output/ of
# previews and hand runs is the design aids'.  The runs here are fake: the
# files a runner leaves (helper-runs.R), nothing is run.

# the planner with cells of its analyses changed (`i`: their rows)
lr_cells <- function(p, column, i, value) {
  a <- ard_rows(p, "analyses", "")
  a[[column]][i] <- value
  set_ard_rows(p, "analyses", "", a)
}

lr_study <- function(id = "LR") {
  p <- add_output(new_planner(), "DM", process_code = "x <- 1")
  p <- add_output(p, "VS", process_code = "x <- 1")
  p <- set_ard_rows(p, "datasets", "", data.frame(dataset = "ADSL", path = "data/adam/adsl.rds"))
  p <- set_ard_rows(p, "populations", "", data.frame(population_id = "SAF", dataset = "ADSL",
                                                     where = "SAFFL == \"Y\""))
  p <- set_ard_rows(p, "analyses", "DM", data.frame(
    analysis_id = "AGE", method = "continuous", population_id = "SAF", by = "TRT01A", variables = "AGE"))
  p <- set_ard_rows(p, "analyses", "VS", data.frame(
    analysis_id = "SEX", method = "categorical", population_id = "SAF", by = "TRT01A", variables = "SEX"))
  new_study(id, planner = p)
}

# an ARD's record as a run (or a hand run) leaves it, for one output
lr_ard_row <- function(s, id, definition = .ard_hash_now(s, id), error = "") {
  data.frame(output_id = id, definition = definition,
             built = "2026-01-01 10:00:00", rows = 10L, error = error,
             setup = .study_setup_hash(s$path), stringsAsFactors = FALSE)
}

light <- function(s) stats::setNames(.report_run_light(s)$status, s$planner$outputs$output_id)

test_that("a report is not run until an official run made it; the RTF is the run's", {
  local_home()
  s <- lr_study("LR1")
  expect_identical(light(s), c(DM = "not run", VS = "not run"))
  # a hand run's working RTF is not a run
  f <- file.path(s$path, "output", "tfl", "DM.rtf")
  dir.create(dirname(f), recursive = TRUE)
  writeLines("{\\rtf1 }", f)
  expect_identical(light(s), c(DM = "not run", VS = "not run"))
  d <- fake_run(s$path, "20260101_100000_all", "tfl", "DM")
  expect_identical(light(s), c(DM = "ok", VS = "not run"))
  st <- study_status(s)
  k <- match("DM", st$output_id)
  expect_identical(st$rtf_path[k], file.path(d, report_info(s$planner, "DM")$file))
  expect_true(file.exists(st$rtf_path[k]))
  expect_false(is.na(st$rtf[k]))
  expect_true(is.na(st$rtf_path[match("VS", st$output_id)]))
  expect_true(is.na(st$rtf[match("VS", st$output_id)]))
})

test_that("a later failed run is an error, with its log; a later good run clears it", {
  local_home()
  s <- lr_study("LR2")
  t0 <- Sys.time() + 600  # after the study's files were written, as a real run is
  fake_run(s$path, "20260101_100000_all", "tfl", c("DM", "VS"), finished = t0 - 300)
  expect_identical(light(s), c(DM = "ok", VS = "ok"),
                   info = paste("why:", paste(.report_run_state(s)$why, collapse = " | ")))
  # a newer run where DM failed: DM is an error, VS stays the first run's
  fake_run(s$path, "20260102_100000_all", "tfl", "DM", status = "ERROR",
           finished = t0 - 200)
  expect_identical(light(s), c(DM = "error", VS = "ok"))
  r <- .report_run_state(s)
  expect_true(file.exists(r$log[1L]))
  expect_match(paste(readLines(r$log[1L]), collapse = "\n"), "made-up failure")
  # the RTF it shows is still the good run's
  expect_false(is.na(r$run_path[1L]))
  # a newer run that made it: ok again
  fake_run(s$path, "20260103_100000_all", "tfl", "DM", finished = t0 - 100)
  expect_identical(light(s), c(DM = "ok", VS = "ok"))
  # a failure older than the last good run does not count
  fake_run(s$path, "20251231_100000_all", "tfl", "VS", status = "ERROR",
           finished = t0 - 400)
  expect_identical(light(s), c(DM = "ok", VS = "ok"))
})

test_that("a report is outdated when its program is not the one the run ran", {
  local_home()
  s <- lr_study("LR3")
  fake_run(s$path, "20260101_100000_all", "tfl", "DM")
  expect_identical(light(s)[["DM"]], "ok")
  f <- file.path(s$path, "programs", "tfl", "DM.R")
  writeLines(c(readLines(f), "# changed after the run"), f)
  expect_identical(light(s)[["DM"]], "outdated")
  r <- .report_run_state(s)
  expect_identical(r$why[r$output_id == "DM"], "program")
  # a new run of it: ok
  fake_run(s$path, "20260102_100000_all", "tfl", "DM", finished = Sys.time() + 5)
  expect_identical(light(s)[["DM"]], "ok")
})

test_that("a failed preview sets preview_error, not the status", {
  local_home()
  s <- lr_study("LR4")
  fake_run(s$path, "20260101_100000_all", "tfl", "DM")
  log <- file.path(s$path, study_layout()[["logs_preview"]], "DM.log")
  dir.create(dirname(log), recursive = TRUE)
  writeLines(c("Error in eval(expr): a made-up failure", "Execution halted"), log)
  st <- study_status(s)
  expect_identical(st$preview_error[match(c("DM", "VS"), st$output_id)], c(TRUE, FALSE))
  expect_false(identical(st$status[match("DM", st$output_id)], "error"))
  l <- .report_run_light(s)
  expect_identical(l$status, c("ok", "not run"))
  expect_identical(l$preview_error, c(TRUE, FALSE))
  # the list shows it in the row's tooltip only: the state is the run's
  # (no report has a state of its ARD)
  d <- .report_rows(s$planner, data.frame(output_id = character(), state = character()), l)
  expect_identical(d$state, c("ok", "not built"))
  expect_identical(d$preview_error, c(TRUE, FALSE))
})

test_that("a run folder of another study does not count", {
  local_home()
  s <- lr_study("LR5")
  fake_run(s$path, "20260101_100000_all", "tfl", c("DM", "VS"), study_id = "SOMEONE-ELSE")
  expect_identical(light(s), c(DM = "not run", VS = "not run"))
  expect_identical(nrow(.run_index(s)), 0L)
  fake_run(s$path, "20260102_100000_all", "tfl", "DM")
  expect_identical(light(s), c(DM = "ok", VS = "not run"))
  expect_identical(nrow(.run_index(s)), 1L)
})

test_that("ard_status(from = 'run') reads the latest runs; 'working' the working ARD", {
  local_home()
  s <- lr_study("LR6")
  t0 <- Sys.time() + 600  # after the study's files were written, as a real run is
  state <- function(from = "working") {
    a <- ard_status(s, from)
    stats::setNames(a$state, a$output_id)
  }
  expect_identical(state("working"), c(DM = "not built", VS = "not built"))
  expect_identical(state("run"), c(DM = "not built", VS = "not built"))
  # a run made DM's ARD (and VS's, from an earlier definition)
  fake_run(s$path, "20260101_100000_all", "ard", c("DM", "VS"), finished = t0 - 300,
           ard_status = rbind(lr_ard_row(s, "DM"),
                              lr_ard_row(s, "VS", definition = "an earlier definition")))
  expect_identical(state("run"), c(DM = "built", VS = "outdated"))
  # (the working ARD is not read by it, nor the run by the working)
  expect_identical(state("working"), c(DM = "not built", VS = "not built"))
  expect_identical(state(), state("working"))
  # a later run where DM's ARD program failed: an error with its note
  fake_run(s$path, "20260102_100000_all", "ard", "DM", status = "ERROR",
           note = "Error: boom", finished = t0 - 200)
  a <- ard_status(s, "run")
  expect_identical(a$state[a$output_id == "DM"], "error")
  expect_identical(a$error[a$output_id == "DM"], "Error: boom")
  # a later good run: built again
  fake_run(s$path, "20260103_100000_all", "ard", "DM", finished = t0 - 100,
           ard_status = lr_ard_row(s, "DM"))
  expect_identical(state("run"), c(DM = "built", VS = "outdated"))
  # the report list's marks are made from the runs
  m <- .report_marks(s$planner, s)
  expect_identical(m[["DM"]], "not built")   # (its report is not run)
  # a run that failed without a note: "failed"
  fake_run(s$path, "20260104_100000_all", "ard", "VS", status = "ERROR", finished = t0 - 50)
  a <- ard_status(s, "run")
  expect_identical(a$error[a$output_id == "VS"], "failed")
  expect_identical(a$state[a$output_id == "VS"], "error")
})

test_that(".fig_ard_why reads the figure's own run folder, the working files without roots", {
  local_home()
  s <- lr_study("LR7")
  testthat::local_mocked_bindings(
    .fig_ard_reads = function(p, output_id, ...) "DM")
  h <- .ard_hash_now(s, "DM")
  t0 <- Sys.time() + 600  # after the study's files were written, as a real run is
  # F1's run made DM's ARD from the definition now, F2's from an earlier one
  a <- fake_run(s$path, "20260101_100000_all", "tfl", "F1", finished = t0 - 200,
                ard_status = lr_ard_row(s, "DM"),
                report_status = data.frame(output_id = "F1", ard = h, setup = ""))
  b <- fake_run(s$path, "20260102_100000_all", "tfl", "F2", finished = t0 - 100,
                ard_status = lr_ard_row(s, "DM", definition = "an earlier definition"),
                report_status = data.frame(output_id = "F2", ard = h, setup = ""))
  w <- .fig_ard_why(s, c("F1", "F2"), roots = c(F1 = a, F2 = b))
  expect_identical(unname(w), c("", "ard:DM"))
  # a figure with no run: nothing to say about it
  w <- .fig_ard_why(s, c("F1", "F3"), roots = c(F1 = a, F3 = NA_character_))
  expect_identical(unname(w), c("", ""))
  # the figure was made from another definition than the one now
  d <- fake_run(s$path, "20260103_100000_all", "tfl", "F4", finished = t0 - 50,
                ard_status = lr_ard_row(s, "DM"),
                report_status = data.frame(output_id = "F4", ard = "an earlier one", setup = ""))
  expect_identical(unname(.fig_ard_why(s, "F4", roots = c(F4 = d))), "ard:DM")
  # no roots: the working files (the builder's and the preview's), none made
  expect_identical(unname(.fig_ard_why(s, c("F1", "F2"))), c("ard:DM", "ard:DM"))
})

test_that("study_ard_rows falls back to the run's rows, read only, when they match the definition", {
  local_home()
  s <- lr_study("LR8")
  t0 <- Sys.time() + 600  # after the study's files were written, as a real run is
  work <- file.path(s$path, "output", "ard", "report", "DM.rds")
  # no run, no working ARD
  expect_null(study_ard_rows(s, "DM"))
  d <- fake_run(s$path, "20260101_100000_all", "ard", "DM", finished = t0 - 100,
                ard_status = lr_ard_row(s, "DM"))
  saveRDS(data.frame(output_id = "DM", stat = c(1, 2, 3)), file.path(d, "output", "ard", "ard.rds"))
  r <- study_ard_rows(s, "DM")
  expect_identical(r$stat, c(1, 2, 3))
  # read only: nothing was copied into output/
  expect_false(file.exists(work))
  expect_false(file.exists(file.path(s$path, "output", "ard", "report", "DM.csv")))
  # the definition has moved on since the run: no rows from it
  s2 <- s
  s2$planner <- lr_cells(s2$planner, "statistics", 1L, "N | mean")
  expect_null(study_ard_rows(s2, "DM"))
  # the working ARD, made from the definition now, is the one read
  dir.create(dirname(work), recursive = TRUE)
  saveRDS(data.frame(output_id = "DM", stat = 9), work)
  .write_ard_record(s, lr_ard_row(s, "DM"))
  expect_identical(study_ard_rows(s, "DM")$stat, 9)
  # the working ARD of another definition: the run's rows, which match
  .write_ard_record(s, lr_ard_row(s, "DM", definition = "an earlier definition"))
  expect_identical(study_ard_rows(s, "DM")$stat, c(1, 2, 3))
  # neither matches: the working rows as they are
  expect_identical(study_ard_rows(s2, "DM")$stat, 9)
})

test_that("the stamp of the runs changes when a run's batch.txt appears", {
  local_home()
  s <- lr_study("LR9")
  before <- .run_files_stamp(s$path)
  expect_identical(before[["done"]], "")
  i0 <- nrow(.run_index(s))
  fake_run(s$path, "20260101_100000_all", "tfl", "DM")
  after <- .run_files_stamp(s$path)
  expect_false(identical(after[["done"]], before[["done"]]))
  expect_match(after[["done"]], "^1 ")
  # the index is read again then, and not before
  expect_identical(nrow(.run_index(s)), i0 + 1L)
  expect_identical(.run_index(s), .run_index(s))
})

test_that("after an official run, a report's log is the run's, unless a preview printed later (#1186)", {
  local_home()
  s <- lr_study("LR9")
  # a preview's log, then a run: the run's log is shown
  plog <- file.path(s$path, study_layout()[["logs_preview"]],
                    sub("[.][Rr]$", ".log", report_info(s$planner, "DM")$program))
  dir.create(dirname(plog), recursive = TRUE, showWarnings = FALSE)
  writeLines("the preview", plog)
  Sys.setFileTime(plog, Sys.time() - 3600)
  d <- fake_run(s$path, "20260101_100000_all", "tfl", "DM", finished = Sys.time() + 600)
  # (a real run's log of a good program, as logrx leaves it)
  rlog <- file.path(d, "logs", basename(plog))
  dir.create(dirname(rlog), recursive = TRUE, showWarnings = FALSE)
  writeLines("the run", rlog)
  st <- study_status(s)
  k <- match("DM", st$output_id)
  expect_false(is.na(st$log[k]))
  expect_identical(readLines(st$log[k]), "the run")
  # (a report no run made and with no preview: none)
  expect_true(is.na(st$log[match("VS", st$output_id)]))
  # a preview after the run: its log
  Sys.setFileTime(plog, Sys.time() + 3600)
  st <- study_status(s)
  expect_identical(st$log[match("DM", st$output_id)], plog)
})

test_that("a run's counts are its reports and ARDs, and its warnings issues.csv's (#1186)", {
  d <- file.path(tempfile("runc"), "20260101_100000_all")
  dir.create(d, recursive = TRUE)
  on.exit(unlink(dirname(d), recursive = TRUE), add = TRUE)
  utils::write.csv(data.frame(part = rep(c("ard", "tfl"), each = 2L), output_id = c("A", "B", "A", "B"),
                              status = "OK"), file.path(d, "run.csv"), row.names = FALSE)
  n <- .run_counts(d)
  expect_identical(c(n$reports, n$ards), c(2L, 2L))
  expect_identical(nrow(n$warnings), 0L)
  utils::write.csv(data.frame(program = c("programs/ard/A.R", "programs/tfl/B.R"), output_id = c("A", "B"),
                              level = c("warning", "error"), source = "log",
                              text = c("bind_items(): the same key", "x")),
                   file.path(d, "issues.csv"), row.names = FALSE)
  w <- .run_counts(d)$warnings
  expect_identical(w$output_id, "A")
  expect_match(w$text, "bind_items", fixed = TRUE)
  # (a folder without them: none)
  expect_identical(.run_counts(tempfile())$reports, 0L)
})

test_that("a report whose analyses changed since its run is to be made again on the Runs list too; the run stays as it is", {
  local_home()
  s <- lr_study("LR20")
  dir.create(file.path(s$path, "data", "adam"), recursive = TRUE, showWarnings = FALSE)
  adsl <- file.path(s$path, "data", "adam", "adsl.rds")
  saveRDS(data.frame(USUBJID = 1:3), adsl)
  t0 <- Sys.time() + 600  # after the study's files were written, as a real run is
  recs <- rbind(lr_ard_row(s, "DM"), lr_ard_row(s, "VS"))
  a <- fake_run(s$path, "20260101_100000_all", "ard", c("DM", "VS"), finished = t0 - 300, ard_status = recs)
  b <- fake_run(s$path, "20260101_100100_all", "tfl", c("DM", "VS"), finished = t0 - 200)
  runs <- file.path(s$path, "runs")
  files <- function() {
    f <- list.files(runs, recursive = TRUE, all.files = TRUE)
    data.frame(file = f, md5 = unname(tools::md5sum(file.path(runs, f))), time = file.mtime(file.path(runs, f)))
  }
  before <- files()
  rows <- list_batches(s)
  state <- function(s) {
    st <- study_status(s)
    stats::setNames(st$status, st$output_id)
  }
  expect_identical(state(s), c(DM = "ok", VS = "ok"))
  expect_identical(unname(.report_marks(s$planner, s)), c("ok", "ok"))
  # new data alone: a run is the result of its time, no report is marked
  saveRDS(data.frame(USUBJID = 1:2), adsl)
  Sys.setFileTime(adsl, t0)
  expect_identical(state(s), c(DM = "ok", VS = "ok"))
  # DM's analysis changed: both lists say so, VS is left alone
  s$planner <- lr_cells(s$planner, "variables", s$planner$ard$analyses$output_id == "DM", "AGE | HEIGHTBL")
  s <- suppressMessages(save_study(s))
  st <- study_status(s)
  expect_identical(state(s), c(DM = "outdated", VS = "ok"))
  expect_identical(st$why, c("ard:DM", ""))
  expect_identical(unname(.report_marks(s$planner, s)), c("outdated", "ok"))
  # the finished runs: every file and their rows as they were
  expect_identical(files(), before)
  expect_identical(list_batches(s), rows)
  # a later run of the ARD alone where VS's failed: an error, with that run's log
  d <- fake_run(s$path, "20260102_100000_ard", "ard", "VS", status = "ERROR", finished = t0 - 100)
  st <- study_status(s)
  expect_identical(state(s)[["VS"]], "error")
  expect_identical(st$log[st$output_id == "VS"], file.path(d, "logs", "VS.log"))
})

test_that("a study setup written again with the same text outdates no report; another text does", {
  local_home()
  s <- lr_study("LR9")
  t0 <- Sys.time() + 60
  fake_run(s$path, "20260101_100000_all", "tfl", "DM", finished = t0,
           report_status = data.frame(output_id = "DM", ard = "", setup = .report_setup_hash(s$path)))
  f <- .study_setup_present(s$path)[["setup"]]
  # (the company's word set to another value and back: the same file, a later time)
  Sys.setFileTime(f, t0 + 60)
  expect_identical(light(s)[["DM"]], "ok")
  cat("# another setup\n", file = f, append = TRUE)
  expect_identical(.report_run_state(s)$why[1L], "setup")
})

test_that("a failed run whose setup is written again with the same text stays an error; another text is to be run again", {
  local_home()
  s <- lr_study("LR12")
  t0 <- Sys.time() + 60
  fake_run(s$path, "20260101_100000_all", "tfl", "DM", status = "ERROR", finished = t0,
           report_status = data.frame(output_id = "DM", ard = "", setup = .report_setup_hash(s$path)))
  f <- .study_setup_present(s$path)[["setup"]]
  Sys.setFileTime(f, t0 + 60)
  expect_identical(.report_run_state(s, "DM")$state, "error")
  cat("# another setup\n", file = f, append = TRUE)
  st <- .report_run_state(s, "DM")
  expect_identical(c(st$state, st$why), c("outdated", "setup"))
})

test_that("a failed run of what has changed since is to be run again, not an error", {
  local_home()
  s <- lr_study("LR9")
  s <- suppressMessages(save_study(s))
  t0 <- Sys.time() + 2
  rec <- lr_ard_row(s, "DM")
  fake_run(s$path, "20260101_100000_all", "tfl", "DM", status = "ERROR",
           finished = t0, ard_status = rec)
  state <- function() .report_run_state(s, "DM")[c("state", "why")]
  expect_identical(state()$state, "error")
  # a save that changes nothing of it: still the error
  s <- suppressMessages(save_study(s))
  expect_identical(state()$state, "error")
  # the ARD definition mended
  s$planner <- lr_cells(s$planner, "variables", s$planner$ard$analyses$output_id == "DM", "BMI")
  expect_identical(unlist(state(), use.names = FALSE), c("outdated", "ard:DM"))
  expect_identical(light(s)[["DM"]], "outdated")
  # the program mended
  cat("# mended\n", file = file.path(s$path, "programs", "tfl", "DM.R"), append = TRUE)
  expect_identical(state()$why, "program ard:DM")
})

test_that("a failed figure whose table's ARD changed since is to be run again, not an error", {
  local_home()
  s <- lr_study("LR9F")
  s <- suppressMessages(save_study(s))
  # VS stands for a figure that prints DM's ARD (the official run's decision)
  testthat::local_mocked_bindings(
    .fig_ard_reads = function(p, output_id, ...) if (identical(output_id, "VS")) "DM" else character())
  fake_run(s$path, "20260101_100000_all", "tfl", "VS", status = "ERROR",
           finished = Sys.time() + 2, ard_status = lr_ard_row(s, "DM"))
  state <- function() unlist(.report_run_state(s, "VS")[c("state", "why")], use.names = FALSE)
  expect_identical(state()[1L], "error")
  # the table's analyses mended: the failure is of what is no more
  s$planner <- lr_cells(s$planner, "variables", s$planner$ard$analyses$output_id == "DM", "BMI")
  expect_identical(state(), c("outdated", "ard:DM"))
})

test_that("a failed ARD run of a definition changed since is outdated, as the report is", {
  local_home()
  s <- lr_study("LR10")
  s <- suppressMessages(save_study(s))
  fake_run(s$path, "20260101_100000_all", "ard", "DM", status = "ERROR",
           ard_status = lr_ard_row(s, "DM", error = "stopped"))
  state <- function() {
    d <- ard_status(s, from = "run")
    d$state[d$output_id == "DM"]
  }
  expect_identical(state(), "error")
  s$planner <- lr_cells(s$planner, "variables", s$planner$ard$analyses$output_id == "DM", "BMI")
  expect_identical(state(), "outdated")
})

test_that("the analysis step's mark: made when the working, the preview's or the run's ARD is current", {
  expect_identical(.step_ard_state("outdated", "missing", "built"), "built")
  expect_identical(.step_ard_state("not built", "current", "not built"), "built")
  expect_identical(.step_ard_state("outdated", "missing", "not built"), "outdated")
  expect_identical(.step_ard_state("not built", "outdated", character()), "outdated")
  expect_identical(.step_ard_state("not built", "missing", "not built"), "not built")
  # (the runs do not read: a current one may be there)
  expect_identical(.step_ard_state("not built", "missing", "not known"), "not known")
  expect_identical(.step_ard_state("built", "missing", "not known"), "built")
  expect_identical(.step_ard_state("outdated", "missing", "not known"), "outdated")
  local_home()
  s <- lr_study("LR11")
  s <- suppressMessages(save_study(s))
  .write_ard_record(s, lr_ard_row(s, "DM", definition = "an earlier one"))
  shiny::testServer(server_for("LR11"), {
    rv <- session$userData$rv
    session$setInputs(target = "DM", nav = "make", step = "ard")
    expect_match(output$step_mark_ard$html, "ARD: outdated", fixed = TRUE)
    # an official run made it from the definition as it is
    fake_run(s$path, "20260101_100000_all", "ard", "DM", ard_status = lr_ard_row(s, "DM"))
    rv$status_ver <- rv$status_ver + 1L
    session$flushReact()
    expect_match(output$step_mark_ard$html, "ARD: made", fixed = TRUE)
  })
})

test_that("the working ARD not made and the runs not read: the analysis step says not known", {
  local_home()
  s <- lr_study("LR12")
  s <- suppressMessages(save_study(s))
  d <- fake_run(s$path, "20260101_100000_all", "ard", "DM", ard_status = lr_ard_row(s, "DM"))
  writeLines(character(), file.path(d, "run.csv"))
  shiny::testServer(server_for("LR12"), {
    session$setInputs(target = "DM", nav = "make", step = "ard")
    expect_match(output$step_mark_ard$html, "Not known", fixed = TRUE)
    expect_no_match(output$step_mark_ard$html, "not made", fixed = TRUE)
    html <- output$ard_outline$html
    expect_match(html, "This report&#39;s ARD: Not known|This report's ARD: Not known")
    expect_no_match(html, "not made yet|has not been made")
  })
})

test_that("a file a program sources is compared by the run's record, by time without one", {
  root <- tempfile("study")
  run <- file.path(root, "runs", "r1")
  dir.create(file.path(root, "programs", "tfl"), recursive = TRUE)
  dir.create(run, recursive = TRUE)
  prog <- file.path(root, "programs", "tfl", "T1.R")
  own <- file.path(root, "programs", "own.R")
  writeLines('source("programs/own.R")', prog)
  writeLines("x <- 1", own)
  md5 <- unname(tools::md5sum(prog))
  # the run ended long before the files came here (a study copied)
  ended <- Sys.time() - 86400
  expect_true(.program_changed(prog, root, md5, ended, run))
  utils::write.csv(data.frame(path = "programs/own.R", size = 7, md5 = unname(tools::md5sum(own))),
                   file.path(run, "snapshot.csv"), row.names = FALSE)
  expect_false(.program_changed(prog, root, md5, ended, run))
  # another content, whatever its time
  writeLines("x <- 12", own)
  Sys.setFileTime(own, ended - 86400)
  expect_true(.program_changed(prog, root, md5, ended, run))
})
