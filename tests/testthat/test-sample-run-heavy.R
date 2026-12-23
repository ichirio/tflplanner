# The sample's whole run: every program of the sample study runs without
# error (the check the old data-raw/make-sample-study.R made, #879).  About a
# minute, so only the CI job "sample run" runs it (TFLPLANNER_HEAVY=true); the
# test shards and a local run leave it out.

# What a failed run says, for the CI log: for each program of run_batch()'s
# result that did not end OK, its output id and note, then the end of its log
# (`log` of run.csv is relative to the batch folder; logrx writes none for a
# program that stops before it starts, the .err beside it has the R message);
# with no result at all (no run folder, no run.csv) what the run printed.
# Never an error: it reports a run that has failed already.
show_failed_logs <- function(b, n = 40L) {
  r <- b$result
  if (is.null(r) || !nrow(r)) {
    cat("\n==== the run left no run.csv in", format(b$batch %||% "(no run folder)"), "\n")
    cat(utils::tail(b$output, n), sep = "\n")
    return(invisible(FALSE))
  }
  bad <- r[is.na(r$status) | r$status != "OK", , drop = FALSE]
  for (i in seq_len(nrow(bad))) {
    id <- if (!is.null(bad$output_id)) bad$output_id[i] else NA_character_
    cat(sprintf("\n==== %s (%s): %s\n", if (is.na(id)) basename(bad$program[i]) else id,
                bad$status[i], bad$note[i]))
    lg <- bad$log[i]
    files <- if (is.na(lg) || !nzchar(lg)) character() else
      c(file.path(b$batch %||% ".", lg), sub("[.]log$", ".err", file.path(b$batch %||% ".", lg)))
    files <- files[file.exists(files)]
    if (!length(files)) cat("(no log written", if (!is.na(lg)) paste0(": ", lg), ")\n")
    for (f in files) {
      cat("--", f, "\n")
      cat(utils::tail(readLines(f, warn = FALSE), n), sep = "\n")
    }
  }
  invisible(TRUE)
}

test_that("the sample study's programs all run (ARD, then the reports)", {
  skip_on_cran()
  skip_if_not(identical(tolower(Sys.getenv("TFLPLANNER_HEAVY")), "true"),
              "heavy test: set TFLPLANNER_HEAVY=true")
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if(length(tflplanner:::.sample_missing()) > 0L,
          "packages the sample's programs need are missing")
  home <- withr::local_tempdir()
  withr::local_options(tflplanner.home = home)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(create_sample_study(run = FALSE))
  b <- suppressMessages(run_batch(s, c("ard", "tfl")))
  if (!isTRUE(b$ok)) show_failed_logs(b)
  expect_true(b$ok)
})

test_that("show_failed_logs() names the failed programs and prints their logs, whatever the run left", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "logs", "tfl"), recursive = TRUE)
  writeLines(c("line 1", "Error in f(): boom"), file.path(d, "logs", "tfl", "t_a.log"))
  writeLines("Error: stopped before logrx", file.path(d, "logs", "tfl", "t_b.err"))
  run <- data.frame(
    output_id = c("T-A", "T-B", "T-C", "T-D"),
    program = c("p/t_a.R", "p/t_b.R", "p/t_c.R", "p/t_d.R"),
    status = c("ERROR", "ERROR", "ERROR", "OK"),
    note = c("boom", "stopped", "no program", ""),
    log = c("logs/tfl/t_a.log", "logs/tfl/t_b.log", NA, "logs/tfl/t_d.log"),
    stringsAsFactors = FALSE)
  txt <- paste(utils::capture.output(show_failed_logs(list(ok = FALSE, batch = d, result = run))), collapse = "\n")
  expect_match(txt, "T-A (ERROR): boom", fixed = TRUE)
  expect_match(txt, "Error in f(): boom", fixed = TRUE)
  expect_match(txt, "stopped before logrx", fixed = TRUE)
  expect_match(txt, "T-C (ERROR): no program", fixed = TRUE)
  expect_match(txt, "no log written", fixed = TRUE)
  expect_no_match(txt, "T-D")
  # no run folder, no run.csv: what the run printed
  txt <- paste(utils::capture.output(show_failed_logs(list(ok = FALSE, batch = NULL, result = NULL,
                                                           output = c("a", "the runner failed")))), collapse = "\n")
  expect_match(txt, "the runner failed", fixed = TRUE)
})

# The same run on a 1-arm subset of the sample (a real study may have one
# arm; the 2-arm data above has not found the 1-arm cases): the Control
# subjects are dropped from every record dataset of a temp copy (the
# committed data is not touched) and the arm's factor levels are dropped
# with them.
sample_one_arm <- function(study_path, keep = "Drug X", drop = "Control") {
  adam <- file.path(study_path, "data", "adam")
  files <- list.files(adam, "[.]rds$", full.names = TRUE)
  adsl <- readRDS(file.path(adam, "adsl.rds"))
  # (by the arm taken and the arm planned: a screen failure has only the latter)
  arm_vars <- intersect(c("TRT01A", "TRT01P", "ARM", "ARMGRP", "ACTARM"), names(adsl))
  gone <- adsl$USUBJID[Reduce(`|`, lapply(arm_vars, function(v) as.character(adsl[[v]]) %in% drop))]
  for (f in files) {
    d <- readRDS(f)
    d <- d[!(d$USUBJID %in% gone), , drop = FALSE]
    for (v in intersect(c("TRT01A", "TRT01P", "TRTA", "TRTP", "ARM", "ACTARM"), names(d))) {
      if (is.factor(d[[v]])) {
        lab <- attr(d[[v]], "label")
        d[[v]] <- droplevels(d[[v]])
        attr(d[[v]], "label") <- lab
      }
    }
    saveRDS(d, f)
  }
  # the study's codelists list the arm it has: the dropped arm's entry of
  # each report's `codelists:` (its `value:` line and the lines under it) goes
  for (f in list.files(file.path(study_path, "spec", "outputs"), "[.]yml$", full.names = TRUE)) {
    x <- readLines(f, warn = FALSE)
    gone_lines <- integer()
    for (i in grep(sprintf("^ +- value: %s$", drop), x)) {
      indent <- nchar(sub("-.*$", "", x[i]))
      j <- i
      while (j < length(x) && grepl(sprintf("^ {%d,}[^ -]", indent + 2L), x[j + 1L])) j <- j + 1L
      gone_lines <- c(gone_lines, i:j)
    }
    if (length(gone_lines)) writeLines(x[-gone_lines], f)
  }
  invisible(gone)
}

# The reports that exist only in a study of two arms: each with its reason.
# They are left out of the 1-arm run (not the whole test): every other
# program must run (T-14-2-3's ARD on a group of one subject gives missing
# statistics, not an error: tflspec's na_small_n(); T-14-2-2's hazard ratio
# is a missing estimate with one arm, and its KM estimates and F-14-2-2 run:
# ichirio/tflplanner#1045).  F-14-2-4 stays out until its message says why
# (ichirio/tflspec#1500: the ref arm is not in the data; one arm has no HR).
two_arm_only <- c(
  "F-14-2-4" = "forest plot of the hazard ratio vs Control (a Cox model): a comparison of two arms, not in a 1-arm study"
)

test_that("the sample study's programs all run on a 1-arm subset", {
  skip_on_cran()
  skip_if_not(identical(tolower(Sys.getenv("TFLPLANNER_HEAVY")), "true"),
              "heavy test: set TFLPLANNER_HEAVY=true")
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if(length(tflplanner:::.sample_missing()) > 0L,
          "packages the sample's programs need are missing")
  home <- withr::local_tempdir()
  withr::local_options(tflplanner.home = home)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(create_sample_study(run = FALSE))
  gone <- sample_one_arm(s$path)
  expect_gt(length(gone), 0L)
  # (the programs are written from the definitions when the study is saved)
  s <- suppressMessages(save_study(open_study(s$path)))
  b <- suppressMessages(run_batch(s, c("ard", "tfl"), exclude = names(two_arm_only)))
  if (!isTRUE(b$ok)) show_failed_logs(b)
  expect_true(b$ok)
})
