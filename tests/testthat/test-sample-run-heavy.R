# The sample's whole run: every program of the sample study runs without
# error (the check the old data-raw/make-sample-study.R made, #879).  About a
# minute, so only the CI job "sample run" runs it (TFLPLANNER_HEAVY=true); the
# test shards and a local run leave it out.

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
  if (!isTRUE(b$ok)) {
    for (f in file.path(b$batch, b$result$log[b$result$status != "OK"])) {
      cat("\n====", f, "\n")
      cat(utils::tail(readLines(f, warn = FALSE), 40), sep = "\n")
    }
  }
  expect_true(b$ok)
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
  gone <- adsl$USUBJID[adsl$TRT01A %in% drop]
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
  invisible(gone)
}

# The reports that exist only in a study of two arms: each with its reason.
# They are left out of the 1-arm run (not the whole test): every other
# program must run (T-14-2-3's ARD on a group of one subject gives missing
# statistics, not an error: tflspec's na_small_n(), ichirio/tflplanner#1045).
two_arm_only <- c(
  "T-14-2-2" = "hazard ratio vs Control: a comparison of two arms, not in a 1-arm study",
  "F-14-2-2" = "reads the ARD of T-14-2-2 (hazard ratio vs Control): a comparison of two arms, not in a 1-arm study",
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
  b <- suppressMessages(run_batch(s, c("ard", "tfl"), exclude = names(two_arm_only)))
  if (!isTRUE(b$ok)) {
    for (f in file.path(b$batch, b$result$log[b$result$status != "OK"])) {
      cat("\n====", f, "\n")
      cat(utils::tail(readLines(f, warn = FALSE), 40), sep = "\n")
    }
  }
  expect_true(b$ok)
})
