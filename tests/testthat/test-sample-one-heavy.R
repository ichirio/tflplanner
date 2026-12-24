# The finished sample study runs, and its shipped results are what its SPEC
# makes now.  About two minutes, so only the CI job "sample run" runs it
# (TFLPLANNER_HEAVY=true), as test-sample-run-heavy.R.

heavy_sample <- function(run, env = parent.frame()) {
  skip_on_cran()
  skip_if_not(identical(tolower(Sys.getenv("TFLPLANNER_HEAVY")), "true"),
              "heavy test: set TFLPLANNER_HEAVY=true")
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if(length(tflplanner:::.sample_missing()) > 0L,
          "packages the sample's programs need are missing")
  home <- withr::local_tempdir(.local_envir = env)
  withr::local_options(tflplanner.home = home, .local_envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(tflplanner::create_sample_study(run = run))
}

test_that("the finished sample's programs all run (ARD, then the reports)", {
  s <- heavy_sample(run = FALSE)
  b <- suppressMessages(run_batch(s, c("ard", "tfl")))
  if (!isTRUE(b$ok)) print(b$result[b$result$status != "OK", c("part", "output_id", "status", "note")])
  expect_true(b$ok)
  expect_setequal(study_status(s)$status, "ok")
})

test_that("the study with its results runs again, one report, without an error", {
  s <- heavy_sample(run = TRUE)
  id <- s$planner$outputs$output_id[1L]
  b <- suppressMessages(run_batch(s, only = id))
  if (!isTRUE(b$ok)) print(b$result[b$result$status != "OK", c("part", "output_id", "status", "note")])
  expect_true(b$ok)
  expect_identical(nrow(list_batches(s)), 2L)
  # the others are still the shipped run's, current
  expect_setequal(study_status(s)$status, "ok")
})

test_that("the shipped results are what the SPEC and the templates make now", {
  s <- heavy_sample(run = TRUE)
  p <- s$planner
  type <- vapply(p$outputs$output_id, function(id) report_info(p, id)$type, "")
  ids <- c(p$outputs$output_id[type == "table"][1L], p$outputs$output_id[type == "figure"][1L])
  ids <- ids[!is.na(ids)]
  b <- suppressMessages(run_batch(s, only = ids))
  if (!isTRUE(b$ok)) print(b$result[b$result$status != "OK", c("part", "output_id", "status", "note")])
  # the times of the footers and a figure's picture bytes are no part of it
  plain <- function(f) {
    x <- paste(readLines(f, warn = FALSE, encoding = "latin1"), collapse = "\n")
    x <- gsub("[0-9]{2}[A-Z][a-z]{2}[0-9]{4} +[0-9]{2}:[0-9]{2}", "<time>", x)
    gsub("[0-9a-f]{200,}", "<picture>", x)
  }
  shipped <- tempfile("shipped")
  utils::unzip(system.file("sample", "DMY-001-SAMPLE", "results.zip", package = "tflplanner"), exdir = shipped)
  shipped <- file.path(shipped, "tfl")
  for (id in ids) {
    rtf <- report_info(p, id)$file  # (relative to a batch folder)
    bdir <- if (dir.exists(b$batch)) b$batch else file.path(s$path, "runs", basename(b$batch))
    expect(identical(plain(file.path(bdir, rtf)), plain(file.path(shipped, basename(rtf)))),
           paste0("the shipped result of ", id, " is not what the SPEC and the installed templates make now: ",
                  "run `Rscript data-raw/make-sample-study.R` (from the repository's root) to build it again"))
  }
})
