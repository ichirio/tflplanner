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

# What the first programs that did not run said: a failure names its reason,
# also where only its text is kept
run_said <- function(b) {
  r <- b$result[b$result$status != "OK", , drop = FALSE]
  paste(c(sprintf("%d of %d not OK", nrow(r), nrow(b$result)),
          sprintf("%s %s: %s %s", r$part, r$output_id, r$status, r$note)[seq_len(min(3L, nrow(r)))]),
        collapse = " // ")
}

test_that("the finished sample's programs all run (ARD, then the reports)", {
  s <- heavy_sample(run = FALSE)
  b <- suppressMessages(run_batch(s, c("ard", "tfl")))
  expect_true(b$ok, info = run_said(b))
  expect_setequal(study_status(s)$status, "ok")
})

test_that("the study with its results runs again, one report, without an error", {
  s <- heavy_sample(run = TRUE)
  id <- s$planner$outputs$output_id[1L]
  b <- suppressMessages(run_batch(s, only = id))
  expect_true(b$ok, info = run_said(b))
  expect_identical(nrow(list_batches(s)), 2L)
  # the others are still the shipped run's, current
  expect_setequal(study_status(s)$status, "ok")
})

test_that("in a folder with a blank and a Japanese letter, a page made with the study is the page a run of its report writes", {
  home <- file.path(withr::local_tempdir(), "my home \u8a66\u9a13")
  dir.create(home)
  skip_on_cran()
  skip_if_not(identical(tolower(Sys.getenv("TFLPLANNER_HEAVY")), "true"), "heavy test: set TFLPLANNER_HEAVY=true")
  skip_if(length(tflplanner:::.sample_missing()) > 0L, "packages the sample's programs need are missing")
  withr::local_options(tflplanner.home = home)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(tflplanner::create_sample_study())
  id <- s$planner$outputs$output_id[1L]
  rtf <- report_info(s$planner, id)$file
  made <- list.files(file.path(s$path, "runs"), full.names = TRUE)
  b <- suppressMessages(run_batch(s, only = id))
  expect_true(b$ok, info = run_said(b))
  bdir <- if (dir.exists(b$batch)) b$batch else file.path(s$path, "runs", basename(b$batch))
  # (the time of the footer and the run's own name are no part of it)
  plain <- function(f) {
    x <- gsub("[0-9]{2}[A-Z][a-z]{2}[0-9]{4} +[0-9]{2}:[0-9]{2}", "<time>",
              paste(readLines(f, warn = FALSE, encoding = "latin1"), collapse = "\n"))
    gsub("runs/[0-9]{8}_[0-9]{6}_[a-z]+/", "runs/<run>/", x)
  }
  expect_identical(plain(file.path(made, rtf)), plain(file.path(bdir, rtf)))
})

test_that("the shipped results are what the SPEC and the templates make now", {
  s <- heavy_sample(run = TRUE)
  p <- s$planner
  type <- vapply(p$outputs$output_id, function(id) report_info(p, id)$type, "")
  ids <- c(p$outputs$output_id[type == "table"][1L], p$outputs$output_id[type == "figure"][1L])
  ids <- ids[!is.na(ids)]
  b <- suppressMessages(run_batch(s, only = ids))
  expect_true(b$ok, info = run_said(b))
  # the times of the footers and a figure's picture bytes are no part of it
  plain <- function(f) {
    x <- paste(readLines(f, warn = FALSE, encoding = "latin1"), collapse = "\n")
    x <- gsub("[0-9]{2}[A-Z][a-z]{2}[0-9]{4} +[0-9]{2}:[0-9]{2}", "<time>", x)
    # (the RTF breaks the picture into lines of 126 digits; its bytes differ with the fonts of the PC)
    gsub("([0-9A-Fa-f]{20,}\n)+", "<picture>\n", x)
  }
  shipped <- tempfile("shipped")
  utils::unzip(system.file("sample", "DMY-001-SAMPLE", "results.zip", package = "tflplanner"), exdir = shipped)
  shipped <- file.path(shipped, "tfl")
  for (id in ids) {
    info <- report_info(p, id)
    rtf <- info$file  # (relative to a batch folder)
    bdir <- if (dir.exists(b$batch)) b$batch else file.path(s$path, "runs", basename(b$batch))
    # (the shipped page has the mark where this run printed the program's path)
    now <- file.path(withr::local_tempdir(), basename(rtf))
    file.copy(file.path(bdir, rtf), now)
    expect_gt(.sample_path_swap(now, bdir, file.path(study_layout()[["programs_tfl"]], info$program), "mark"), 0L)
    expect(identical(plain(now), plain(file.path(shipped, basename(rtf)))),
           paste0("the shipped result of ", id, " is not what the SPEC and the installed templates make now: ",
                  "run `Rscript data-raw/make-sample-study.R` (from the repository's root) to build it again"))
  }
})

test_that("14.1.6 (t_summary), given the safety set and the actual arm, is 14.1.3's table (t_dm_baseline) cell by cell", {
  s <- heavy_sample(run = FALSE)
  f <- file.path(s$path, "spec", "outputs", "14.1.6.yml")
  txt <- readLines(f, warn = FALSE, encoding = "UTF-8")
  expect_identical(sum(grepl("population: FAS", txt, fixed = TRUE)), 1L)
  expect_identical(sum(grepl("by: TRT01P", txt, fixed = TRUE)), 1L)
  txt <- sub("population: FAS", "population: SAF", txt, fixed = TRUE)
  writeLines(sub("by: TRT01P", "by: TRT01A", txt, fixed = TRUE), f, useBytes = TRUE)
  s <- suppressMessages(save_study(open_study(s$path)))
  b <- suppressMessages(run_batch(s, only = c("14.1.3", "14.1.6")))
  expect_true(b$ok, info = run_said(b))
  bdir <- if (dir.exists(b$batch)) b$batch else file.path(s$path, "runs", basename(b$batch))
  # the whole page but the report's number (title, program, file) and the footer's time
  page <- function(id) {
    x <- paste(readLines(file.path(bdir, report_info(s$planner, id)$file), warn = FALSE, encoding = "latin1"),
               collapse = "\n")
    x <- gsub("[0-9]{2}[A-Z][a-z]{2}[0-9]{4} +[0-9]{2}:[0-9]{2}", "<time>", x)
    gsub(id, "<id>", x, fixed = TRUE)
  }
  expect_identical(page("14.1.6"), page("14.1.3"))
})
