# An official run's reports combined into one RTF with a table of contents
# (spec 5-7, #1205): the run's RTFs, the failed ones left out, the file kept
# with the run and noted in its batch.txt; the Runs tab's step in an R
# process of its own.  The runs are fake (helper-runs.R): an RTF as
# rtfreporter writes it, nothing run.

skip_on_cran()

cb_study <- function(id = "CB") {
  p <- add_output(new_planner(), "DM", process_code = "x <- 1")
  p <- add_output(p, "VS", process_code = "x <- 1")
  p <- add_output(p, "AE", process_code = "x <- 1")
  new_study(id, planner = p)
}

# one report's RTF as rtfreporter writes it: its lines
cb_rtf <- function(title) {
  f <- tempfile(fileext = ".rtf")
  on.exit(unlink(f))
  doc <- rtfreporter::rtf_document() |>
    rtfreporter::rtf_tables(data.frame(Parameter = "Age", Value = "51.0")) |>
    rtfreporter::rtf_titles(list(title))
  suppressMessages(rtfreporter::generate_rtfreport(doc, f, overwrite = TRUE))
  readLines(f, warn = FALSE)
}

test_that("combine_batch(): the run's good RTFs in one file; a failed or missing report left out and said", {
  local_home()
  s <- cb_study()
  for (id in c("DM", "VS", "AE")) {
    writeLines("x <- 1", file.path(s$path, "programs", "tfl", paste0(id, ".R")))
  }
  b <- "20260101_100000_report"
  # DM and VS made; VS failed but left a file; AE not made
  fake_run(s$path, b, ids = c("DM", "VS"), status = c("OK", "Error"),
           files = list("output/tfl/DM.rtf" = cb_rtf("Demographics"),
                        "output/tfl/VS.rtf" = cb_rtf("Vital Signs")))
  s <- open_study(s$path)
  msgs <- character()
  res <- withCallingHandlers(combine_batch(s, b),
                             message = function(m) {
                               msgs <<- c(msgs, conditionMessage(m))
                               invokeRestart("muffleMessage")
                             })
  expect_identical(res$batch, b)
  expect_identical(normalizePath(res$file, "/"),
                   normalizePath(file.path(s$path, "runs", b, "output", "combined.rtf"), "/"))
  expect_true(file.exists(res$file))
  expect_identical(res$included$output_id, "DM")
  expect_setequal(res$missing$output_id, c("VS", "AE"))
  expect_identical(res$failed, "VS")
  expect_true(any(grepl("VS", msgs)))
  # the run's record names the file
  bt <- readLines(file.path(s$path, "runs", b, "batch.txt"))
  expect_true(any(grepl("^Combined : .* output/combined.rtf \\(1 reports; left out: ", bt)))
  # (the combined file is not an RTF of the run's next time)
  rtf <- .combine_run_rtfs(s, file.path(s$path, "runs", b), exclude = character())
  expect_false(any(grepl("combined", basename(rtf$files))))
  expect_identical(rtf$failed, "VS")
})

test_that("combine_batch(): no run that made reports, a run that is not one: an error", {
  local_home()
  s <- cb_study("CB2")
  expect_error(combine_batch(s), "no official run that made reports")
  fake_run(s$path, "20260101_100000_ard", part = "ard", ids = "DM")
  expect_error(combine_batch(open_study(s$path), "20260101_100000_ard"), "no official run")
})

test_that("the Runs tab combines in an R process of its own and reads its result (8-7-7)", {
  local_home()
  s <- cb_study("CB3")
  writeLines("x <- 1", file.path(s$path, "programs", "tfl", "DM.R"))
  b <- "20260101_100000_report"
  fake_run(s$path, b, ids = "DM", files = list("output/tfl/DM.rtf" = cb_rtf("Demographics")))
  key <- .combine_bg_start(open_study(s$path), b)
  expect_true(.combine_bg_busy(key))
  expect_error(.combine_bg_start(open_study(s$path), b), "being combined")
  expect_null(.combine_bg_result(key))
  .combine_jobs[[key]]$px$wait(180000)
  res <- .combine_bg_result(key)
  expect_null(res$error)
  expect_identical(res$batch, b)
  expect_identical(res$included$output_id, "DM")
  expect_true(file.exists(res$file))
  expect_false(.combine_bg_busy(key))
})

test_that("the Runs tab: no run to combine is said; the button is on the tab", {
  local_home()
  new_study("CB4", planner = add_output(new_planner(), "DM"))
  shiny::testServer(server_for("CB4"), {
    session$setInputs(batch_combine = 1)
  })
  expect_true(grepl("batch_combine", paste(as.character(app_ui()), collapse = "")))
})
