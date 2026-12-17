# Every table and listing of the sample study builds in a session, as the app builds it
# (tflspec::tfl_run_output(): the report's ARD, its content run with
# tfl_content_run() -- what the preview and the AI's check run -- and its
# RTF).  The CI sample run (test-sample-run-heavy.R) runs the programs only
# (run_batch()), which do not run tfl_content_run()'s checks: T-14-2-3
# stopped here and not there (ichirio/tflspec#1332).

test_that("every table and listing of the sample study builds with tfl_run_output() (tflspec#1332)", {
  skip_on_cran()
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if(length(tflplanner:::.sample_missing()) > 0L,
          "packages the sample's programs need are missing")
  home <- withr::local_tempdir()
  withr::local_options(tflplanner.home = home)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(create_sample_study(run = FALSE))
  # (the tables and the listing: a figure of the sample's own code reads
  # objects its program's data steps make, which tfl_run_output() does not
  # make -- a question of its own, not this check's)
  outs <- tflspec::tfl_read_outputs(s$path)
  ids <- names(outs)[vapply(outs, function(o) !identical(o$kind, "figure"), NA)]
  expect_gt(length(ids), 10L)
  failed <- character()
  for (id in ids) {
    r <- tryCatch(suppressWarnings(suppressMessages(tflspec::tfl_run_output(id, dir = s$path))),
                  error = function(e) e)
    if (inherits(r, "error")) failed[id] <- conditionMessage(r)
  }
  expect_identical(failed, character(), info = paste(names(failed), failed, sep = ": ", collapse = "\n"))
})
