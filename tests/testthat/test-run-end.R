# When an official run ends -- this session's, or one it did not start (the
# app restarted, another session, R) -- the report list's marks and the
# table builder's ARD follow it without a reload.

run_end_server <- function() {
  skip_on_cran()
  function(input, output, session) app_server(input, output, session, open_study("SAMPLE-01"))
}
run_end_marks <- function(h) {
  c(not_built = lengths(regmatches(h, gregexpr("○", h))),
    ok = lengths(regmatches(h, gregexpr("●", h))))
}

test_that("a run this session did not start: the marks and the builder's ARD follow it", {
  skip_on_cran()
  local_home()
  suppressMessages(sample_study_copy())
  shiny::testServer(run_end_server(), {
    session$setInputs(nav = "outputs")
    expect_identical(run_end_marks(output[["rp-list"]]$html)[["ok"]], 0L)
    session$setInputs(target = "T-14-1-5", nav = "make", step = "content",
                      content_nav = "content", table_nav = "builder")
    session$elapse(1000)
    expect_match(output$builder_note$html, "no ARD yet", fixed = TRUE)
    # made elsewhere: no job of this session
    invisible(suppressMessages(run_batch(open_study("SAMPLE-01"), "ard")))
    for (i in 1:5) session$elapse(1100)
    expect_false(grepl("no ARD yet", output$builder_note$html %||% "", fixed = TRUE))
    # the marks come as marks, the list is not drawn again for them (#9184)
    re <- session$userData$run_end
    mk <- re$marks()
    expect_false(is.null(mk))
    expect_true(mk$seq > attr(re$rows(), "seq"))
    expect_true(all(c("T-14-1-5", "F-14-2-3") %in% names(mk$marks)))
    # drawn again for another reason, the list has them
    session$setInputs(nav = "outputs")
    m <- run_end_marks(output[["rp-list"]]$html)
    expect_true(m[["ok"]] + m[["not_built"]] > 0L)
  })
})

test_that("a run in the background draws nothing again: the list, the report list's table, the step marks", {
  skip_on_cran()
  local_home()
  suppressMessages(sample_study_copy())
  shiny::testServer(run_end_server(), {
    session$setInputs(nav = "outputs")
    session$elapse(3100)
    re <- session$userData$run_end
    rv <- session$userData$rv
    rows0 <- attr(re$rows(), "seq")
    view0 <- re$view()
    status_ver0 <- rv$status_ver
    ard_ver0 <- rv$ard_ver
    invisible(suppressMessages(run_batch(open_study("SAMPLE-01"), "ard")))
    for (i in 1:3) session$elapse(1100)
    # nothing that draws the page was invalidated
    expect_identical(attr(re$rows(), "seq"), rows0)
    expect_identical(rv$status_ver, status_ver0)
    expect_identical(rv$ard_ver, ard_ver0)
    expect_identical(re$view(), view0)
    # what follows it: the marks, the ARD's state, the Runs tab
    expect_false(is.null(re$marks()))
    expect_true(re$runs_ver() > 0L)
    expect_true(re$ard_state_ver() > 0L)
  })
})

test_that("the marks a run sent are the browser's: one span a report", {
  m <- .report_mark_msg(c(A = "ok", B = "not built", C = NA))
  expect_identical(names(m), c("A", "B"))
  expect_identical(m$A$mark, .report_state_marks[["ok"]])
  expect_match(m$B$cls, "^rp-mark text-muted$")
})

test_that("the stamp of a study's run results: the batches' run.csv and batch.txt, not the working output nor the logs", {
  d <- withr_tempdir()
  expect_identical(.run_files_stamp(d), c(runs = "", done = ""))
  # the working output of a preview or a hand run: the screens do not read
  # it, so it is not watched
  dir.create(file.path(d, study_layout()[["ard"]]), recursive = TRUE)
  writeLines("output_id", file.path(d, study_layout()[["ard"]], "ard_status.csv"))
  dir.create(file.path(d, study_layout()[["tfl"]]), recursive = TRUE)
  writeLines("x", file.path(d, study_layout()[["tfl"]], "T1.rtf"))
  s1 <- .run_files_stamp(d)
  expect_identical(s1, c(runs = "", done = ""))
  # a log written (a preview's, all through a run): no change
  dir.create(file.path(d, study_layout()[["logs_preview"]]), recursive = TRUE)
  writeLines("x", file.path(d, study_layout()[["logs_preview"]], "T1.log"))
  expect_identical(.run_files_stamp(d), s1)
  # a run going on has its run.csv; it is done when batch.txt is written
  dir.create(file.path(d, "runs", "20261011_000000_all"), recursive = TRUE)
  writeLines("part", file.path(d, "runs", "20261011_000000_all", "run.csv"))
  s2 <- .run_files_stamp(d)
  expect_match(s2[["runs"]], "^1 ")
  expect_identical(s2[["done"]], "")
  writeLines("Finished : 2026-10-11 00:00:00", file.path(d, "runs", "20261011_000000_all", "batch.txt"))
  s3 <- .run_files_stamp(d)
  expect_identical(s3[["runs"]], s2[["runs"]])
  expect_match(s3[["done"]], "^1 ")
})

test_that("the report list's ARD marks wait till a tab that shows them is opened", {
  skip_on_cran()
  local_home()
  suppressMessages(sample_study_copy())
  # (the report list's ARD state: ard_status(from = "run").  The Study ARD
  # table's own call is an output, drawn by testServer but not on a hidden tab)
  n <- 0L
  real <- .ard_status
  local_mocked_bindings(.ard_status = function(study, from = "working", only = NULL) {
    # (of one report alone: the open report's own line, not the list's marks)
    if (identical(from, "run") && length(only) != 1L) n <<- n + 1L
    real(study, from, only)
  })
  shiny::testServer(run_end_server(), {
    re <- session$userData$run_end
    session$setInputs(nav = "study")
    session$elapse(1100)
    # the rows are there, without the ARD's state
    expect_true("T-14-1-5" %in% re$rows()$output_id)
    expect_identical(n, 0L)
    # the report list: worked out, and kept when the Study tab is back
    session$setInputs(nav = "outputs")
    expect_true("T-14-1-5" %in% re$rows()$output_id)
    expect_gt(n, 0L)
    seq1 <- attr(re$rows(), "seq")
    session$setInputs(nav = "study")
    session$elapse(1100)
    expect_identical(attr(re$rows(), "seq"), seq1)
  })
})
