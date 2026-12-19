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

test_that("combine_batch_reports(): the TOC's order, what the run made well; combine_batch(): the chosen ones, in the order given", {
  local_home()
  s <- cb_study()
  for (id in c("DM", "VS", "AE")) {
    writeLines("x <- 1", file.path(s$path, "programs", "tfl", paste0(id, ".R")))
  }
  b <- "20260101_100000_report"
  # DM and AE made; VS failed but left a file
  fake_run(s$path, b, ids = c("DM", "VS", "AE"), status = c("OK", "Error", "OK"),
           files = list("output/tfl/DM.rtf" = cb_rtf("Demographics"),
                        "output/tfl/VS.rtf" = cb_rtf("Vital Signs"),
                        "output/tfl/AE.rtf" = cb_rtf("Adverse Events")))
  s <- open_study(s$path)
  r <- combine_batch_reports(s, b)
  # (the study's TOC's order)
  toc <- vapply(yaml::read_yaml(file.path(s$path, "spec", "toc.yml"))$outputs, `[[`, "", "id")
  expect_identical(r$output_id, toc)
  expect_identical(r$state[match(c("DM", "VS", "AE"), r$output_id)], c("ok", "failed", "ok"))
  # the order given, not the TOC's
  res <- combine_batch(s, b, output_ids = c("DM", "AE"))
  expect_identical(res$batch, b)
  expect_identical(res$included$output_id, c("DM", "AE"))
  expect_identical(normalizePath(res$file, "/"),
                   normalizePath(file.path(s$path, "runs", b, "output", "combined.rtf"), "/"))
  res <- combine_batch(s, b, output_ids = c("AE", "DM"), toc = FALSE,
                       cover = list(title = "Study X"), book_page = "Page {AUTO_PAGE} of {AUTO_TOTAL_PAGES}")
  expect_identical(res$included$output_id, c("AE", "DM"))
  # a report the run did not make well: an error naming it
  expect_error(combine_batch(s, b, output_ids = c("DM", "VS")), "VS \\(failed\\)")
  # none given: every report it made well
  expect_setequal(combine_batch(s, b)$included$output_id, c("DM", "AE"))
  # the run's record names the file; the file is not one of the run's RTFs
  bt <- readLines(file.path(s$path, "runs", b, "batch.txt"))
  expect_true(any(grepl("^Combined : .* output/combined.rtf \\(2 reports", bt)))
  rtf <- .combine_run_rtfs(s, file.path(s$path, "runs", b))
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
  key <- .combine_bg_start(open_study(s$path), b, list(output_ids = "DM"))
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

test_that("the Runs tab's dialog: the run's reports, ticked and moved; none made: said", {
  local_home()
  s <- cb_study("CB4")
  for (id in c("DM", "VS", "AE")) writeLines("x <- 1", file.path(s$path, "programs", "tfl", paste0(id, ".R")))
  fake_run(s$path, "20260101_100000_report", ids = c("DM", "VS", "AE"), status = c("OK", "OK", "Error"),
           files = list("output/tfl/DM.rtf" = cb_rtf("Demographics"),
                        "output/tfl/VS.rtf" = cb_rtf("Vital Signs")))
  shiny::testServer(server_for("CB4"), {
    html <- function() paste(as.character(output$batch_combine_list$html), collapse = "")
    # (a row's tick names its report; the attribute's quotes are escaped)
    pos <- function(id) regexpr(sprintf("id: &#39;%s&#39;, on:", id), html(), fixed = TRUE)
    session$setInputs(batch_combine = 1)
    expect_match(html(), "2 of 2 reports chosen", fixed = TRUE)
    expect_gt(pos("DM"), 0)
    first <- if (pos("DM") < pos("VS")) "DM" else "VS"
    second <- setdiff(c("DM", "VS"), first)
    # moved down: the other first
    session$setInputs(batch_combine_move = list(id = first, dir = "down"))
    expect_lt(pos(second), pos(first))
    session$setInputs(batch_combine_tick = list(id = first, on = FALSE))
    expect_match(html(), "1 of 2 reports chosen", fixed = TRUE)
    # AE failed in the run: named, not choosable
    expect_match(html(), "AE (failed in the run)", fixed = TRUE)
    expect_identical(pos("AE")[[1L]], -1L)
  })
  expect_true(grepl("batch_combine", paste(as.character(app_ui()), collapse = "")))
})
