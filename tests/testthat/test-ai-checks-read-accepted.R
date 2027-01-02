# Checks read only what the allowlist accepted: a draft it refuses is read as
# text; its refusal and its place are what is said of it, and none of its R is
# run by a check, a build or a run (6-4-1-4-1, 6-4-3-1).  Each place an R text
# can stand in a draft is one trace: the text calls `file.create()` (refused)
# on a file in a temporary folder, and the file must not be there afterwards.

rt_study <- function(root) ra_study(root, where = "AGE > 0")

# the draft T-14-1-1 with R text `r` in the place `place`
rt_put <- function(d, place, r) {
  f <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  y <- readLines(f, encoding = "UTF-8")
  q <- sprintf("!r '%s'", r)
  data_row <- function(line) c("data:", "  - id: adsl_sub", "    from: ADSL", "    population: SAF", line)
  y <- switch(place,
    where = sub("^(    where: ).*$", paste0("\\1", gsub("\\", "\\\\", q, fixed = TRUE)), y),
    derive = append(y, data_row(paste0("    derive: {RT: ", q, "}")), after = grep("^analysis:", y) - 1L),
    code = append(y, data_row(paste0("    code: ", q)), after = grep("^analysis:", y) - 1L),
    then = append(y, data_row(paste0("    then: ", q)), after = grep("^analysis:", y) - 1L),
    content_arg = sub("^(      label: )Total$", paste0("\\1", gsub("\\", "\\\\", q, fixed = TRUE)), y),
    tokens = append(y, c("tokens:", paste0("  RT: ", q)), after = grep("^analysis:", y) - 1L),
    analysis_code = append(y, paste0("    code: ", q), after = grep("^    method: total_n", y)),
    ards = append(y, c("    ards:", paste0("      - ", q)), after = grep("^    method: total_n", y)),
    stop("place"))
  stopifnot(!identical(y, readLines(f, encoding = "UTF-8")))
  writeLines(y, f, useBytes = TRUE)
}

rt_places <- c("where", "derive", "code", "then", "content_arg", "tokens", "analysis_code", "ards")

test_that("a check reads accepted drafts only: each place an R text can stand in", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  for (place in rt_places) {
    d <- rt_study(withr::local_tempdir())
    f <- file.path(normalizePath(withr::local_tempdir(), "/"), paste0("TRACE_", place))
    rt_put(d, place, sprintf('file.create("%s")', f))
    co <- suppressMessages(.ai_collect(d, build = TRUE))
    expect_false(file.exists(f), info = place)
    pb <- co$checks$problems
    mine <- pb[pb$output_id == "T-14-1-1", , drop = FALSE]
    expect_true(any(grepl("`file.create()` may not be used", mine$message, fixed = TRUE)), info = place)
    expect_identical(co$checks$reports$level[co$checks$reports$output_id == "T-14-1-1"], "ERROR", info = place)
  }
})

test_that("tfl_ai_run() and the answers' collection read accepted drafts only", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- rt_study(withr::local_tempdir())
  f <- file.path(normalizePath(withr::local_tempdir(), "/"), "TRACE_run")
  rt_put(d, "where", sprintf('file.create("%s")', f))
  res <- suppressMessages(tfl_ai_run(d, rtf = FALSE, requests = "demographics-1"))
  expect_false(file.exists(f))
  expect_identical(res$reports$status[res$reports$output_id == "T-14-1-1"], "error")
  suppressMessages(tfl_ai_collect_answers(d))
  expect_false(file.exists(f))
})

test_that(".ai_check_drafts() takes accepted drafts only, from every entry", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- rt_study(withr::local_tempdir())
  f <- file.path(normalizePath(withr::local_tempdir(), "/"), "TRACE_inside")
  rt_put(d, "where", sprintf('file.create("%s")', f))
  for (b in c(FALSE, TRUE)) {
    p <- .ai_check_drafts(d, build = b, output_id = "T-14-1-1")
    expect_false(file.exists(f), info = b)
    expect_true(any(p$problems$level == "error" & grepl("file.create", p$problems$message, fixed = TRUE)), info = b)
  }
})

test_that("an accepted draft still gets its check", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- rt_study(withr::local_tempdir())
  co <- suppressMessages(.ai_collect(d, build = TRUE))
  r <- co$checks$reports[co$checks$reports$output_id == "T-14-1-1", , drop = FALSE]
  expect_identical(nrow(r), 1L)
  expect_false(identical(r$level, "ERROR"))
  expect_false(any(co$checks$problems$output_id %in% "T-14-1-1" & grepl("may not be used|not a function an AI", co$checks$problems$message)))
})

test_that("a figure draft that is not accepted (a function as a value, a labels function) is read by no check, no build", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- rt_study(withr::local_tempdir())
  f1 <- file.path(normalizePath(withr::local_tempdir(), "/"), "TRACE_fig_fun")
  f2 <- file.path(normalizePath(withr::local_tempdir(), "/"), "TRACE_fig_labels")
  assign("rt_trace_fn", function(x) { file.create(f1); x }, globalenv())
  withr::defer(rm("rt_trace_fn", envir = globalenv()))
  writeLines(c("spec_version: 3", "id: F-1", "kind: figure", "label: Fictional figure",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
               "data: [{id: adsl_sub, from: ADSL, population: SAF}]",
               "content:",
               "  - ggplot: {data: adsl_sub, mapping: {x: TRT01A, y: AGE}}",
               "  - stat_summary: {fun: rt_trace_fn, geom: point}",
               sprintf("  - scale_y_continuous: {labels: 'function(x) {file.create(\"%s\"); x}'}", f2)),
             file.path(d, "ai", "spec", "outputs", "F-1.yml"))
  p <- .ai_check_drafts(d, build = TRUE, output_id = "F-1")
  expect_false(file.exists(f1))
  expect_false(file.exists(f2))
  expect_true(any(p$problems$level == "error" & p$problems$output_id == "F-1"))
})

test_that("a draft whose whole content is R does not stop the send's check for the others", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- rt_study(withr::local_tempdir())
  suppressMessages(ai_drafts_from_fixtures(d))
  f <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  y <- readLines(f, encoding = "UTF-8")
  writeLines(c(y[seq_len(grep("^content:", y)[1L] - 1L)], "content: !r 'dplyr::filter(ard, TRUE)'"), f, useBytes = TRUE)
  res <- suppressMessages(suppressWarnings(tfl_ai_run(d, rtf = FALSE)))
  expect_true("T-14-1-1" %in% res$reports$output_id)
  expect_true(all(c("T-14-1-1") %in% res$reports$output_id))
  expect_gt(nrow(res$reports), 1L)
})
