# The example drafts that ship with the AI material (inst/ai/example/drafts)
# are what an agent copies: each must pass the check a report gets, in the
# example oncology study whose TOC and shells they were written from.

test_that("the AI example drafts pass tfl_check_spec() with no error or warning", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("ggsurvfit")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- outs_study(withr::local_tempdir())
  src <- list.files(system.file("ai", "example", "drafts", package = "tflplanner"), "[.]yml$",
                    full.names = TRUE)
  expect_gt(length(src), 0L)
  out <- file.path(d, "spec", "outputs")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  file.copy(src, out, overwrite = TRUE)
  for (f in src) {
    id <- sub("[.]yml$", "", basename(f))
    r <- suppressMessages(tflspec::tfl_check_spec(d, output_id = id))
    bad <- r[r$level %in% c("error", "warning"), , drop = FALSE]
    expect_identical(nrow(bad), 0L, info = paste(id, bad$message, collapse = "\n"))
  }
})

test_that("a figure example draft on a template writes no data steps and no plot:", {
  for (f in list.files(system.file("ai", "example", "drafts", package = "tflplanner"), "^F-.*[.]yml$",
                       full.names = TRUE)) {
    y <- yaml::read_yaml(f)
    if (is.null(y$template$name) || is.list(y$template$name)) next
    expect_null(y$plot)
    expect_null(y$data$steps)
  }
})

test_that("#1195: a figure task's draft leaves its titles to a header that prints them", {
  o <- list(id = "F-1", kind = "figure", label = "A", page = list())
  # no study, or a header that does not print the report's titles: they stay
  expect_identical(.ai_fig_titles(o, c("A", "B"))$page$titles, list("A", "B"))
  # a header that prints them (tflspec_v1's page_standard): none, the label holds the title
  local_mocked_bindings(.ai_prompt_titles_in_header = function(study_dir) c("OUTPUT_LABEL", "OUTPUT_TITLE"))
  expect_null(.ai_fig_titles(o, c("A", "B"), "study")$page$titles)
})

test_that("#1195: the figure task's draft in the example study checks with no titles warning", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- outs_study(withr::local_tempdir())
  f <- file.path(d, "ai", "spec", "outputs", "F-14-2-2.yml")
  expect_true(file.exists(f))
  expect_identical(yaml::read_yaml(f)$label, "Kaplan-Meier Plot of Overall Survival")
  file.copy(f, file.path(d, "spec", "outputs"), overwrite = TRUE)
  r <- suppressMessages(tflspec::tfl_check_spec(d, output_id = "F-14-2-2"))
  expect_false(any(r$part %in% "page" & r$item %in% "titles"))
})

test_that("#1192: the figure task's template example parses clean; data steps or plot: beside a template are refused", {
  txt <- .ai_prompt_file("templates-figure")
  expect_false(grepl("step: read", txt, fixed = TRUE))
  ex <- regmatches(txt, regexpr("```yaml\n(.|\n)*?```", txt, perl = TRUE))
  lines <- strsplit(ex, "\n", fixed = TRUE)[[1L]]
  a <- tfl_ai_parse(lines, "figure")
  expect_identical(NROW(a$problems), 0L)
  expect_s3_class(a$design, "tfl_ai_tpl_figure")
  expect_true("tflspec_v1/f_km" %in% unlist(a$design$template))
  old <- append(lines, c("data:", "  - {step: read, dataset: ADTTE}"), after = 1L)
  expect_gt(NROW(tfl_ai_parse(old, "figure")$problems), 0L)
  old <- append(lines, "plot: {legend: bottom}", after = 1L)
  expect_gt(NROW(tfl_ai_parse(old, "figure")$problems), 0L)
})
