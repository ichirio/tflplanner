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
