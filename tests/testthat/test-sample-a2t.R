# A2-T (tflspec#984, canon 11-15: the analysis set lives on the data):
# SAMPLE-01's tables say their set on the data rows that make their
# subjects; a report's `common:` is an old form that stops (tflspec#1156).
# Every report's set is read where its data says it, and its programs build.

# The sets the sample's reports have (F-14-2-4 since tflplanner#858)
a2t_sets <- c(`T-14-1-1` = "SAF", `T-14-1-1C` = "SAF", `T-14-1-1S` = "SAF", `T-14-1-2` = "SAF",
              `T-14-1-3` = "SAF", `T-14-1-4` = "SCRF", `T-14-1-5` = "ENR", `T-14-1-6` = "ENR",
              `T-14-2-1` = "SAF", `T-14-2-2` = "SAF", `T-14-2-3` = "SAF", `T-14-3-1` = "SAF",
              `T-14-3-1C` = "SAF", `T-14-3-2` = "SAF", `F-14-2-4` = "SAF")

a2t_sample_dir <- function() system.file("sample", "SAMPLE-01", package = "tflplanner")

test_that("no report of the sample has `common:` (A2-T; spec 9-3, tflspec#1156)", {
  fs <- list.files(file.path(a2t_sample_dir(), "spec", "outputs"), pattern = "[.]ya?ml$",
                   full.names = TRUE)
  expect_gt(length(fs), 10L)
  has <- vapply(fs, function(f) {
    "common" %in% names(yaml::read_yaml(f, handlers = list(r = function(x) x)))
  }, NA)
  expect_identical(basename(fs[has]), character())
})

test_that("a report's `common:` stops, naming where its set goes (spec 9-3, tflspec#1156)", {
  d <- withr::local_tempdir()
  f <- file.path(d, "T-14-1-1.yml")
  txt <- readLines(file.path(a2t_sample_dir(), "spec", "outputs", "T-14-1-1.yml"))
  at <- grep("^template:", txt)[1L]
  writeLines(append(txt, c("common:", "  population: SAF"), after = at), f)
  e <- expect_error(tflspec::tfl_read_output(f), class = "tflspec_spec_form")
  expect_identical(e$problems$form, "report_common")
  expect_match(conditionMessage(e), "tfl_set_report_set()", fixed = TRUE)
})

test_that("SAMPLE-01's reports: each set read where its data says it, the programs and the page's set line built (A2-T)", {
  skip_on_cran()
  root <- withr::local_tempdir()
  expect_true(file.copy(a2t_sample_dir(), root, recursive = TRUE))
  new <- file.path(root, "SAMPLE-01")
  sn <- tflspec::tfl_read_study_spec(new)
  on <- tflspec::tfl_read_outputs(new)
  expect_length(on, 20L)
  for (id in names(a2t_sets)) {
    expect_identical(tflspec::tfl_report_set(on[[id]]), a2t_sets[[id]], info = id)
  }
  same <- function(f) tryCatch(f(), error = function(e) paste("error:", conditionMessage(e)))
  # (the page's {OUTPUT_POPULATION}: the set's label; NA none)
  set_line <- function(o, st) {
    v <- tflspec::tfl_report_tokens(o, study = st)
    if ("OUTPUT_POPULATION" %in% names(v)) v[["OUTPUT_POPULATION"]] else NA_character_
  }
  no_tok <- function(o) {
    if (is.list(o$tokens)) o$tokens$OUTPUT_POPULATION <- NULL
    o
  }
  for (id in names(on)) {
    expect_false(startsWith(as.character(same(function() tflspec::tfl_ard_code(sn, id, save = TRUE)))[1L], "error:"), info = id)
    expect_false(startsWith(as.character(same(function() tflspec::tfl_report_code(on[[id]], study = sn)))[1L], "error:"), info = id)
  }
  expect_identical(set_line(no_tok(on[["T-14-1-5"]]), sn), "Screened Set")
})
