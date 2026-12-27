# A report of a kind its template does not make (tflspec's resolve stops with
# class tflspec_kind_mismatch): its program is the one line that stops, with
# tflspec's message, so the study still opens and saves; the class is matched,
# not the text.

mismatch <- function(...) {
  stop(structure(class = c("tflspec_kind_mismatch", "error", "condition"),
                 list(message = "T-1: the report is a figure, and its template x/y makes a table.", call = NULL)))
}

test_that("a kind mismatch is a program that stops with tflspec's message, and it can be written", {
  local_mocked_bindings(.report_program_made = mismatch)
  code <- .report_program(NULL, "T-1", date = as.Date("2026-01-01"))
  expect_match(code[length(code)], "the report is a figure, and its template x/y makes a table.", fixed = TRUE)
  expect_match(code[length(code)], "^stop\\(")
  expect_true(any(grepl("^#  Generated  :", code)))
  f <- file.path(withr_tempdir(), "p.R")
  expect_no_error(.write_program(code, f))
  expect_error(eval(parse(f)), "the report is a figure", fixed = TRUE)
  # (the data part has none: nothing to put in a program)
  expect_null(.report_program(NULL, "T-1", part = "data", todo = FALSE))
})

test_that("another error is not taken for a kind mismatch", {
  local_mocked_bindings(.report_program_made = function(...) stop("other"))
  expect_error(.report_program(NULL, "T-1"), "other")
})

test_that("the right kind set in the file and the study read again: the message is gone", {
  local_home()
  s <- new_study("KM1", planner = add_output(new_planner(), "T1", type = "table", description = "one"))
  f <- file.path(s$path, "spec", "outputs", "T1.yml")
  writeLines(c("datasets:", "  - {dataset: ADSL, level: ADaM, path: adam/adsl.rds}",
               "populations:", "  - id: SAF", "    dataset: ADSL", "    where: !r SAFFL == \"Y\"",
               "    label: Safety Population"), file.path(s$path, "spec", "data.yml"))
  put <- function(kind) writeLines(c("spec_version: 3", "id: T1", paste("kind:", kind), "label: One", "template:",
                                     "  name: tflspec_v1/t_summary", "  population: SAF", "  by: TRT01A", "  continuous: AGE"), f)
  said <- function(p) any(grepl("the report is a figure, and its template", program_code(p, "T1"), fixed = TRUE))
  put("figure")
  s1 <- suppressMessages(reload_from_spec("KM1"))
  # (the message is there only when tflspec stops on a kind its template does
  # not make: asked of its behaviour, not of a version)
  stops <- tryCatch({
    tflspec::tfl_resolve_output(s1$planner$spec$outputs[["T1"]], s1$planner$spec$study)
    FALSE
  }, tflspec_kind_mismatch = function(e) TRUE, error = function(e) FALSE)
  if (stops) expect_true(said(s1$planner))
  expect_identical(readLines(f)[3], "kind: figure")
  put("table")
  s2 <- suppressMessages(reload_from_spec("KM1"))
  expect_false(said(s2$planner))
})
