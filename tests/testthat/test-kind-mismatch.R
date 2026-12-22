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
