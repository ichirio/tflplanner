# What defines a report: its analysis set and, for a dataset of parameters
# (PARAMCD), its parameter -- an AI answer without them is an error, never a
# guess (the shell always says them)

req_vars <- data.frame(dataset = c("ADSL", "ADSL", "ADLB", "ADLB", "ADLB", "ADLB"),
                       variable = c("USUBJID", "TRT01A", "USUBJID", "PARAMCD", "PARAM", "AVAL"),
                       stringsAsFactors = FALSE)
req_out <- function(analysis, population = "SAF", rows = list(group = "variable"), data = NULL) {
  o <- spec_output("table", "T-1", label = "Labs",
             ard = list(analysis_data = data, analyses = list(analysis)),
             content = list(tflspec::tfl_item("table_plan", list(cols = "TRT01A", rows = rows))))
  # (the set on a subjects row: the setter stops on a report with none)
  if (length(population) && !is.na(population[1L]) && nzchar(population[1L])) {
    o$data <- list(list(id = "adsl_sub", from = "ADSL", population = population[1L]))
  }
  o
}
req_problems <- function(o) {
  p <- .ai_check_table_output(o, "outputs[1] T-1", list(populations = "SAF"), req_vars)
  p[p$severity == "error", , drop = FALSE]
}
lab <- function(...) {
  a <- list(id = "LB", method = "continuous", dataset = "ADLB", by = list("TRT01A"),
            variables = list("AVAL"))
  more <- list(...)
  a[names(more)] <- more
  a
}

test_that("a BDS analysis that keeps no parameter is an error saying what to write", {
  p <- req_problems(req_out(lab()))
  expect_true(any(grepl("keeps no parameter", p$problem) & grepl("ADLB", p$problem)))
  expect_match(p$problem[grepl("keeps no parameter", p$problem)], "PARAMCD == ", fixed = TRUE)
  # kept: its where, its data's where, PARAM in by / the rows
  expect_false(any(grepl("keeps no parameter", req_problems(req_out(lab(where = tflspec::tfl_r('PARAMCD == "ALT"'))))$problem)))
  dd <- list(list(id = "alt", from = "ADLB", where = tflspec::tfl_r('PARAMCD == "ALT"')))
  a <- lab(data = "alt")
  a$dataset <- NULL
  expect_false(any(grepl("keeps no parameter", req_problems(req_out(a, data = dd))$problem)))
  expect_false(any(grepl("keeps no parameter", req_problems(req_out(lab(by = list("TRT01A", "PARAM"))))$problem)))
  expect_false(any(grepl("keeps no parameter",
                         req_problems(req_out(lab(), rows = list(group = "PARAM")))$problem)))
  # ADSL: no parameters to keep
  expect_false(any(grepl("keeps no parameter", req_problems(req_out(
    list(id = "AGE", method = "continuous", dataset = "ADSL", by = list("TRT01A"),
         variables = list("TRT01A"))))$problem)))
})

test_that("a report with no analysis set anywhere is an error; one on an analysis is enough", {
  a <- lab(where = tflspec::tfl_r('PARAMCD == "ALT"'))
  p <- req_problems(req_out(a, population = NA_character_))
  expect_true(any(grepl("names no analysis set", p$problem)))
  a$population <- "SAF"
  expect_false(any(grepl("names no analysis set", req_problems(req_out(a, population = NA_character_))$problem)))
})

test_that("an analysis's keys: the ones tflspec reads (a template's `ards:`), no others", {
  # (t_shift's SHIFT row has `ards:`; the check takes the reader's keys)
  shift <- lab(ards = list(list(by = list("TRT01A", "PARAMCD", "ANRIND"), variables = list("BNRIND"))),
               where = tflspec::tfl_r('PARAMCD == "ALT"'))
  p <- .ai_check_table_output(req_out(shift), "outputs[1] T-1", list(populations = "SAF"), req_vars)
  expect_false(any(grepl("ards", p$where, fixed = TRUE)))
  p <- req_problems(req_out(lab(colour = "red", where = tflspec::tfl_r('PARAMCD == "ALT"'))))
  expect_true(any(grepl("LB colour", p$where, fixed = TRUE) & grepl("is not a field of analyses", p$problem)))
})

test_that("a condition written as a map: {PARAMCD: ALT} keeps the parameter, and the value of {AESER: Y} is no variable", {
  # (a data row's and an analysis's own where, the map as the file reads it)
  expect_false(any(grepl("keeps no parameter",
                         req_problems(req_out(lab(where = list(PARAMCD = "ALT"))))$problem)))
  dd <- list(list(id = "alt", from = "ADLB", where = list(PARAMCD = "ALT")))
  a <- lab(data = "alt")
  a$dataset <- NULL
  expect_false(any(grepl("keeps no parameter", req_problems(req_out(a, data = dd))$problem)))
  # a map that names no parameter keeps none
  expect_true(any(grepl("keeps no parameter", req_problems(req_out(lab(where = list(AVAL = "1"))))$problem)))
  # the keys are the variables; the values are not
  v <- rbind(req_vars, data.frame(dataset = c("ADAE", "ADAE"), variable = c("USUBJID", "AESER")))
  p <- .ai_check_table_output(req_out(list(id = "AE", method = "categorical", dataset = "ADAE", by = list("TRT01A"),
                                           variables = list("AESER"), where = list(AESER = "Y"))),
                              "outputs[1] T-1", list(populations = "SAF"), v)
  expect_false(any(grepl("\\bY\\b.*not a variable|Y is not", p$problem)))
})
