# A data row with two conditions (a figure's parameter and the report's own
# `where`) is a YAML list in the sheet's cell: a study with one is read back
# after its files changed outside the app, and a condition R cannot read is
# still named.

test_that("each condition of a list is read as R of its own", {
  expect_null(.parse_problem("['PARAMCD == \"OS\"', 'AVAL > 0']"))
  expect_match(.parse_problem("['PARAMCD == \"OS\"', 'AVAL > ']"), "2:0")
  expect_null(.parse_problem("AVAL[1] > 0"))
  expect_match(.parse_problem("[AVAL"), "1:1")
})

test_that("the cell is one condition where the app needs one", {
  w <- "['# condition of the report', 'A == 1', 'B > 0 | C']"
  expect_identical(.where_text(w), "A == 1 & (B > 0 | C)")
  expect_identical(.where_text("A == 1"), "A == 1")
  expect_true(is.na(.where_text(NA_character_)))
  # a comment behind a condition does not take the next one with it
  expect_identical(.cond_put_pop("['A == 1 # first', 'B > 0']", 'SAFFL == "Y"'), 'SAFFL == "Y" & A == 1 & B > 0')
  # no condition in the list: the analysis set's alone, never `& NA`
  for (none in c("[]", "['# condition of the report']")) {
    expect_true(is.na(.where_text(none)))
    expect_identical(.cond_put_pop(none, 'SAFFL == "Y"'), 'SAFFL == "Y"')
  }
  # an item that is not R: the cell as it is, its terms not known
  expect_identical(.where_text("['A ==', 'B > 0']"), "['A ==', 'B > 0']")
  expect_null(.cond_terms("['A ==', 'B > 0']"))
  d <- data.frame(USUBJID = 1:4, A = c(1, 1, 2, 1), B = c(1, 0, 1, 0), C = c(FALSE, TRUE, TRUE, FALSE))
  expect_identical(.rows_where(d, w)$USUBJID, 1:2)
  expect_length(.cond_terms(w), 2L)
  r <- list(add = NA, distinct = NA, derive = NA, where = "['C == 1', 'B > 0']")
  expect_identical(.adata_preview_cols(d, r), c("USUBJID", "C", "B", "A"))
})

test_that("a figure with its own condition is taken in when the files changed outside", {
  home <- local_home()
  suppressMessages(sample_study_copy(home))
  s <- open_study("SAMPLE-01", home = home)
  f <- file.path(s$path, "spec/outputs/F-14-2-2.yml")
  # (the Kaplan-Meier template's row reads one parameter; the report adds)
  writeLines(c("spec_version: 3", "id: F-14-2-2", "kind: figure", "label: KM plot",
               "template:", "  name: tflspec_v1/f_km", "  population: SAF", "  param: TTSKIN",
               "  by: TRT01A", "  where: !r AVAL > 0"), f)
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  expect_identical(s$spec$status, "adopted")
  expect_null(s$spec$problems)
  d <- s$planner$ard$analysis_data
  expect_match(d$where[d$output_id == "F-14-2-2" & grepl("AVAL", d$where)], "PARAMCD.*AVAL > 0")
})
