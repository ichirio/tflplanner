# A figure's or a listing's program starts with the report's analysis data
# it reads (tflspec's tfl_ard_code(part = "data")): a figure's read step
# names one (`data:`), a listing's row its `data` or an analysis set's
# subjects (`population_id`)

dp_planner <- function() {
  p <- add_output(new_planner(), "L1", type = "listing")
  p <- add_output(p, "L2", type = "listing")
  p <- add_output(p, "F1", type = "figure")
  # (its rows written, then the spec they say)
  p$spec <- NULL
  p$ard$datasets <- .normalize_ard_sheet(data.frame(
    dataset = c("ADAE", "ADSL"), level = "ADaM",
    path = c("data/adam/adae.rds", "data/adam/adsl.rds")), "datasets")
  p$ard$populations <- .normalize_ard_sheet(data.frame(
    population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\""), "populations")
  p <- set_analysis_data(p, "L1", "adae_ser", from = "ADAE", where = "AESER == \"Y\"")
  p <- set_analysis_data(p, "F1", "adae_ser", from = "ADAE", where = "AESER == \"Y\"")
  p <- set_lf_rows(p, "listings", "L1", data.frame(data = "adae_ser", sort = "USUBJID"))
  p <- set_lf_rows(p, "listing_cols", "L1", data.frame(vars = "USUBJID"))
  p <- set_lf_rows(p, "listings", "L2", data.frame(dataset = "ADAE", population_id = "SAF"))
  p <- set_lf_rows(p, "listing_cols", "L2", data.frame(vars = "USUBJID"))
  rows_planner(p)
}

test_that("a listing of an analysis data, or of an analysis set's subjects: its data part first", {
  p <- dp_planner()
  code <- unlist(strsplit(data_lines(p, "L1"), "\n", fixed = TRUE))
  expect_true(any(startsWith(code, "adae_ser <- ")))
  expect_true("data <- adae_ser |>" %in% code)
  expect_lt(grep("^adae_ser <- ", code)[1L], match("data <- adae_ser |>", code))
  expect_silent(parse(text = program_code(p, "L1")))
  code2 <- unlist(strsplit(data_lines(p, "L2"), "\n", fixed = TRUE))
  expect_true(any(startsWith(code2, "adsl_sub <- ")))
  expect_true(any(grepl("dplyr::inner_join(", code2, fixed = TRUE)))
  expect_true(any(grepl("dplyr::select(adsl_sub, USUBJID),", code2, fixed = TRUE)))
  expect_lt(grep("^adsl_sub <- ", code2)[1L], grep("dplyr::select(adsl_sub, USUBJID),", code2, fixed = TRUE)[1L])
  expect_identical(sum(code2 == "# ---- data ----"), 1L)
})

test_that("a listing whose set is the report list's only: its program keeps the set's subjects, as tflspec's (review S5)", {
  p <- dp_planner()
  p <- set_lf_rows(p, "listings", "L2", data.frame(dataset = "ADAE"))
  expect_true(is.na(lf_rows(p, "listings", "L2")$population_id))
  for (id in c("L1", "L2")) p <- .spec_set_toc_population(p, id, "SAF")
  expect_identical(report_population(p, "L2"), "SAF")
  code <- unlist(strsplit(data_lines(p, "L2"), "\n", fixed = TRUE))
  expect_true(any(startsWith(code, "adsl_sub <- ")))
  expect_true(any(grepl("dplyr::inner_join(", code, fixed = TRUE)))
  # the same program as the row's own set gives
  expect_identical(data_lines(p, "L2"), data_lines(dp_planner(), "L2"))
  # the row is not changed: the set is read, not written
  expect_true(is.na(lf_rows(p, "listings", "L2")$population_id))
  # a listing of an analysis data: that data's set -- the report's not added
  expect_identical(data_lines(p, "L1"), data_lines(dp_planner(), "L1"))
})
