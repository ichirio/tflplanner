
test_that("the analysis data sheet's rows follow every change (it is normalized once while the same)", {
  x <- add_output(new_planner(), "T1")
  x <- set_ard_rows(x, "analysis_data", "T1", data.frame(data_id = "adsl_saf", from = "ADSL"))
  expect_identical(.adata_rows(x, "T1")$data_id, "adsl_saf")
  # another sheet (a row added, a value changed, the sheet emptied): its rows
  x <- set_ard_rows(x, "analysis_data", "T1", data.frame(data_id = c("adsl_saf", "adae_saf"), from = c("ADSL", "ADAE")))
  expect_identical(.adata_rows(x, "T1")$data_id, c("adsl_saf", "adae_saf"))
  d <- ard_rows(x, "analysis_data", "T1")
  d$from[2] <- "ADCM"
  x <- set_ard_rows(x, "analysis_data", "T1", d)
  expect_identical(.adata_rows(x, "T1")$from[2], "ADCM")
  y <- new_planner()
  expect_identical(nrow(.adata_rows(y, "T1")), 0L)
  # and back to the first planner's
  expect_identical(.adata_rows(x, "T1")$from, c("ADSL", "ADCM"))
})

test_that("the datasets of an analysis data include those its join reads", {
  # t_response: the responses are joined on from a data made from ADRS, so ADRS is read too
  ad <- data.frame(
    data_id = c("adsl_sub", "adrs_sub", "resp_sub"),
    from = c("ADSL", "ADRS", "adsl_sub"),
    population_id = NA_character_,
    subjects_in = c(NA, "adsl_sub", NA),
    join = c(NA, NA, "join(adrs_sub, by = USUBJID, vars = AVALC)"),
    stringsAsFactors = FALSE)
  expect_identical(.adata_datasets(ad, "resp_sub"), c("ADSL", "ADRS"))
  # a join of the data itself or of a name that is no data does not loop or add
  ad$join[3] <- "join(resp_sub, by = X) | join(ADRS, by = Y)"
  expect_identical(.adata_datasets(ad, "resp_sub"), "ADSL")
})

test_that("the datasets of an analysis data include those its code or then reads by name", {
  # a data made by R of its own that reads another data of the report (the screen's `code`)
  ad <- data.frame(
    data_id = c("adsl_sub", "adrs_sub", "mine"),
    from = c("ADSL", "ADRS", "adsl_sub"),
    population_id = NA_character_, subjects_in = NA_character_,
    code = c(NA, NA, "adsl_sub |> dplyr::left_join(adrs_sub, by = 'USUBJID')"),
    then = NA_character_, stringsAsFactors = FALSE)
  expect_identical(.adata_datasets(ad, "mine"), c("ADSL", "ADRS"))
  ad$code[3] <- "adsl_sub |> dplyr::filter(" # not R: no data read, no error
  expect_identical(.adata_datasets(ad, "mine"), "ADSL")
})
