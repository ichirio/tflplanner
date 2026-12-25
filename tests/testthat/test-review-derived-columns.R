# The data check counts the columns a data row's own R makes (4-2-2-2)

rdc_review <- function(then, variable) {
  s <- .rv_study()
  ad <- s$ard$analysis_data
  s$ard$analysis_data$then <- if ("then" %in% names(ad)) NA_character_ else NA_character_
  s$ard$analysis_data$then[s$ard$analysis_data$data_id == "adae_sub"] <- then
  an <- s$ard$analyses
  i <- which(an$data %in% "adae_sub")[1L]
  an$variables[i] <- variable
  s$ard$analyses <- an
  r <- .rv_review(s)
  r[r$rule == "A01" & r$sheet == "analyses", , drop = FALSE]
}

test_that("4-2-2-2: a column a data row's then makes with mutate() is a column", {
  r <- rdc_review("dplyr::mutate(NEWCOL = 1) |> dplyr::filter(NEWCOL > 0)", "NEWCOL")
  expect_equal(nrow(r), 0L)
})

test_that("4-2-2-2: a column nobody makes is still an error", {
  r <- rdc_review("dplyr::mutate(NEWCOL = 1)", "NOBODYMAKES")
  expect_equal(nrow(r), 1L)
  expect_match(r$message, "NOBODYMAKES")
  r0 <- rdc_review(NA_character_, "NOBODYMAKES")
  expect_equal(nrow(r0), 1L)
})

test_that("4-2-2-2: a then with a step the review cannot read leaves the analysis out", {
  expect_equal(nrow(rdc_review("my_helper() |> dplyr::mutate(NEWCOL = 1)", "NOBODYMAKES")), 0L)
  expect_equal(nrow(rdc_review("dplyr::select(USUBJID)", "NOBODYMAKES")), 0L)
})
