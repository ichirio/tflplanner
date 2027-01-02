# The data check counts the columns a data row's own R makes (4-2-2-2)

rdc_review <- function(then, variable) {
  s <- .rv_study()
  s$ard$analysis_data$then <- NA_character_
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

rdc_chain <- function(then_above, keep_below, add_below = NA_character_, then_own = NA_character_) {
  x <- tflspec::.review_ard_sheets(.rv_study()$ard)
  extra <- x$analysis_data[3, ]
  extra$data_id <- "adae_two"
  extra$from <- "adae_sub"
  extra$keep <- keep_below
  extra$add <- add_below
  extra$then <- then_own
  x$analysis_data <- rbind(x$analysis_data, extra)
  x$analysis_data$then <- c(NA, NA, then_above, then_own)
  x$analysis_data$keep[3] <- NA
  out <- .rules_data_ard(x, .cov_rv_facts(.rv_study()))
  Filter(function(r) identical(r$sheet, "analysis_data") && identical(r$row, "adae_two"), out)
}

test_that("4-2-2-2: a later data row reads the columns an earlier row's then made", {
  expect_length(rdc_chain("dplyr::mutate(WORST = AEDECOD)", "WORST"), 0L)
  # (not one nobody makes; not the row's own then: it runs after its keep)
  expect_length(rdc_chain("dplyr::mutate(WORST = AEDECOD)", "NOBODYMAKES"), 1L)
  expect_length(rdc_chain(NA_character_, "NOSUCH", then_own = "dplyr::mutate(NOSUCH = 1)"), 1L)
  # (and a step the review cannot read above it leaves the rows below out)
  expect_length(rdc_chain("my_helper()", "NOBODYMAKES"), 0L)
})

test_that("4-2-2-2: add runs before the then: a name only the then makes is still not there", {
  expect_length(rdc_chain(NA_character_, NA_character_, add_below = "TRTX",
                          then_own = "dplyr::mutate(TRTX = TRT01A)"), 1L)
})
