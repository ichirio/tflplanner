test_that("the Data tab's preview header names the dataset chosen", {
  expect_identical(.data_preview_title(), "Preview")
  expect_identical(.data_preview_title(NULL), "Preview")
  expect_identical(.data_preview_title(NA_character_), "Preview")
  expect_identical(.data_preview_title(""), "Preview")
  expect_identical(.data_preview_title("ADSL"), "Preview: ADSL")
  expect_match(.data_preview_title("ADSL"), "ADSL", fixed = TRUE)
})

test_that("the title is in the app's language", {
  ja <- function(x) tr(x, "ja")
  expect_identical(.data_preview_title("ADSL", ja), sprintf(ja("Preview: %s"), "ADSL"))
  expect_no_match(.data_preview_title("ADSL", ja), "Preview", fixed = TRUE)
})
