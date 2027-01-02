# Each set of tabs has a number of its own in the page (app_ui()): shiny draws
# it by chance, and with two of one number a tab showed another's body.

test_that("the page's sets of tabs have a number each, also when shiny draws one twice", {
  numbers <- function(ui) {
    html <- as.character(ui)
    m <- regmatches(html, gregexpr("<div[^>]*tab-content[^>]*>", html))[[1L]]
    sub('.*data-tabsetid="([^"]+)".*', "\\1", grep("data-tabsetid", m, value = TRUE))
  }
  # (every set in the page is seen: as many as the page's HTML has)
  ui <- app_ui()
  expect_gt(length(numbers(ui)), 9L)
  expect_setequal(.tabset_numbers(ui), numbers(ui))
  expect_length(.tabset_numbers(ui), length(numbers(ui)))
  expect_identical(anyDuplicated(numbers(ui)), 0L)
  # the first two drawn alike
  drawn <- 0L
  local_mocked_bindings(p_randomInt = function(...) {
    drawn <<- drawn + 1L
    if (drawn <= 2L) 5000L else 5000L + drawn
  }, .package = "shiny")
  expect_gt(anyDuplicated(.tabset_numbers(.app_ui_made("en"))), 0L)
  drawn <- 0L
  ui <- app_ui()
  expect_identical(anyDuplicated(numbers(ui)), 0L)
  expect_gt(drawn, length(numbers(ui)))
})
