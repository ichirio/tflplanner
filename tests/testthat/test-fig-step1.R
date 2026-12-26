# A figure's steps (#293, #514): "1 data", "2 analysis", the numbers from
# an ARD (optional); "3 content", the common report editor.

# (slow: its tests write study folders or start the app -- run on CI
# and locally with NOT_CRAN=true, not in CRAN's check)
skip_on_cran()

test_that("every kind has the same steps; only a listing's ARD is idle", {
  expect_identical(unname(.step_labels[c("data", "ard")]), c("1 data", "2 analysis"))
  expect_false("ard" %in% .type_idle_tabs$figure)
  expect_true("ard" %in% .type_idle_tabs$listing)
})
