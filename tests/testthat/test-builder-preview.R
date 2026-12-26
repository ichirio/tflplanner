
test_that("the preview table is never narrower than its longest lines; a value is not broken (#1186)", {
  g <- .pv_colgroup(c(4, 2, 2), 3L, c(30L, 12L, 12L))
  expect_identical(g$style, "width: 100%; min-width: max(36em, calc(54ch + 36px));")
  # (no longest lines known: the least width as before)
  expect_identical(.pv_colgroup(c(4, 2, 2), 3L, NULL)$style, "width: 100%; min-width: 36em;")
  css <- as.character(app_ui())
  expect_match(css, ".rp-pv.rp-pv-fixed td.rp-pv-val { white-space: pre; overflow-wrap: normal; }",
               fixed = TRUE)
})
