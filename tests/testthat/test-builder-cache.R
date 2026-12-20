# The table builder's form kept by report (tflplanner#1203 G2): drawn again
# from the cache while the report is the same, drawn anew after any change

test_that("the cache key: an edit, a study-level row, the ARD and the language each make another", {
  p <- add_standard_defaults(add_output(add_output(new_planner(), "T-A", type = "table"),
                                        "T-B", type = "table"), "BS")
  k <- function(p, m = list(by = "TRT01A"), lang = "en", ...) .bform_cache_key(p, "T-A", m, lang, ...)
  k0 <- k(p)
  expect_false(is.null(k0))
  expect_identical(k(p), k0)
  # an edit of the report
  p1 <- p
  p1$outputs$description[p1$outputs$output_id == "T-A"] <- "Another title"
  expect_false(identical(k(p1), k0))
  # a study-level row (no report's own: read by every report)
  sh <- names(Filter(function(d) is.data.frame(d) && "output_id" %in% names(d) && nrow(d), p$sheets))
  expect_true(length(sh) > 0L)
  p2 <- p
  d <- p2$sheets[[sh[[1L]]]]
  row <- d[1L, , drop = FALSE]
  row$output_id <- NA_character_
  p2$sheets[[sh[[1L]]]] <- rbind(d, row)
  expect_false(identical(k(p2), k0))
  # the ARD, the language, the cards added or switched off here
  expect_false(identical(k(p, m = list(by = "SEX")), k0))
  expect_false(identical(k(p, lang = "ja"), k0))
  expect_false(identical(k(p, added = "plan_compare"), k0))
  expect_false(identical(k(p, off = "plan_total"), k0))
  # (another report's edit: the outputs are read by every report -- drawn anew)
  p3 <- p
  p3$outputs$description[p3$outputs$output_id == "T-B"] <- "B"
  expect_false(identical(k(p3), k0))
})
