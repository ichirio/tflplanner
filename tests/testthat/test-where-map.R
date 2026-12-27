# A condition written as a map ({AESER: Y}): its R for the field, and the form it is
# written back in (SR1535, tflplanner 3-6-3-3).

test_that("a condition's value is R text: a map by tflspec, a list of conditions joined", {
  expect_identical(.where_value_r(list(AESER = "Y")), 'AESER == "Y"')
  expect_identical(.where_value_r(list(AESEV = c("MODERATE", "SEVERE"), TRTEMFL = "Y")),
                   'AESEV %in% c("MODERATE", "SEVERE") & TRTEMFL == "Y"')
  expect_identical(.where_value_r(list(AESER = list("Y", NULL))), 'AESER == "Y" | is.na(AESER) | AESER == ""')
  expect_identical(.where_value_r(tflspec::tfl_r("AGE >= 65")), "AGE >= 65")
  expect_identical(.where_value_r(list(list(AESER = "Y"), tflspec::tfl_r("AESTDY > 1"))),
                   '(AESER == "Y") & (AESTDY > 1)')
  expect_null(.where_value_r(NULL))
  expect_identical(.filter_where_text(list(variable = "AGE", stat_name = c("mean", "sd"))),
                   'variable == "AGE" & stat_name %in% c("mean", "sd")')
})

test_that("a map is one only where the reader gave one", {
  expect_true(.is_where_map(list(AESER = "Y")))
  expect_false(.is_where_map(tflspec::tfl_r("AESER == 'Y'")))
  expect_false(.is_where_map(list(list(AESER = "Y"))))
  expect_false(.is_where_map("AESER"))
  expect_false(.is_where_map(list()))
})

test_that("what is written back: a map stays a map while the rows fit, a new condition is a map, !r stays !r", {
  w <- .where_value_write
  # was a map, still fits (the same variable's values changed): a map
  expect_identical(w('AESER == "Y" & TRTEMFL == "Y"', list(AESER = "Y")), list(AESER = "Y", TRTEMFL = "Y"))
  # was a map, no longer fits (a range, not, "or" of variables): !r
  expect_s3_class(w("AGE >= 65", list(AESER = "Y")), "tfl_r")
  expect_s3_class(w('AESER != "Y"', list(AESER = "Y")), "tfl_r")
  expect_s3_class(w('AESER == "Y" | TRTEMFL == "Y"', list(AESER = "Y")), "tfl_r")
  # none before: a map where the rows fit, else !r
  expect_identical(w('AESER == "Y"', NULL), list(AESER = "Y"))
  expect_s3_class(w("AGE >= 65", NULL), "tfl_r")
  # was !r / text / a list of conditions: it stays !r, even where it would fit a map
  expect_s3_class(w('AESER == "Y"', tflspec::tfl_r('AESER == "Y"')), "tfl_r")
  expect_s3_class(w('AESER == "Y"', 'AESER == "Y"'), "tfl_r")
  expect_s3_class(w('AESER == "Y"', list(tflspec::tfl_r("A"), tflspec::tfl_r("B"))), "tfl_r")
  # nothing: no condition
  expect_null(w(NA_character_, list(AESER = "Y")))
  expect_null(w("  ", NULL))
  # zero-padded codes stay text
  expect_identical(w('SITEID == "007"', NULL), list(SITEID = "007"))
})
