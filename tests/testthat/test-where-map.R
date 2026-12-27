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

test_that("an item's conditions keep their form: the old value where the R says the same, a map while it fits", {
  r <- tflspec::tfl_r
  map <- list(AESER = "Y")
  # the same R: the old value itself (a map, an !r, a list of conditions)
  expect_identical(.where_keep_forms(list(where = r('AESER == "Y"')), list(where = map))$where, map)
  expect_identical(.where_keep_forms(list(where = r('AESER == "Y"')), list(where = r('AESER == "Y"')))$where, r('AESER == "Y"'))
  expect_identical(.where_keep_forms(list(where = r('SAFFL %in% c("N", NA, "")')),
                                     list(where = list(SAFFL = list("N", NULL))))$where, list(SAFFL = list("N", NULL)))
  # changed: a map that still fits stays a map, one that does not becomes !r
  expect_identical(.where_keep_forms(list(where = r('AESER == "N"')), list(where = map))$where, list(AESER = "N"))
  expect_identical(.where_keep_forms(list(where = r("AGE >= 65")), list(where = map))$where, r("AGE >= 65"))
  # an !r that would fit stays !r; a new condition is a map where it fits
  expect_identical(.where_keep_forms(list(where = r('AESER == "N"')), list(where = r('AESER == "Y"')))$where, r('AESER == "N"'))
  expect_identical(.where_keep_forms(list(where = r('AESER == "N"')), list())$where, list(AESER = "N"))
  # other arguments and values that are no typed R are not touched
  expect_identical(.where_keep_forms(list(by = "TRT01A", where = map), list(where = map)), list(by = "TRT01A", where = map))
})

test_that("a map is shown to the fields as its R, and an untouched field sends no change", {
  expect_identical(.tpl_r_text(list(AESER = "Y")), 'AESER == "Y"')
  expect_identical(.cond_field_text(list(AESER = "Y")), 'AESER == "Y"')
  expect_identical(.cond_field_text(tflspec::tfl_r("AGE >= 65")), "AGE >= 65")
  expect_identical(.only_r_value(list(AESER = "Y")), list(AESER = "Y"))
  expect_s3_class(.only_r_value("AESER"), "tfl_r")
  prm <- list(def = list(input = "condition"))
  shown <- list(AESER = "Y", TRTEMFL = "Y")
  # the field as drawn, untouched: not written
  expect_null(.tpl_field_arg('AESER == "Y" & TRTEMFL == "Y"', "r", prm, shown))
  # edited to another value of the same variables: a map
  expect_identical(.tpl_field_arg('AESER == "N" & TRTEMFL == "Y"', "r", prm, shown), list(AESER = "N", TRTEMFL = "Y"))
  # edited to a range: !r
  expect_identical(.tpl_field_arg("AESTDY > 1", "r", prm, shown), tflspec::tfl_r("AESTDY > 1"))
  # an argument that is no condition keeps its R
  expect_identical(.tpl_field_arg("x > 1", "r", list(def = list(input = "pick")), NULL), tflspec::tfl_r("x > 1"))
})

where_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))
}

test_that("plan_filter's where: a map is read as R, written back a map while it fits, kept through a save", {
  skip_on_cran()
  s <- where_sample()
  home <- getOption("tflplanner.home")
  id <- "T-14-1-1"
  rel <- "spec/outputs/T-14-1-1.yml"
  # a person builds a condition in the field where there was none: R the rows fit a map -> written as a map
  p <- .builder_item_write(s$planner, id, "plan_filter", list(where = tflspec::tfl_r('variable == "AGE"')))
  w <- .builder_args(builder_items(p, id), "plan_filter")$where
  expect_true(.is_where_map(w))
  expect_identical(w, list(variable = "AGE"))
  expect_true(any(grepl("variable: AGE", p$spec$text[[rel]], fixed = TRUE)))
  expect_identical(.filter_where_text(w), 'variable == "AGE"')
  # the same R again (the field read back): no change of the file
  p2 <- .builder_item_write(p, id, "plan_filter", list(where = tflspec::tfl_r('variable == "AGE"')))
  expect_identical(p2$spec$text[[rel]], p$spec$text[[rel]])
  # a range does not fit a map: !r; and back to a map-fitting R an !r stays !r
  p3 <- .builder_item_write(p, id, "plan_filter", list(where = tflspec::tfl_r("n > 0")))
  expect_s3_class(.builder_args(builder_items(p3, id), "plan_filter")$where, "tfl_r")
  p4 <- .builder_item_write(p3, id, "plan_filter", list(where = tflspec::tfl_r('variable == "AGE"')))
  expect_s3_class(.builder_args(builder_items(p4, id), "plan_filter")$where, "tfl_r")
  # saved and opened again: still the map
  s$planner <- p
  s <- suppressMessages(save_study(s, home = home))
  s2 <- suppressMessages(open_study("SAMPLE-01", home = home))
  expect_identical(.builder_args(builder_items(s2$planner, id), "plan_filter")$where, list(variable = "AGE"))
})
