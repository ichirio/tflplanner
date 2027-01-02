# 1-4-1-1, 1-4-2-2, 1-4-3-1, 1-4-4-2, 1-8-1-1: the Study tab's settings as
# R functions, the ones the tab calls

ss_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))
}

# a planner with its object (the study's own facts are the object's: a planner of the view alone has none)
ss_planner <- function() .spec_of_fields(new_planner(), list(study_id = "SS-1"))

test_that("1-4: set_study_settings() sets rounding, treatment, header words and font; NA clears; study_settings() reads", {
  x <- ss_planner()
  s0 <- study_settings(x)
  expect_identical(names(s0), c("rounding", "treatment", "company", "analysis_type",
                                "font", "font_lang", "font_size"))
  x <- set_study_settings(x, rounding = "r", treatment = "TRT01P", company = "Acme Pharma",
                          analysis_type = "Final")
  s1 <- study_settings(x)
  expect_identical(unname(s1[c("rounding", "treatment", "company", "analysis_type")]),
                   c("r", "TRT01P", "Acme Pharma", "Final"))
  # the tab's own writes: the same cells
  expect_identical(study_token(x, "COMPANY"), "Acme Pharma")
  expect_identical(.study_setting(x, "treatment"), "TRT01P")
  # one given stays; NA or "" clears
  x2 <- set_study_settings(x, company = NA)
  expect_true(is.na(study_settings(x2)[["company"]]))
  expect_identical(study_settings(x2)[["treatment"]], "TRT01P")
  x3 <- set_study_settings(x, treatment = "")
  expect_true(is.na(study_settings(x3)[["treatment"]]))
  expect_error(set_study_settings(x, rounding = "excel"), "sas")
  expect_error(set_study_settings(x, font_size = "big"), "number of points")
})

test_that("1-4-4-2: the font, its language and its size in points are the study's page values", {
  skip_on_cran()
  s <- ss_sample()
  p <- s$planner
  p <- set_study_settings(p, font = "Courier New", font_size = 9,
                          font_lang = "latin = Courier New | east_asian = MS Mincho")
  v <- study_settings(p)
  expect_identical(v[["font"]], "Courier New")
  expect_identical(v[["font_size"]], "9")
  expect_identical(v[["font_lang"]], "latin = Courier New | east_asian = MS Mincho")
  expect_identical(study_page_value(p, "font_size_half_points"), "18")
  p2 <- set_study_settings(p, font_size = "")
  expect_true(is.na(study_settings(p2)[["font_size"]]))
  # rounding of a study with a spec: spec/options.yml
  p3 <- set_study_settings(p, rounding = "r")
  expect_identical(.forced_rounding(p3), "r")
  expect_true("spec/options.yml" %in% names(p3$spec$text))
})

test_that("1-8-1-1: copy_company_cells() copies the company's cell statistics, the chosen items or all that differ", {
  skip_on_cran()
  s <- ss_sample()
  p <- s$planner
  co <- list(categorical = "n == 0 ~ '0'; {n} ({p:.1f%})",
             continuous = list(n = "{N:.0f}", `Mean (SD)` = "{mean:.1f} ({sd:.2f})"))
  testthat::local_mocked_bindings(.cells_company = function() co)
  q <- copy_company_cells(p, "continuous")
  expect_identical(.cells_study(q)$continuous, co$continuous)
  expect_identical(nrow(.cells_company_diff(q, co)), 0L)
  # none given: all that differ
  expect_identical(.cells_study(copy_company_cells(p))$continuous, co$continuous)
  expect_identical(copy_company_cells(q), q)
  expect_error(copy_company_cells(p, "bogus"), "The items to copy")
})

test_that("1-9-1-1: the study's setup code is read and set; blank clears; the keys are the study ARD rows", {
  x <- set_study_setup_text(ss_planner(), "library(dplyr)\noptions(digits = 4)")
  expect_identical(study_setup_text(x), "library(dplyr)\noptions(digits = 4)")
  expect_identical(x$setup, study_setup_text(x))
  expect_true(is.na(study_setup_text(set_study_setup_text(x, "  "))))
  expect_true(is.na(study_setup_text(set_study_setup_text(x, NA))))
  # the keys: the study sheet of the study ARD
  y <- set_ard_rows(new_planner(), "study", rows = data.frame(key = "id", value = "USUBJID"))
  expect_identical(ard_rows(y, "study")$value[ard_rows(y, "study")$key == "id"], "USUBJID")
})
