# A new study's code lists are its copy of the series' (series.yml
# `codelists:`, which tflspec reads under the study's own): create_study()
# writes none of the company workbook's into spec/defaults.yml (10-1-7,
# tflspec 5-3-12).  A study made from a planner keeps that planner's own
# lists.  The workbook's lists stay candidates (standard_codelists()), after
# the study's series' (10-1-8).

skip_on_cran()

csc_defaults <- function(s) {
  readLines(file.path(s$path, "spec", "defaults.yml"), encoding = "UTF-8", warn = FALSE)
}
csc_series <- c("SEX", "AGEGR1", "RACE", "ETHNIC")

test_that("a new study writes no code list: it reads its series copy's", {
  local_home()
  # (the company's workbook has lists: none of them is written)
  expect_true(all(c("SEX", "RACE", "ETHNIC") %in% standard_codelists()$set))
  s <- new_study("CSC-1")
  expect_false(any(grepl("^codelists:", csc_defaults(s))))
  st <- tflspec::tfl_read_study_spec(s$path)
  expect_identical(names(st$codelists), csc_series)
  expect_true(all(attr(st$codelists, "from") == paste("series", test_series)))
  expect_identical(st$codelists$SEX, c(F = "Female", M = "Male"))
  expect_length(.own_codelists(st$codelists), 0L)
  # opened again and saved: still none written
  o <- open_study("CSC-1")
  expect_identical(o$spec$status, "same")
  o$planner <- set_study_page_value(o$planner, "font", "Arial")
  o2 <- save_study(o)
  expect_false(any(grepl("^codelists:", csc_defaults(o2))))
  expect_identical(names(tflspec::tfl_read_study_spec(o2$path)$codelists), csc_series)
})

test_that("a study made from a planner keeps that planner's own lists; the series' are read under them", {
  local_home()
  a <- new_study("CSC-2A")
  # (the study's own list ARMS and its own SEX, written in its defaults.yml)
  f <- file.path(a$path, "spec", "defaults.yml")
  # (a new study's defaults.yml is `{}`: written over)
  expect_false(any(grepl("^codelists:", readLines(f))))
  writeLines(c("codelists:", "  ARMS: [{value: P, label: Placebo}, {value: X, label: Drug X}]",
               "  SEX: [{value: F, label: Women}, {value: M, label: Men}]"), f)
  o <- open_study("CSC-2A")
  la <- .own_codelists(o$planner$spec$study$codelists)
  expect_identical(names(la), c("ARMS", "SEX"))
  s2 <- new_study("CSC-2B", planner = o$planner)
  y <- yaml::read_yaml(file.path(s2$path, "spec", "defaults.yml"))
  expect_identical(names(y$codelists), c("ARMS", "SEX"))
  st <- tflspec::tfl_read_study_spec(s2$path)
  expect_identical(.own_codelists(st$codelists), la)
  # (its own SEX wins whole; the series gives the names it lacks)
  expect_identical(st$codelists$SEX, c(F = "Women", M = "Men"))
  expect_identical(names(st$codelists), c("ARMS", "SEX", "AGEGR1", "RACE", "ETHNIC"))
})

test_that("standard_codelists(study = ): the study's series lists first, then the workbook's of other names", {
  local_home()
  wb <- standard_codelists()
  s <- new_study("CSC-5")
  cl <- standard_codelists(study = s)
  # (the series' four first, in their order, each as the series has it)
  first <- unique(cl$set)[seq_along(csc_series)]
  expect_identical(first, csc_series)
  sex <- cl[cl$set == "SEX", , drop = FALSE]
  expect_identical(sex$value, c("F", "M"))
  expect_identical(sex$label, c("Female", "Male"))
  expect_identical(sex$order, c("1", "2"))
  # the workbook's lists of other names after; none of the series' names twice
  rest <- setdiff(unique(wb$set), csc_series)
  expect_identical(unique(cl$set), c(csc_series, rest))
  expect_identical(names(cl), names(wb))
  # sets = picks among them; no study: the workbook's alone, as before
  expect_identical(unique(standard_codelists("SEX", study = s)$set), "SEX")
  expect_identical(standard_codelists(), wb)
  # a study whose own list has a series' name: that name comes from the workbook
  writeLines(c("codelists:", "  RACE: [{value: WHITE}]"), file.path(s$path, "spec", "defaults.yml"))
  cl2 <- standard_codelists(study = open_study("CSC-5"))
  expect_identical(cl2$value[cl2$set == "RACE"], wb$value[wb$set == "RACE"])
})

test_that("create_study(home = ) takes the analysis sets, data catalog and the home's workbook code lists for candidates only", {
  home_a <- local_home()
  # home B: a company with one analysis set, one dataset, one code list and
  # its own subject id
  b <- .builtin_standards()
  b$populations <- b$populations[b$populations$population_id == "SAF", , drop = FALSE]
  b$populations$population_id <- "BSAF"
  b$datasets <- b$datasets[b$datasets$dataset == "ADSL", , drop = FALSE]
  b$codelists <- b$codelists[b$codelists$set == "SEX", , drop = FALSE]
  b$settings$value[b$settings$key == "subject_id"] <- "SUBJID"
  f <- file.path(withr_tempdir(), "home-b.xlsx")
  writexl::write_xlsx(b, f)
  home_b <- withr_tempdir()
  # (home B set up, then home A the default again)
  options(tflplanner.home = home_b)
  suppressMessages(setup_tflplanner(studies_root = file.path(home_b, "ws"), standards = f))
  options(tflplanner.home = home_a)
  expect_true("RACE" %in% standard_codelists()$set)
  expect_identical(unique(standard_codelists(home = home_b)$set), "SEX")
  # a study of home B, made while home A is the default: all B's
  s <- new_study("TWO-B", home = home_b)
  expect_identical(s$planner$ard$populations$population_id, "BSAF")
  expect_identical(s$planner$ard$datasets$dataset, "ADSL")
  expect_identical(s$planner$ard$study$value[s$planner$ard$study$key == "id"], "SUBJID")
  # (its code lists are its series copy's, not the home's workbook: 10-1-7)
  y <- yaml::read_yaml(file.path(s$path, "spec", "defaults.yml"))
  expect_null(y$codelists)
  # a study of home A: A's (the built-in standards)
  a <- new_study("TWO-A")
  expect_true(all(c("SAF", "FAS") %in% a$planner$ard$populations$population_id))
  expect_false("BSAF" %in% a$planner$ard$populations$population_id)
  expect_identical(a$planner$ard$study$value[a$planner$ard$study$key == "id"], "USUBJID")
  ya <- yaml::read_yaml(file.path(a$path, "spec", "defaults.yml"))
  expect_null(ya$codelists)
})
