# 1-7-1-1, 1-7-1-2: the study's code lists as R functions: which lists the
# study has and where each comes from, a list changed whole in the study's
# defaults.yml, the series' own again.  Fictional data (SAMPLE-01).

skip_on_cran()

sca_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))
}
sca_file <- function(s) file.path(s$path, "spec", "defaults.yml")
sca_md5 <- function(s, sub) {
  f <- list.files(file.path(s$path, sub), recursive = TRUE, full.names = TRUE)
  tools::md5sum(f)
}
sca_row <- function(p, name) {
  d <- study_codelists(p)
  d[d$name == name, , drop = FALSE]
}

test_that("1-7-1-1: study_codelists() tells the series', the changed, the added and the define's lists apart", {
  local_home()
  s <- new_study("SCA-1")
  d <- study_codelists(s$planner)
  expect_identical(d$name, c("SEX", "AGEGR1", "RACE", "ETHNIC"))
  expect_identical(unique(d$from), "series")
  expect_identical(d$n[1:2], c(2L, 2L))
  p <- set_study_codelist(s$planner, "SEX", data.frame(value = c("M", "F"), label = c("M", "F")))
  p <- set_study_codelist(p, "TRT01A", data.frame(value = c("Drug X", "Control")))
  d <- study_codelists(p)
  expect_identical(stats::setNames(d$from, d$name)[c("SEX", "RACE", "TRT01A")],
                   c(SEX = "changed", RACE = "series", TRT01A = "added"))
  # a define's lists, with the variables it gives them
  p <- sca_sample()$planner
  d <- sca_row(p, "CL.SEX")
  expect_identical(d$from, "define")
  expect_identical(d$variables, "ADSL.SEX")
  expect_identical(sca_row(p, "SEX")$variables, "ADSL.SEX")
  # the reports with a list of their own
  expect_match(sca_row(p, "SEX")$own_list, "T-14-1-1", fixed = TRUE)
  expect_error(study_codelists(structure(list(), class = "tflplanner")), "no definition")
})

test_that("1-7-1-1: study_codelist() gives a list's values in order, their labels, and which the series has", {
  s <- sca_sample()
  expect_identical(study_codelist(s$planner, "SEX"),
                   data.frame(value = c("F", "M"), label = c("Female", "Male"), in_series = TRUE))
  p <- set_study_codelist(s$planner, "SEX", data.frame(value = c("F", "M", "U"),
                                                       label = c("Female", "Male", "Unknown")))
  expect_identical(study_codelist(p, "SEX")$in_series, c(TRUE, TRUE, FALSE))
  expect_identical(study_codelist(p, "CL.SEX")$label, c("Female", "Male"))
  expect_error(study_codelist(p, "NOPE"), "no code list NOPE")
})

test_that("1-7-1-2: a changed series list is written whole into defaults.yml at the save, nothing else changes", {
  s <- sca_sample()
  before <- readLines(sca_file(s))
  outputs <- sca_md5(s, "spec/outputs")
  series <- sca_md5(s, "spec/series")
  race <- study_codelist(s$planner, "RACE")[c("value", "label")]
  race <- race[c(3, 2, 1, 4, 5, 6), ]
  race$label[2] <- "Black, or African American"
  rownames(race) <- NULL
  s$planner <- set_study_codelist(s$planner, "RACE", race)
  # nothing in the files before the save
  expect_identical(readLines(sca_file(s)), before)
  s <- suppressMessages(save_study(s))
  o <- suppressMessages(open_study(s$meta$study_id))
  expect_identical(o$spec$status, "same")
  expect_identical(study_codelist(o$planner, "RACE")[c("value", "label")], race)
  expect_identical(sca_row(o$planner, "RACE")$from, "changed")
  y <- yaml::read_yaml(sca_file(s))$codelists
  expect_identical(y$RACE[[2]], list(value = "BLACK OR AFRICAN AMERICAN", label = "Black, or African American"))
  # only RACE's lines of the file differ; the reports' and the series' files are as they were
  after <- readLines(sca_file(s))
  at <- grep("^  (RACE|ETHNIC):", before)
  expect_identical(after[-(at[1]:(at[2] - 1))], before[-(at[1]:(at[2] - 1))])
  expect_identical(sca_md5(s, "spec/outputs"), outputs)
  expect_identical(sca_md5(s, "spec/series"), series)
  # the planner edited is the planner opened
  expect_identical(as.list(s$planner$sheets), as.list(o$planner$sheets))
})

test_that("1-7-1-2: a define's list is read only; its values can be written as the study's list of the variable", {
  p <- sca_sample()$planner
  sex <- study_codelist(p, "CL.SEX")
  expect_error(set_study_codelist(p, "CL.SEX", sex), "read only here.*\"SEX\"")
  expect_error(reset_study_codelist(p, "CL.SEX"), "read only here")
  p <- set_study_codelist(p, "SEX", sex)
  expect_identical(study_codelist(p, "SEX")$label, c("Female", "Male"))
  expect_error(set_study_codelist(p, "SEX", sex[c(1, 1), ]), "\"F\" twice")
  expect_error(set_study_codelist(p, "SEX", sex[0, ]), "has no value")
})

test_that("1-7-1: reset_study_codelist() gives the series' list back; a list of the study's own goes", {
  local_home()
  s <- new_study("SCA-2")
  before <- readLines(sca_file(s))
  sex <- data.frame(value = c("M", "F"), label = c("Men", "Women"))
  s$planner <- set_study_codelist(s$planner, "SEX", sex)
  s$planner <- set_study_codelist(s$planner, "TRT01A", data.frame(value = c("Drug X", "Control")))
  s <- suppressMessages(open_study(suppressMessages(save_study(s))$meta$study_id))
  expect_identical(study_codelist(s$planner, "SEX")$label, c("Men", "Women"))
  s$planner <- reset_study_codelist(s$planner, "SEX")
  expect_identical(study_codelist(s$planner, "SEX")$label, c("Female", "Male"))
  expect_identical(sca_row(s$planner, "SEX")$from, "series")
  s$planner <- reset_study_codelist(s$planner, "TRT01A")
  expect_false("TRT01A" %in% study_codelists(s$planner)$name)
  s <- suppressMessages(save_study(s))
  expect_identical(readLines(sca_file(s)), before)
  # a series' list as it is: nothing to take away
  expect_identical(reset_study_codelist(s$planner, "SEX"), s$planner)
  expect_error(reset_study_codelist(s$planner, "NOPE"), "no code list NOPE")
})

test_that("1-7-1: a value a report picks by name is not taken away; the reports are named", {
  s <- sca_sample()
  f <- file.path(s$path, "spec", "outputs", "T-14-1-4.yml")
  x <- readLines(f)
  i <- grep("^  SEX:", x)
  # (the report's own list of SEX, five lines, made a reference to the study's)
  writeLines(append(x[-(i:(i + 4))], "  SEX: {list: SEX, codes: [M, F]}", after = i - 1), f)
  p <- suppressMessages(open_study(s$meta$study_id))$planner
  expect_match(sca_row(p, "SEX")$used_by, "T-14-1-4", fixed = TRUE)
  expect_error(set_study_codelist(p, "SEX", data.frame(value = "F", label = "Female")),
               "The value M of the code list SEX is used by T-14-1-4")
  # (a new label is taken: the report's rows have it)
  p <- set_study_codelist(p, "SEX", data.frame(value = c("F", "M"), label = c("Women", "Men")))
  cl <- sheet_rows(p, "codelists", "T-14-1-4")
  expect_identical(cl$label[cl$variable == "SEX"], c("Men", "Women"))
})

test_that("1-7-1-2: a report whose template takes the study's list follows the change", {
  s <- sca_sample()
  s$planner <- .spec_set_output(s$planner, "T-14-1-3", tflspec::tfl_output("T-14-1-3", "table",
    label = "Demographics", template = list(name = "tflspec_v1/t_dm_baseline",
      args = list(population = "SAF", by = "TRT01A", continuous = "AGE", categorical = c("SEX", "RACE")))))
  s <- suppressMessages(save_study(s))
  expect_match(sca_row(s$planner, "SEX")$used_by, "T-14-1-3", fixed = TRUE)
  expect_match(sca_row(s$planner, "RACE")$used_by, "T-14-1-3", fixed = TRUE)
  s$planner <- set_study_codelist(s$planner, "SEX", data.frame(value = c("M", "F"), label = c("Men", "Women")))
  s <- suppressMessages(save_study(s))
  o <- suppressMessages(open_study(s$meta$study_id))
  expect_identical(o$spec$status, "same")
  expect_identical(as.list(s$planner$sheets), as.list(o$planner$sheets))
})

test_that("1-7-1-1: used_by names a report that takes the list by its variable's name", {
  s <- sca_sample()
  # (without the define's lists, which would go before the study's)
  d <- file.path(s$path, "spec", "defaults.yml")
  y <- readLines(d)
  writeLines(y[seq_len(grep("^adam_meta:", y) - 1L)], d)
  s$planner <- suppressMessages(open_study(s$meta$study_id))$planner
  f <- file.path(s$path, "spec", "outputs", "T-14-1-4.yml")
  x <- readLines(f)
  i <- grep("^  SEX:", x)
  # (with its own list of SEX, five lines, the report does not use the study's)
  expect_false(grepl("T-14-1-4", sca_row(s$planner, "SEX")$used_by))
  writeLines(x[-(i:(i + 4))], f)
  p <- suppressMessages(open_study(s$meta$study_id))$planner
  expect_match(sca_row(p, "SEX")$used_by, "T-14-1-4", fixed = TRUE)
})
