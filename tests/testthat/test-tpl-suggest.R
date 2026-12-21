# Suggested values for a template's required variable-set arguments, from the
# data (inst/extdata/tpl_suggest.yml, R/tpl_suggest.R).  Fictional data:
# Example Pharma's study.

example_adsl <- function() {
  data.frame(USUBJID = paste0("EX-", 1:4), AGE = c(40, 52, 61, 33),
             SEX = c("F", "M", "F", "M"), RACE = c("WHITE", "ASIAN", "WHITE", "BLACK"),
             WEIGHTBL = c(60, 80, 72, 90), AGEGR1 = c("<65", "<65", "<65", "<65"),
             stringsAsFactors = FALSE)
}

test_that(".tpl_suggest keeps the candidates the data has, in candidate order", {
  cols <- c("RACE", "SEX", "AGE", "WEIGHTBL", "OTHER")
  expect_identical(.tpl_suggest("tflspec_v1/t_summary", "continuous", cols), c("AGE", "WEIGHTBL"))
  expect_identical(.tpl_suggest("tflspec_v1/t_summary", "categorical", cols), c("SEX", "RACE"))
  expect_identical(.tpl_suggest("tflspec_v1/t_dm_baseline", "categorical", cols, list = "stf"), c("SEX", "RACE"))
  expect_identical(.tpl_suggest("tflspec_v1/t_dm_baseline", "continuous", c("BMIBL", "AGE"), list = "stf"), "AGE")
  expect_identical(.tpl_suggest("tflspec_v1/t_hierarchy", "hierarchy", c("AEDECOD", "AEBODSYS"), dataset = "ADAE"),
               c("AEBODSYS", "AEDECOD"))
  expect_identical(.tpl_suggest("tflspec_v1/f_forest_hr", "subgroup_vars", c("RACE", "SEX")), c("SEX", "RACE"))
  # (the table names the series' templates only: there are no others, tflspec#1340)
  expect_true(all(grepl("^[^/]+/[^/]+$", names(.tpl_suggest_table()))))
})

test_that(".tpl_suggest: a single-value argument gets the first present; none or unknown is character()", {
  tab <- list(`s1/t` = list(single = list("term"), term = list(max = list("AEDECOD", "AETERM"))))
  testthat::local_mocked_bindings(.tpl_suggest_table = function() tab)
  expect_identical(.tpl_suggest("s1/t", "term", c("AETERM", "AEDECOD")), "AEDECOD")
  expect_identical(.tpl_suggest("s1/t", "term", "X"), character())
  expect_identical(.tpl_suggest("no_such_template", "continuous", "AGE"), character())
  expect_identical(.tpl_suggest("s1/t", "no_such_arg", "AGE"), character())
  expect_identical(.tpl_suggest("s1/t", "term", "AEDECOD", list = "nope"), character())
})

test_that(".tpl_suggest_for takes the dataset's columns as the dialog does", {
  data <- list(ADSL = example_adsl(), ADAE = data.frame(AEDECOD = "x", AEBODSYS = "y"))
  expect_identical(.tpl_suggest_for("tflspec_v1/t_summary", "continuous", data, list(from = "ADSL"),
                                    .tpl_params("tflspec_v1/t_summary")), c("AGE", "WEIGHTBL"))
  expect_identical(.tpl_suggest_for("tflspec_v1/t_hierarchy", "hierarchy", data, list(from = "ADAE"),
                                    .tpl_params("tflspec_v1/t_hierarchy")), c("AEBODSYS", "AEDECOD"))
  expect_identical(.tpl_suggest_for("tflspec_v1/f_km", "arm", data), character())
})

test_that("by: the column variable is the study's treatment setting, else nothing; the list name is one constant", {
  st <- list(study = list(settings = list(treatment = "TRT01A")))
  expect_identical(.tpl_suggest("tflspec_v1/f_km", "by", "AGE", study = st), "TRT01A")
  expect_identical(.tpl_suggest("tflspec_v1/t_summary", "by", "AGE", study = st), "TRT01A")
  # (a figure's `group` is a group argument too: the same suggestion)
  expect_identical(.tpl_suggest("tflspec_v1/f_forest_hr", "group", "AGE", study = st), "TRT01A")
  expect_identical(.tpl_suggest("tflspec_v1/t_summary", "by", "AGE"), character())
  expect_identical(.tpl_suggest("tflspec_v1/t_summary", "by", "AGE", study = list(study = list(settings = list()))), character())
  expect_identical(.tpl_suggest_list, "max")
})

test_that("t_hierarchy: the candidates are those of the dataset the field reads (by_data)", {
  data <- list(ADAE = data.frame(AEDECOD = "x", AEBODSYS = "y"),
               ADCM = data.frame(CMDECOD = "x", CMCLAS = "y"),
               ADLB = data.frame(AEDECOD = "x", CMDECOD = "z"))
  prm <- .tpl_params("tflspec_v1/t_hierarchy")
  nm <- "tflspec_v1/t_hierarchy"
  expect_identical(.tpl_suggest_for(nm, "hierarchy", data, list(from = "ADAE"), prm), c("AEBODSYS", "AEDECOD"))
  expect_identical(.tpl_suggest_for(nm, "hierarchy", data, list(from = "ADCM"), prm),
                   c("CMCLAS", "CMDECOD"))
  expect_identical(.tpl_suggest_for(nm, "hierarchy", data, list(from = "ADLB"), prm), character())
  expect_identical(.tpl_suggest(nm, "hierarchy", c("AEBODSYS", "CMCLAS"), dataset = "adcm"), "CMCLAS")
})

# ---- the proposal of a newly required argument: population and param -------
# (tflspec: `population` of t_summary, f_km, f_km_fn and `param` of
# f_km, f_forest_hr have no default; the planner proposes a value per report)

sug_planner <- function(...) {
  list(ard = list(populations = data.frame(
    population_id = c("SAF", "FAS"), dataset = "ADSL",
    where = c("SAFFL == \"Y\"", "FASFL == \"Y\""), stringsAsFactors = FALSE)))
}

test_that("a report's purpose gives its analysis set: safety, efficacy, or none", {
  x <- sug_planner()
  # words of the report first
  expect_identical(.tpl_suggest_population(x, "tflspec_v1/t_summary", "Adverse events by SOC"), "SAF")
  expect_identical(.tpl_suggest_population(x, "tflspec_v1/t_summary", "Overall survival, efficacy"), "FAS")
  # the template next: a Kaplan-Meier or forest report is efficacy's
  expect_identical(.tpl_suggest_population(x, "tflspec_v1/f_km", "Kaplan-Meier plot"), "FAS")
  expect_identical(.tpl_suggest_population(x, "tflspec_v1/f_forest_hr", ""), "FAS")
  # a safety Kaplan-Meier (time to adverse event) is safety's
  expect_identical(.tpl_suggest_population(x, "tflspec_v1/f_km", "Time to first adverse event"), "SAF")
  # unclear: empty, with a note
  u <- .tpl_suggest_population(x, "tflspec_v1/t_summary", "Summary table")
  expect_identical(as.character(u), character())
  expect_match(attr(u, "note"), "does not say")
  # a study with no efficacy set: empty, with a note
  x$ard$populations <- x$ard$populations[1L, ]
  e <- .tpl_suggest_population(x, "tflspec_v1/f_km", "")
  expect_identical(as.character(e), character())
  expect_match(attr(e, "note"), "no analysis set registered")
})

test_that("the efficacy set is the first of FAS, ITT, EFF the study has", {
  x <- list(ard = list(populations = data.frame(
    population_id = c("SAF", "ITT"), where = c("SAFFL == \"Y\"", "ITTFL == \"Y\""), stringsAsFactors = FALSE)))
  expect_identical(.tpl_purpose_set(x, "efficacy"), "ITT")
  expect_identical(.tpl_purpose_set(x, "safety"), "SAF")
})

test_that("the dataset a template reads: its first dataset pick (choices study_data), by its def", {
  prm <- .tpl_params("tflspec_v1/f_km")
  expect_identical(.tpl_dataset_args(prm), c("from", "subject_from"))
  # ... the report's value, else its default
  expect_identical(.tpl_source_dataset(list(), prm), "ADTTE")
  expect_identical(.tpl_source_dataset(list(from = "ADTTEX"), prm), "ADTTEX")
  expect_null(.tpl_source_dataset(list(), .tpl_params("tflspec_v1/t_by_visit")))
  # (the name says nothing: a pick of the study's datasets of any name is one,
  # a param named `data` that is no such pick is none)
  mine <- list(src = list(name = "src", sources = "study_data", default = "ADAE"),
               data = list(name = "data", sources = NULL, default = "ADSL"))
  expect_identical(.tpl_dataset_args(mine), "src")
  expect_identical(.tpl_source_dataset(list(), mine), "ADAE")
  expect_identical(.tpl_dataset_args(list()), character())
})

test_that("a template's data stage, by its defs: its dataset pick and its pick of a variable's values", {
  expect_identical(.tpl_data_stage_args(.tpl_params("tflspec_v1/f_km")),
                   c(dataset = "from", param = "param"))
  expect_identical(.tpl_data_stage_args(.tpl_params("tflspec_v1/t_summary")),
                   c(dataset = "from", param = NA_character_))
})
