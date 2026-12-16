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
  expect_identical(.tpl_suggest("demog", "continuous", cols), c("AGE", "WEIGHTBL"))
  expect_identical(.tpl_suggest("demog", "categorical", cols), c("SEX", "RACE"))
  expect_identical(.tpl_suggest("stf_t02_demog", "categorical", cols, list = "stf"), c("SEX", "RACE"))
  expect_identical(.tpl_suggest("stf_t02_demog", "continuous", c("BMIBL", "AGE"), list = "stf"), "AGE")
  expect_identical(.tpl_suggest("hierarchical", "hierarchy", c("AEDECOD", "AEBODSYS"), dataset = "ADAE"),
               c("AEBODSYS", "AEDECOD"))
  expect_identical(.tpl_suggest("forest_hr", "subgroups", c("RACE", "SEX")), c("SEX", "RACE"))
  expect_identical(.tpl_suggest("ae_eair", "hierarchy", c("AEDECOD", "AEBODSYS")), c("AEBODSYS", "AEDECOD"))
})

test_that(".tpl_suggest: a single-value argument gets the first present; none or unknown is character()", {
  expect_identical(.tpl_suggest("ae_pt_freq", "term", c("AEBODSYS", "AEDECOD")), "AEDECOD")
  expect_identical(.tpl_suggest("ae_pt_freq", "term", "X"), character())
  expect_identical(.tpl_suggest("demog", "continuous", "X"), character())
  expect_identical(.tpl_suggest("no_such_template", "continuous", "AGE"), character())
  expect_identical(.tpl_suggest("demog", "no_such_arg", "AGE"), character())
  expect_identical(.tpl_suggest("demog", "continuous", "AGE", list = "nope"), character())
})

test_that(".tpl_suggest_for takes the dataset's columns as the dialog does", {
  data <- list(ADSL = example_adsl(), ADAE = data.frame(AEDECOD = "x", AEBODSYS = "y"))
  expect_identical(.tpl_suggest_for("demog", "continuous", data, list(data = "ADSL"),
                                    .tpl_params("demog")), c("AGE", "WEIGHTBL"))
  expect_identical(.tpl_suggest_for("hierarchical", "hierarchy", data, list(data = "ADAE"),
                                    .tpl_params("hierarchical")), c("AEBODSYS", "AEDECOD"))
  expect_identical(.tpl_suggest_for("km", "arm", data), character())
})

test_that("by: the column variable is the study's treatment setting, else nothing; the list name is one constant", {
  st <- list(study = list(settings = list(treatment = "TRT01A")))
  expect_identical(.tpl_suggest("km", "by", "AGE", study = st), "TRT01A")
  expect_identical(.tpl_suggest("demog", "by", "AGE", study = st), "TRT01A")
  # (a figure's `group` is a group argument too: the same suggestion)
  expect_identical(.tpl_suggest("forest_hr", "group", "AGE", study = st), "TRT01A")
  expect_identical(.tpl_suggest("demog", "by", "AGE"), character())
  expect_identical(.tpl_suggest("demog", "by", "AGE", study = list(study = list(settings = list()))), character())
  expect_identical(.tpl_suggest_list, "max")
})

test_that("hierarchical: the candidates are those of the dataset the field reads (by_data)", {
  data <- list(ADAE = data.frame(AEDECOD = "x", AEBODSYS = "y"),
               ADCM = data.frame(CMDECOD = "x", CMCLAS = "y"),
               ADLB = data.frame(AEDECOD = "x", CMDECOD = "z"))
  prm <- .tpl_params("hierarchical")
  expect_identical(.tpl_suggest_for("hierarchical", "hierarchy", data, list(), prm), c("AEBODSYS", "AEDECOD"))
  expect_identical(.tpl_suggest_for("hierarchical", "hierarchy", data, list(data = "ADCM"), prm),
                   c("CMCLAS", "CMDECOD"))
  expect_identical(.tpl_suggest_for("hierarchical", "hierarchy", data, list(data = "ADLB"), prm), character())
  expect_identical(.tpl_suggest("hierarchical", "hierarchy", c("AEBODSYS", "CMCLAS"), dataset = "adcm"), "CMCLAS")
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

test_that("param is proposed from the data's PARAMCD values", {
  adtte <- data.frame(PARAMCD = c("OS", "PFS", "OS", NA, ""), stringsAsFactors = FALSE)
  expect_identical(.tpl_suggest_param(list(ADTTE = adtte)), c("OS", "PFS"))
  expect_identical(.tpl_suggest_param(list(ADTTE = data.frame(PARAMCD = "OS"))), "OS")
  expect_identical(.tpl_suggest_param(list(ADSL = example_adsl())), character())
  # ... of the dataset the template reads: the report's `from`, else its default
  prm <- .tpl_params("tflspec_v1/f_km")
  expect_identical(.tpl_source_dataset(list(), prm), "ADTTE")
  expect_identical(.tpl_source_dataset(list(from = "ADTTEX"), prm), "ADTTEX")
  expect_null(.tpl_source_dataset(list(), .tpl_params("tflspec_v1/t_by_visit")))
  expect_identical(.tpl_suggest_param(list(ADTTE = adtte), NULL), character())
})
