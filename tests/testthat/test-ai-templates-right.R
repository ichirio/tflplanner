# The AI's check finds nothing wrong in a right report of a bundled template:
# it reads a resolved report as tfl_check_spec() does (tflspec#1324).

# a study with the packages' sample datasets and code lists, its copy of
# the bundled series, and the AI's context on it
right_study <- function(env = parent.frame()) {
  testthat::skip_if_not_installed("haven")
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  for (x in c("adsl", "adae", "adlb", "adtte", "adrs")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(d, "adam", paste0(x, ".xpt")))
  }
  tfl_ai_study_init(d, adam = "adam", study_id = "XYZ-ONC-01")
  place_init_series(d)
  f <- tflspec::.study_path("defaults", d)
  y <- if (file.exists(f)) yaml::read_yaml(f) else list()
  y$codelists$SEX <- list(list(value = "F", label = "Female"), list(value = "M", label = "Male"))
  # (codes alone, no labels: the column keeps its codes)
  y$codelists$RACE <- as.list(unique(as.character(tflspec::adsl$RACE)))
  yaml::write_yaml(y, f)
  d
}

# the problems the AI's check finds in reports (`outs`, as an answer gives them)
right_check <- function(outs, d) {
  ctx <- tfl_ai_context("table", datasets = tfl_ai_adam_summary(file.path(d, "adam")), study_dir = d)
  p <- .ai_check_table(list(outputs = outs), ctx)
  p[p$severity %in% "error", , drop = FALSE]
}

right_args <- list(
  t_dm_baseline = list(population = "SAF", by = "TRT01A", continuous = "AGE", categorical = c("SEX", "RACE")),
  t_summary = list(population = "SAF", by = "TRT01A", continuous = "AGE"),
  t_event = list(population = "SAF", by = "TRT01A"),
  t_hierarchy = list(population = "SAF", by = "TRT01A"),
  t_ae_sev_soc_pt = list(population = "SAF"),
  t_ae_overview = list(population = "SAF"),
  t_ae_soc_pt = list(population = "SAF"),
  t_ae_ser_soc_pt = list(population = "SAF"),
  t_ae_related_soc_pt = list(population = "SAF"),
  t_ae_disc_soc_pt = list(population = "SAF"),
  t_lab_by_visit = list(population = "SAF", param = "ALT"),
  # (this study has no ADVS: its lab data stand in)
  t_vs_by_visit = list(population = "SAF", from = "ADLB", param = "ALT"),
  t_by_visit = list(population = "SAF", by = "TRT01A", from = "ADLB", param = "ALT"),
  t_shift = list(population = "SAF", by = "TRT01A"),
  t_lab_shift_grade = list(population = "SAF", by = "TRT01A", param = "ALT", direction = "high"),
  t_lab_shift = list(population = "SAF", by = "TRT01A", param = "ALT"),
  t_disposition = list(population = "SAF", by = "TRT01P"),
  t_listing_summary = list(population = "SAF", by = "TRT01A", from = "ADLB", across = "PARAMCD"),
  t_pk_conc = list(population = "SAF", by = "TRT01A", from = "ADLB", across = "AVISIT"),
  t_response = list(population = "ITT", by = "TRT01P", param = "BOR"),
  t_survival = list(population = "SAF", by = "TRT01A", param = "PFS"),
  l_records = list(population = "SAF", from = "ADAE",
                   columns = list(list(vars = "USUBJID", label = "Subject"), list(vars = "AEDECOD", label = "Term"))))

test_that("a right report of every bundled table and listing template is no error of the AI's check", {
  skip_on_cran()
  d <- right_study()
  st <- tflspec::tfl_read_study_spec(d)
  # (every layout of the series is here: a new one joins the list)
  tpl <- sub("[.]yml$", "", list.files(file.path(tflspec::tfl_series_dir("tflspec_v1"), "templates"), "^[tl]_"))
  expect_setequal(names(right_args), tpl)
  found <- character()
  for (nm in tpl) for (form in c("minimal", "full")) {
    o <- tflspec::tfl_output("T-1", if (nm == "l_records") "listing" else "table", label = nm,
                             template = list(name = paste0("tflspec_v1/", nm), args = right_args[[nm]]))
    o <- tflspec::tfl_report_params(tflspec::tfl_report_params(o, st, "full", sample = TRUE), st, form)
    p <- right_check(list(`T-1` = o), d)
    found <- c(found, sprintf("%s (%s): %s: %s", nm, form, p$where, p$problem))
  }
  expect_identical(found, character())
})

test_that("a code list the study has not got is an error of the AI's check", {
  d <- right_study()
  o <- tflspec::tfl_output("T-1", "table", label = "x", template = list(name = "tflspec_v1/t_dm_baseline",
    args = c(right_args$t_dm_baseline, list(value_labels = list(SEX = tflspec::tfl_r("study$codelists$GENDER"))))))
  p <- right_check(list(`T-1` = o), d)
  expect_match(p$problem, "study$codelists$GENDER` names", fixed = TRUE, all = FALSE)
})

test_that("the variables a data row joins are its variables, by the names they have in it", {
  expect_identical(.ai_joined_names(list(data = "adrs_sub", vars = list("AVALC"))), "AVALC")
  expect_identical(.ai_joined_names("join(adrs_sub, RESP = AVALC, ADT)"), c("RESP", "ADT"))
  expect_identical(.ai_joined_names(list(list(data = "a", vars = list(X = "Y")), list(data = "b", vars = "Z"))), c("X", "Z"))
  expect_identical(.ai_joined_names(NULL), character())
})
