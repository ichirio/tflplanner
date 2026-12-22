# The report's data rows and the card's data fields (#483)

test_that("f_km shows its data stage and its look: none of its parameters is hidden", {
  prm <- .tpl_params("tflspec_v1/f_km")
  shown <- names(.tpl_shown(prm))
  expect_true(all(c("population", "from", "param", "where") %in% shown))
  expect_true(all(c("by", "time", "censor", "time_unit") %in% shown))
})

test_that("the study's treatment is the `by`'s suggestion, not its value, and ADSL's flags no population says are found (to be told, #868)", {
  study <- list(study = list(settings = list(treatment = "TRT01P")))
  prm <- .tpl_params("tflspec_v1/f_km")
  # (`by` is required with no default and no study source: the study's
  # treatment is the planner's suggestion, written only when picked --
  # PRINCIPLES 1.14-1.16; empty, it is missing, study or not)
  expect_null(.tpl_study_value(study, prm$by))
  expect_identical(.tpl_suggest("tflspec_v1/f_km", "by", "TRT01P", study = study), "TRT01P")
  expect_true("by" %in% .tpl_missing("tflspec_v1/f_km", list()))
  expect_true("by" %in% .tpl_missing("tflspec_v1/f_km", list(), study))
  adsl <- data.frame(SAFFL = c("Y", "N"), ITTFL = c("Y", "Y"), EFFFL = c("N", ""),
                     TRTFL = c("A", "B"), AGE = 1:2)
  pops <- data.frame(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\"")
  expect_identical(.tpl_flags_undefined(adsl, pops), c("ITTFL", "EFFFL"))
  expect_identical(.tpl_flags_undefined(NULL), character())
})

test_that("f_km's analysis set is its argument of role population, read as any field (canon 12-21)", {
  prm <- .tpl_params("tflspec_v1/f_km")
  expect_identical(.tpl_role_arg(prm), "population")
  # (an argument as any other: the setter, .write_report_population(),
  # writes the report's set from it, the same value -- review H5)
  a <- .tpl_dialog_args(prm, list(population = "SAF", param = "PFS", by = "TRT01A"))
  expect_null(attr(a, "missing"))
  expect_identical(a$population, "SAF")
  expect_null(attr(a, "population"))
  # (f_km requires it: empty, no Create)
  b <- .tpl_dialog_args(prm, list(population = "", param = "PFS", by = "TRT01A"))
  expect_identical(attr(b, "missing"), "population")
})

test_that("a template with no argument of role population asks no set, and nothing fails (canon 12-21)", {
  local_test_series()
  prm <- .tpl_params("tflplanner_test/params")
  expect_null(.tpl_role_arg(prm))
  a <- .tpl_dialog_args(prm, list(by = "TRT01A"))
  expect_null(attr(a, "missing"))
  expect_identical(a$by, "TRT01A")
  # (its report has no set to write: its file as it is)
  o <- list(kind = "table", template = list(name = "tflplanner_test/params", by = "TRT01A"))
  expect_true(.o_tpl_no_set(o))
  expect_null(.o_set_arg(o))
  expect_false(.o_takes_set_arg(o))
  expect_identical(.o_arg_population(o), NA_character_)
  # (a parameter of its own named population, with no role, is one argument
  # like any other: no set either)
  named <- c(prm, list(population = list(name = "population", type = "pick", step = "data",
                                         def = list(type = "string", input = "pick", choices = "populations"))))
  expect_null(.tpl_role_arg(named))
})

test_that("a report's analysis set is read and set where its file has it: its rows, never common: (#868, A2-T)", {
  # (a report of data rows: the set on its subjects row, the writer's rule,
  # tflspec::tfl_set_report_set())
  o <- list(kind = "figure", data = list(list(id = "adsl_sub", from = "adsl", population = "SAF")))
  expect_identical(.o_population(o), "SAF")
  o2 <- .o_set_population(o, "ITT")
  expect_identical(o2$data[[1L]]$population, "ITT")
  expect_null(o2$common)
  expect_identical(.o_population(o2), "ITT")
  expect_null(.o_set_population(o, NA_character_)$data[[1L]]$population)
  # (no data row yet -- the same for every kind: the set on a subjects row
  # made for it, never `common:` -- A2-T)
  t1 <- .o_set_population(list(data = list(list(id = "adsl_sub", from = "ADSL"))), "SAF")
  expect_identical(t1$data[[1L]]$population, "SAF")
  expect_null(t1$common)
  expect_identical(.o_population(t1), "SAF")
  t0 <- .o_set_population(t1, "")
  expect_null(t0$common)
  expect_true(is.na(.o_population(t0)))
  expect_true(is.na(.o_population(list())))
  for (kind in c("figure", "table", "listing")) {
    f1 <- .o_set_population(list(id = "X-1", kind = kind, common = list(), data = NULL), "SAF")
    expect_identical(f1$data, list(list(id = "adsl_sub", from = "adsl", population = "SAF")))
    expect_null(f1$common)
    expect_identical(names(f1), c("id", "kind", "data"))
    expect_identical(.o_population(f1), "SAF")
  }
  # (set again: the one row, the one set)
  o4 <- .o_set_population(.o_set_population(list(id = "F-2", kind = "figure"), "SAF"), "SAF")
  expect_length(o4$data, 1L)
  expect_identical(.o_population(o4), "SAF")
  # (taking the set away: the row stays, no set on it)
  f0 <- .o_set_population(o4, NA_character_)
  expect_true(is.na(.o_population(f0)))
  expect_null(f0$common)
})

test_that("a template's `population` argument is the report's set where its file has it: no second value beside it (#868)", {
  # (a figure report on f_km: its set the template's argument)
  p <- list(spec = list(outputs = list(`F-1` = list(id = "F-1", kind = "figure",
                                                    template = list(name = "tflspec_v1/f_km")))))
  o <- .tpl_output(p, "F-1", list(population = "ITT", by = "TRT01A"))
  expect_null(o$data)
  expect_null(o$common$population)
  expect_identical(.o_population(o), "ITT")
  # (a series template's arguments: directly under `template:`)
  expect_identical(.tpl_args_of(o$template)$population, "ITT")
})

test_that("a report's analysis set changed on the card is its toc line's too", {
  study <- tflspec::tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
  study$toc <- list(outputs = list(list(id = "F-1", kind = "figure", population = "SAF"),
                                   list(id = "F-2", kind = "figure")))
  p <- list(spec = list(study = study, text = list()),
            outputs = data.frame(output_id = c("F-1", "F-2"), population = c("SAF", NA)))
  p2 <- .spec_set_toc_population(p, "F-1", "ITT")
  expect_identical(p2$spec$study$toc$outputs[[1L]]$population, "ITT")
  expect_identical(p2$outputs$population, c("ITT", NA))
  p3 <- .spec_set_toc_population(p2, "F-1", NA_character_)
  expect_null(p3$spec$study$toc$outputs[[1L]]$population)
  expect_true(any(grepl("F-1", unlist(p3$spec$text), fixed = TRUE)))
  expect_identical(.spec_set_toc_population(p, "F-9", "ITT"), p)
})

test_that("a new report's ID gets its type's prefix once", {
  expect_identical(.id_with_prefix("14.1.1", "table"), "T-14.1.1")
  expect_identical(.id_with_prefix(" t-14.1.1 ", "table"), "t-14.1.1")
  expect_identical(.id_with_prefix("1", "figure"), "F-1")
  expect_identical(.id_with_prefix("1", "listing"), "L-1")
  expect_identical(.id_with_prefix("", "table"), "")
  expect_identical(.id_with_prefix("X1", NULL), "X1")
})
