test_that("a model's formula is written from columns", {
  expect_identical(.fb_formula("AVAL", c("TRTA", "BASE")), "AVAL ~ TRTA + BASE")
  expect_identical(.fb_formula("AVAL", c("TRTA", "SEX"), interaction = TRUE),
                   "AVAL ~ TRTA + SEX + TRTA:SEX")
  # the response is not a term of itself; nothing to write without both
  expect_identical(.fb_formula("AVAL", c("AVAL", "TRTA")), "AVAL ~ TRTA")
  expect_null(.fb_formula("", "TRTA"))
  expect_null(.fb_formula("AVAL", character()))
})

test_that("the data choices say how many subjects (and records) each reads", {
  local_home()
  s <- new_study("CN")
  dir.create(file.path(s$path, "data/adam"), recursive = TRUE, showWarnings = FALSE)
  saveRDS(cards::ADSL, file.path(s$path, "data/adam/adsl.rds"))
  saveRDS(cards::ADAE, file.path(s$path, "data/adam/adae.rds"))
  s$planner$ard$datasets <- .normalize_ard_sheet(data.frame(
    dataset = c("ADSL", "ADAE"), level = "adam",
    path = c("data/adam/adsl.rds", "data/adam/adae.rds")), "datasets")
  s$planner$ard$populations <- .normalize_ard_sheet(data.frame(
    population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\""), "populations")
  n <- .an_data_counts(s)
  saf <- sum(cards::ADSL$SAFFL == "Y")
  expect_identical(n[["|SAF"]], sprintf("%d subjects", saf))
  ae <- cards::ADAE[cards::ADAE$USUBJID %in% cards::ADSL$USUBJID[cards::ADSL$SAFFL == "Y"], ]
  expect_identical(n[["ADAE|SAF"]], sprintf("%d records, %d subjects", nrow(ae),
                                            length(unique(ae$USUBJID))))
  ch <- .an_data_choices(c("ADSL", "ADAE"), s$planner$ard$populations,
                         words = list(with = "%s x %s (%s)", alone = "%s (%s)", none = "-",
                                      count = "%s: %s"), counts = n)
  expect_true(any(grepl(sprintf("adsl_sub: %d subjects", saf), names(ch), fixed = TRUE)))
  s$planner <- add_output(s$planner, "T1", type = "table")
  s$planner <- set_ard_rows(s$planner, "analyses", "T1", data.frame(
    analysis_id = "A1", method = "continuous", population_id = "SAF", variables = "AGE"))
  save_study(s)
  shiny::testServer(server_for("CN"), {
    session$setInputs(nav = "make", step = "ard", target = "T1")
    session$setInputs(ard_ol_pick = "A1")
    expect_match(output$ard_stat_ui$html, sprintf("adsl_sub: %d subjects", saf), fixed = TRUE)
  })
})

test_that("a regression's form: its fitting function chosen, its formula written from columns", {
  local_home()
  s <- new_study("RG")
  dir.create(file.path(s$path, "data/adam"), recursive = TRUE, showWarnings = FALSE)
  saveRDS(cards::ADSL, file.path(s$path, "data/adam/adsl.rds"))
  s$planner$ard$datasets <- .normalize_ard_sheet(data.frame(
    dataset = "ADSL", level = "adam", path = "data/adam/adsl.rds"), "datasets")
  s$planner <- add_output(s$planner, "T1", type = "table")
  s$planner <- set_ard_rows(s$planner, "analyses", "T1", data.frame(
    analysis_id = "M1", method = "cardx::ard_regression", dataset = "ADSL",
    by = "ARM", args = "formula = AGE ~ ARM, method = \"lm\""))
  save_study(s)
  shiny::testServer(server_for("RG"), {
    session$setInputs(nav = "make", step = "ard", target = "T1")
    session$setInputs(ard_ol_pick = "M1")
    h <- output$ard_an_args$html
    expect_match(h, "Write the formula", fixed = TRUE)
    expect_match(h, "survival::coxph", fixed = TRUE)
  })
})

test_that("the analysis step opened counts no data, with 8 reports or 37; the first analysis form counts it once", {
  skip_on_cran()
  # (the finished sample study: the tests' own has 19 reports)
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  ids <- s$planner$outputs$output_id
  expect_length(ids, 37L)
  s8 <- s
  s8$planner <- Reduce(remove_output, ids[-(1:8)], s$planner)
  made <- .an_data_counts
  n <- made(s)
  # (each analysis set's subjects, each dataset's: the denominator's list has them all)
  n <- n[grepl("^[|]|[|]$", names(n))]
  expect_gt(length(n), 2L)
  counted <- 0L
  local_mocked_bindings(.an_data_counts = function(...) {
    counted <<- counted + 1L
    made(...)
  })
  for (x in list(s8, s)) {
    counted <- 0L
    suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, x), {
      session$setInputs(nav = "make", step = "data", target = "14.1.1")
      session$setInputs(step = "ard")
      expect_identical(counted, 0L)
      form <- function() paste(c(output$ard_stat_ui$html, output$ard_an_vars$html), collapse = "")
      session$setInputs(ard_ol_pick = "BIGN")
      expect_identical(counted, 1L)
      for (k in n) expect_match(form(), k, fixed = TRUE)
      session$setInputs(ard_ol_pick = "SETS")
      expect_identical(counted, 1L)
      expect_match(form(), n[["|SAF"]], fixed = TRUE)
    }))
  }
})
