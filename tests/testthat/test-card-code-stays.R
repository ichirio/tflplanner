# R code a user writes in a card stays code: an object of that name in the
# user's R session (the app is started from it) does not turn it into its
# value when the card is read back or the R dialog is applied.

test_that("spec: tflspec 1-17-6 (SR1477) a card's field of R code and the R dialog keep the code, whatever the user's session holds", {
  skip_on_cran()
  assign("x", "mine", envir = globalenv())
  assign("n", 5L, envir = globalenv())
  on.exit(rm(list = c("x", "n"), envir = globalenv()), add = TRUE)
  defs <- spec_card_defs("plan_titles")
  it <- list(fn = "plan_titles", args = list(titles = tflspec::tfl_r("toupper(x)")))
  it$own_args <- it$args
  h <- as.character(htmltools::doRenderTags(spec_card(
    "c", "plan_titles", it, ctx = list(choices = c("AGE")), defs = defs,
    only = unique(c("titles", defs$visible)))))
  got <- spec_card_args(spec_card_read(sent_inputs(h), "c", "plan_titles", defs = defs),
                        it, "plan_titles", defs = defs)$titles
  expect_s3_class(got, "tfl_r")
  expect_identical(as.character(unclass(got)), "toupper(x)")
  # (the R dialog: any function, named arguments too)
  a <- args_from_r("plan_paginate_rows", "max_rows = n * 2")
  expect_s3_class(a$max_rows, "tfl_r")
  expect_identical(as.character(unclass(a$max_rows)), "n * 2")
  b <- args_from_r("plan_titles", "paste(\"T\", n)")
  expect_identical(as.character(unclass(b$titles)), "paste(\"T\", n)")
  # (a constant is still its value)
  expect_identical(args_from_r("plan_titles", "c(\"a\", \"b\")")$titles, c("a", "b"))
})

test_that("spec: tflspec 1-17-6 (SR1477) a population's condition is read on the data's columns, not on the user's session", {
  skip_on_cran()
  local_home()
  s <- new_study("CS")
  dir.create(file.path(s$path, "data/adam"), recursive = TRUE, showWarnings = FALSE)
  saveRDS(cards::ADSL, file.path(s$path, "data/adam/adsl.rds"))
  s$planner$ard$datasets <- .normalize_ard_sheet(data.frame(
    dataset = "ADSL", level = "adam", path = "data/adam/adsl.rds"), "datasets")
  s$planner$ard$populations <- .normalize_ard_sheet(data.frame(
    population_id = c("SAF", "BIG"), dataset = "ADSL",
    where = c("SAFFL == \"Y\"", "AGE > cutoff")), "populations")
  assign("cutoff", 0, envir = globalenv())
  on.exit(rm("cutoff", envir = globalenv()), add = TRUE)
  n <- .an_data_counts(s)
  expect_identical(n[["|SAF"]], sprintf("%d subjects", sum(cards::ADSL$SAFFL == "Y")))
  # (`cutoff` is no column: the condition is not run with the user's value)
  expect_false("|BIG" %in% names(n))
})
