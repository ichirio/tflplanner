# The reports' code lists are kept report by report with what they are made
# from: a report's rows are made again only when that changed, and are the rows
# made with nothing kept.

# the rows as an ask with nothing kept makes them
afresh <- function(p) {
  kept <- .cl_memo$reports
  on.exit(.cl_memo$reports <- kept)
  .cl_memo$reports <- list()
  .study_codelists(p)
}
made_by <- function(expr) {
  n <- .cl_memo$made
  force(expr)
  .cl_memo$made - n
}

test_that("a report's code lists are made once, and again only for what changed", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  p <- s$planner
  ids <- names(.spec_now(p)$outputs)
  .cl_memo$reports <- list()
  expect_identical(made_by(cl <- .study_codelists(p)), length(ids))
  expect_identical(made_by(.study_codelists(p)), 0L)
  # one report's rows asked: that report's, out of what is kept
  expect_identical(made_by(one <- .study_codelists(p, "14.1.1")), 0L)
  expect_identical(unique(one$output_id), "14.1.1")

  # one report edited: that report alone
  o <- .spec_output(p, "14.1.3")
  o$tokens$NOTE <- "a"
  p2 <- .spec_set_output(p, "14.1.3", o)
  # its code lists made once, and no report resolved for them: the columns of
  # its header were noted when the edit filled its template in
  resolves <- 0L
  real <- tflspec::tfl_resolve_output
  testthat::local_mocked_bindings(tfl_resolve_output = function(...) {
    resolves <<- resolves + 1L
    real(...)
  }, .package = "tflspec")
  expect_identical(made_by(cl2 <- .study_codelists(p2)), 1L)
  expect_identical(resolves, 0L)
  expect_identical(cl2, afresh(p2))

  # a study list edited: the reports that name it or take it by a variable
  # they read
  v <- study_codelist(p2, "TRT01P")
  p3 <- set_study_codelist(p2, "TRT01P", data.frame(value = rev(v$value), label = rev(v$label)))
  uses <- unique(cl2$output_id[cl2$variable %in% "TRT01P" & (!is.na(cl2$open) | cl2$list %in% "TRT01P")])
  expect_true(length(uses) > 0L && length(uses) < length(ids))
  n <- made_by(cl3 <- .study_codelists(p3))
  expect_identical(n, length(uses))
  expect_identical(cl3, afresh(p3))
  expect_false(identical(cl3, cl2))
})
