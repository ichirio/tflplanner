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
  expect_identical(made_by(cl2 <- .study_codelists(p2)), 1L)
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

# An opening asks for the reports one at a time (each report's program): with
# nothing kept of the study, the first ask makes them all, from one read
test_that("at an opening the reports' code lists are read once, however the reports are asked for", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  p <- s$planner
  ids <- names(.spec_now(p)$outputs)
  calls <- new.env()
  real <- getFromNamespace(".report_codelists", "tflspec")
  testthat::local_mocked_bindings(.report_codelists = function(...) {
    calls$n <- c(calls$n, 1L)
    real(...)
  }, .package = "tflspec")
  # (and the ARD definition read once at most, not one report's part an ask)
  ard <- .ard_spec
  reads <- new.env()
  testthat::local_mocked_bindings(.ard_spec = function(...) {
    reads$n <- c(reads$n, 1L)
    ard(...)
  })
  .cl_memo$reports <- list()
  made <- made_by(each <- lapply(ids, function(id) .study_codelists(p, id)))
  expect_lte(length(reads$n), 1L)
  expect_identical(length(calls$n), 1L)
  expect_identical(made, length(ids))
  # asked again: nothing read
  calls$n <- NULL
  expect_identical(made_by(for (id in ids) .study_codelists(p, id)), 0L)
  expect_identical(length(calls$n), 0L)
  # the rows of one report are those it has alone
  expect_identical(each[[1L]], .study_codelists(p, ids[[1L]]))
  expect_true(all(each[[1L]]$output_id == ids[[1L]]))
  # an opening of the study: one call at most
  .cl_memo$reports <- list()
  suppressMessages(open_study(s$meta$study_id))
  expect_lte(length(calls$n), 1L)
})
