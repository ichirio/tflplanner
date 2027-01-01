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
  ids <- names(p$spec$outputs)
  .cl_memo$reports <- list()
  expect_identical(made_by(cl <- .study_codelists(p)), length(ids))
  expect_identical(made_by(.study_codelists(p)), 0L)
  # (a save asks eight times over: what the reports read is cut from the
  # definition once for the planner, and once more for another one)
  looked <- new.env()
  real <- .report_reads
  testthat::local_mocked_bindings(.report_reads = function(p, ids, outputs) {
    looked$n <- looked$n + length(ids)
    real(p, ids, outputs)
  })
  looks <- function(p, ...) {
    looked$n <- 0L
    .study_codelists(p, ...)
    looked$n
  }
  expect_identical(c(looks(p), looks(p, ids[1:3])), c(0L, 0L))
  o <- .spec_output(p, "14.1.1")
  o$tokens$NOTE <- "b"
  changed <- .spec_set_output(p, "14.1.1", o)
  expect_identical(c(looks(changed), looks(changed), looks(changed, ids[1:3])), c(length(ids), 0L, 0L))
  .study_codelists(p)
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
  # (a name of its own: the mock of .report_reads() above reads `real`)
  real_resolve <- tflspec::tfl_resolve_output
  testthat::local_mocked_bindings(tfl_resolve_output = function(...) {
    resolves <<- resolves + 1L
    real_resolve(...)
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

# An opening asks for the reports one at a time (each report's program): with
# nothing kept of the study, the first ask makes them all, from one read
test_that("at an opening the reports' code lists are read once, however the reports are asked for", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  p <- s$planner
  ids <- names(p$spec$outputs)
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
  # all out of date at once (a study list changed): one read again, not one a report
  v <- study_codelist(p, "TRT01P")
  p2 <- set_study_codelist(p, "TRT01P", data.frame(value = rev(v$value), label = rev(v$label)))
  calls$n <- reads$n <- NULL
  n <- made_by(for (id in ids) .study_codelists(p2, id))
  expect_true(n > 1L)
  expect_identical(length(calls$n), 1L)
  expect_lte(length(reads$n), 1L)
  # an opening of the study: one call at most
  .cl_memo$reports <- list()
  calls$n <- NULL
  suppressMessages(open_study(s$meta$study_id))
  expect_lte(length(calls$n), 1L)
})

# A definition tflspec does not read stops no one else's lists.  Three
# reports, one of which cannot be read: it is left out, and the answer for the
# study names it.  And the key an ARD sheet no longer takes (the study's
# `rounding`, test-ard-fresh.R): the lists are asked for all the same
test_that("a report whose definition is not read is left out by name, the others keep their lists", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  p <- s$planner
  three <- c("14.1.1", "14.1.2", "14.1.3")
  .cl_memo$reports <- list()
  was <- lapply(stats::setNames(nm = three), function(id) .study_codelists(p, id))
  real_fn <- .tflspec_fn
  real <- real_fn(".report_codelists")
  not_read <- function(study, outputs, ...) {
    if ("14.1.2" %in% names(outputs)) {
      stop(structure(class = c("tflspec_spec_error", "error", "condition"), list(message = "not read", call = NULL)))
    }
    real(study, outputs, ...)
  }
  with_mocked_bindings({
    .cl_memo$reports <- list()
    expect_message(cl <- .study_codelists(p), "left out.*: 14[.]1[.]2\n$")
    expect_false("14.1.2" %in% cl$output_id)
    # said once for this state, not at each ask
    expect_silent(.study_codelists(p))
    for (id in c("14.1.1", "14.1.3")) {
      one <- cl[cl$output_id %in% id, , drop = FALSE]
      rownames(one) <- NULL
      expect_identical(one, was[[id]], info = id)
    }
    # asked by itself: nothing, and no word (its own mark says it)
    expect_null(expect_silent(.study_codelists(p, "14.1.2")))
  }, .tflspec_fn = function(name) if (identical(name, ".report_codelists")) not_read else real_fn(name))

  of_study <- .rv_study_rows
  local_mocked_bindings(.rv_study_rows = function(...) {
    x <- of_study(...)
    x$ard$study <- rbind(x$ard$study, data.frame(key = "rounding", value = "r"))
    x
  })
  forget_rows()
  .cl_memo$reports <- list()
  expect_true("rounding" %in% p$ard$study$key)
  cl <- .study_codelists(p)
  for (id in three) {
    one <- cl[cl$output_id %in% id, , drop = FALSE]
    rownames(one) <- NULL
    expect_identical(one, was[[id]], info = id)
  }
})
