# T02 and T04 of tflspec say nothing of the rows a report's template writes
# itself (tflspec SR1510): the sample study's review has none, and the
# template of each report reaches the review

test_that("SR1510: the template of each report reaches tflspec's review beside the sheets", {
  local_home()
  p <- suppressMessages(sample_study_copy())$planner
  id <- "T-14-2-1"
  p$spec$outputs[[id]]$template <- list(name = "tflspec_v1/t_survival", param = "OS")
  t <- .review_templates(p)
  expect_true(is.data.frame(t))
  expect_named(t, c("output_id", "template"))
  expect_true(all(t$output_id %in% names(p$spec$outputs)))
  expect_equal(t$template[t$output_id == id], "tflspec_v1/t_survival")
  # (a report of its own code names its kind's styles: no template)
  expect_false("T-14-1-1" %in% t$output_id)
  got <- NULL
  real <- tflspec::tfl_review_spec
  testthat::local_mocked_bindings(
    tfl_review_spec = function(spec = NULL, ...) { got <<- spec[["_templates"]]; real(spec, ...) },
    .package = "tflspec")
  review_problems(p, lang = "en")
  expect_equal(got$template[got$output_id == id], "tflspec_v1/t_survival")
})

test_that("SR1510: a planner with no report that names a template has no templates table", {
  p <- add_output(new_planner(), "T1", type = "table", description = "one")
  expect_null(.review_templates(p))
})
