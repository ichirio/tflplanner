# A figure's steps (#293, #514): "1 data", "2 analysis", the numbers from
# an ARD (optional); "3 content", the common report editor.

# (slow: its tests write study folders or start the app -- run on CI
# and locally with NOT_CRAN=true, not in CRAN's check)
skip_on_cran()

test_that("every kind has the same steps; only a listing's ARD is idle", {
  expect_identical(unname(.step_labels[c("data", "ard")]), c("1 data", "2 analysis"))
  expect_false("ard" %in% .type_idle_tabs$figure)
  expect_true("ard" %in% .type_idle_tabs$listing)
})

test_that("an ARD analysis step is the figure's row of the ARD definition", {
  p <- add_output(new_planner(), "F1", type = "figure")
  d <- tflspec::tfl_fig_design(data = list(
    list(step = "read", dataset = "ADTTE"),
    list(step = "ard", analysis_id = "KM", fn = "cardx::ard_survival_survfit",
         `in` = "adtte_saf", args = "times = c(90, 180)")))
  q <- .fig_ard_steps_rows(set_fig_design(p, "F1", d), "F1", d)
  r <- ard_rows(q, "analyses", "F1")
  expect_identical(r$analysis_id, "KM")
  expect_identical(r$method, "cardx::ard_survival_survfit")
  expect_identical(r$data, "adtte_saf")
  expect_identical(r$args, "times = c(90, 180)")
  expect_identical(.fig_ard_source(q, "F1")$kind, "own")
  # the row's other columns kept; the same steps write nothing again
  q$ard$analyses$label[q$ard$analyses$analysis_id %in% "KM"] <- "KM estimates"
  d$data[[2]]$args <- "times = c(90, 180, 365)"
  q2 <- .fig_ard_steps_rows(q, "F1", d)
  r2 <- ard_rows(q2, "analyses", "F1")
  expect_identical(r2$label, "KM estimates")
  expect_identical(r2$args, "times = c(90, 180, 365)")
  expect_identical(.fig_ard_steps_rows(q2, "F1", d), q2)
  # an analysis data of another report: copied into the figure
  p2 <- add_output(p, "T1")
  p2$ard$analysis_data <- .normalize_ard_sheet(
    data.frame(output_id = "T1", data_id = "adtte_saf", from = "ADTTE"), "analysis_data")
  q3 <- .fig_ard_steps_rows(set_fig_design(p2, "F1", d), "F1", d)
  expect_true("adtte_saf" %in% .adata_rows(q3, "F1")$data_id)
  expect_identical(ard_rows(q3, "analyses", "F1")$data, "adtte_saf")
  # a figure that reads a table's ARD keeps it
  pt <- set_fig_ard_source(add_output(p, "T9"), "F1", "table:T9")
  qt <- .fig_ard_steps_rows(set_fig_design(pt, "F1", d), "F1", d)
  expect_identical(.fig_ard_source(qt, "F1")$kind, "table")
  expect_identical(ard_rows(qt, "analyses", "F1")$analysis_id, "KM")
  # a step without its function yet: nothing written
  d0 <- tflspec::tfl_fig_design(data = list(list(step = "ard", analysis_id = "X")))
  expect_identical(.fig_ard_steps_rows(p, "F1", d0), p)
})
