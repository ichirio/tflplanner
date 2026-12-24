test_that("a figure report's list (the sheets' figures) with R code in it is saved in the state and read back", {
  d <- list(template = list(name = "tflspec_v1/f_km", population = "SAF", param = "OS"),
            content = list(list(fn = "ggplot2::scale_y_continuous",
                                args = list(labels = tflspec::tfl_r("scales::label_percent()")))))
  p <- .set_fig_list(add_output(new_planner(), "F1", type = "figure"), "F1", d)
  st <- .fig_r_to_state(p$fig_designs)
  # JSON can hold it
  js <- jsonlite::toJSON(st, auto_unbox = TRUE, null = "null", na = "null")
  back <- .fig_designs_from_state(jsonlite::fromJSON(js, simplifyVector = FALSE))
  lab <- back$F1$content[[1L]]$args$labels
  expect_s3_class(lab, "tfl_r")
  expect_identical(as.character(lab), "scales::label_percent()")
  expect_identical(back$F1$template, .fig_list(p, "F1")$template)
  # copied, renamed and removed with its report
  p <- copy_output(p, "F1", "F2")
  expect_identical(.fig_list(p, "F2"), .fig_list(p, "F1"))
  p <- rename_output(p, "F2", "F3")
  expect_null(.fig_list(p, "F2"))
  expect_identical(.fig_list(p, "F3"), .fig_list(p, "F1"))
  expect_null(.fig_list(remove_output(p, "F3"), "F3"))
})

test_that("a figure's own size is the one rtfreporter draws a plot at", {
  p <- add_output(new_planner(), "F-1", type = "figure")
  expect_identical(.fig_native_size(p, "F-1"), c(6.5, 4.5))
})
