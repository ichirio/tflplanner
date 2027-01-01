test_that("a figure report is copied, renamed and removed with its content", {
  d <- withr::local_tempdir("fig-copy")
  withr::local_options(tflplanner.home = file.path(d, "home"))
  p <- suppressMessages(create_sample_study(file.path(d, "s"), run = FALSE))$planner
  id <- names(Filter(function(x) length(x$content) > 0L, p$fig_designs))[1L]
  expect_false(is.na(id))
  bare <- function(p, id) {
    o <- .spec_output(p, id)
    o$id <- NULL
    o
  }
  was <- list(bare(p, id), .fig_list(p, id))
  p <- copy_output(p, id, "F2")
  expect_identical(list(bare(p, "F2"), .fig_list(p, "F2")), was)
  p <- rename_output(p, "F2", "F3")
  expect_null(.fig_list(p, "F2"))
  expect_identical(list(bare(p, "F3"), .fig_list(p, "F3")), was)
  p <- remove_output(p, "F3")
  expect_null(.fig_list(p, "F3"))
  expect_identical(list(bare(p, id), .fig_list(p, id)), was)
})

test_that("a figure's own size is the one rtfreporter draws a plot at", {
  p <- add_output(new_planner(), "F-1", type = "figure")
  expect_identical(.fig_native_size(p, "F-1"), c(6.5, 4.5))
})
