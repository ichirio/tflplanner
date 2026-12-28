# A step of a report's own R code, typed in the screen's "R program", is
# saved, read back and run -- for a listing, a table and a figure.  Fictional
# data only.

skip_if_quick()

own_code_cycle <- function(id, code) {
  local_home(parent.frame())
  s <- suppressMessages(sample_study_copy())
  s <- suppressMessages(open_study(s$meta$study_id))
  s$planner <- set_step_code(s$planner, id, "content", code)
  s <- suppressMessages(save_study(s))
  s <- suppressMessages(open_study(s$meta$study_id))
  expect_identical(step_code(s$planner, id, "content"), code)
  expect_true(any(grepl(code, program_code(s$planner, id), fixed = TRUE)), info = id)
  # the screens that read the report's content: its review, its status, its preview
  expect_error(suppressMessages(study_review(s)), NA)
  expect_error(suppressMessages(study_status(s)), NA)
  if (report_info(s$planner, id)$type == "listing") {
    expect_error(suppressMessages(preview_listing(s, id)), NA)
  }
  if (report_info(s$planner, id)$type == "table") {
    expect_error(suppressMessages(builder_read(s$planner, id, NULL)), NA)
  }
  r <- suppressMessages(run_batch(s, only = id))
  expect_true(all(r$status %in% "OK"), info = paste(id, paste(r$status, r$message, collapse = "; ")))
}

test_that("a listing's content step of its own code is saved, read back and run", {
  own_code_cycle("L-16-2-7", "content <- utils::head(data, 5)")
})

test_that("a table's content step of its own code is saved, read back and run", {
  own_code_cycle("T-14-1-1", "content <- data.frame(value = \"ACME\")")
})

test_that("a figure's content step of its own code is saved, read back and run", {
  own_code_cycle("F-14-2-1", "content <- ggplot2::ggplot(data.frame(x = 1:3), ggplot2::aes(x, x)) + ggplot2::geom_point()")
})
