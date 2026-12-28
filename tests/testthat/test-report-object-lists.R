# A report's code lists, variables, total column and presets live in its
# object (tflplanner#1513, step 6): a screen changes the object, the sheets
# of the view are made from it, the file has it, and it comes back when the
# study is opened again.

lists_study <- function(id = "OBJ6") {
  new_study(id, planner = add_output(new_planner(), "T1", type = "table", description = "one"))
}
file_of <- function(s, id = "T1") {
  yaml::yaml.load_file(file.path(s$path, "spec", "outputs", paste0(id, ".yml")))
}

test_that("a report's code list is written into its object, emptied, saved and read again", {
  skip_on_cran()
  local_home()
  s <- lists_study()
  rows <- data.frame(variable = "RACE", value = c("WHITE", "ASIAN"),
                     label = c("White", "Asian"), stringsAsFactors = FALSE)
  s$planner <- set_codelist(s$planner, "T1", rows)
  o <- .spec_output(s$planner, "T1")
  expect_identical(vapply(o$codelists$RACE, `[[`, "", "value"), c("WHITE", "ASIAN"))
  cl <- sheet_rows(s$planner, "codelists", "T1")
  expect_identical(cl$value, c("WHITE", "ASIAN"))
  expect_identical(cl$order, c("1", "2"))
  # saved and opened again: the same
  s <- save_study(s)
  s2 <- open_study("OBJ6")
  expect_identical(sheet_rows(s2$planner, "codelists", "T1")$label, c("White", "Asian"))
  expect_identical(vapply(file_of(s2)$codelists$RACE, `[[`, "", "value"), c("WHITE", "ASIAN"))
  # emptied: no list left in the object or the file
  p <- .spec_put_codelists(s2$planner, "T1", sheet_rows(s2$planner, "codelists", "T1")[0L, ])
  expect_length(.spec_output(p, "T1")$codelists, 0L)
  expect_identical(nrow(sheet_rows(p, "codelists", "T1")), 0L)
})

test_that("the total column is the report's plan_total card, on and off", {
  skip_on_cran()
  local_home()
  s <- lists_study()
  p <- .builder_item_write(s$planner, "T1", "table_plan", list(cols = "TRT01A", rows = list(group = "variable")))
  p <- set_total_column(p, "T1", "All subjects", "first")
  tot <- Filter(function(it) identical(it$fn, "plan_total"), .spec_output(p, "T1")$content)
  expect_identical(tot[[1L]]$args$label, "All subjects")
  expect_identical(tot[[1L]]$args$position, "first")
  p <- set_total_column(p, "T1", NULL)
  expect_length(Filter(function(it) identical(it$fn, "plan_total"), .spec_output(p, "T1")$content), 0L)
})

test_that("a preset's rows are cards of the report's object", {
  skip_on_cran()
  local_home()
  s <- lists_study()
  nm <- names(cell_presets())[1L]
  p <- add_preset(s$planner, "T1", nm)
  pc <- Filter(function(it) identical(it$fn, "plan_cells"), .spec_output(p, "T1")$content)[[1L]]$args
  expect_true(length(pc$continuous) >= 3L)
  hp <- names(header_presets())[2L]
  p <- add_preset(p, "T1", hp)
  ch <- Filter(function(it) identical(it$fn, "plan_col_header"), .spec_output(p, "T1")$content)
  expect_length(ch, 1L)
})
