# A template report's card edited: only the item the edit changes is written, as
# the report's own after the template -- not the template's items expanded next
# to it (the user's DM report, 2026-11-09)

test_that("a cell rule edited in a template report writes one item after the template", {
  skip_on_cran()
  p <- .spec_of_fields(.planner_from_yaml(system.file("sample", "SAMPLE-01", package = "tflplanner")), list())
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output("T-99", "table",
                           template = list(name = "tflspec_v1/t_dm_baseline",
                                         args = list(by = "TRT01A", continuous = "AGE", categorical = "SEX"))), "SAF")
  p <- .spec_add_output(p, o, population = "SAF")
  cells_of <- function(p) {
    r <- tflspec::tfl_resolve_output(p$spec$outputs[["T-99"]], p$spec$study)
    Filter(function(x) identical(x$fn, "plan_cells"), r$content)[[1L]]$args
  }
  text_of <- function(p) paste(p$spec$text[[p$spec$where[["T-99"]]]], collapse = "\n")
  fns <- function(p) vapply(p$spec$outputs[["T-99"]]$content, function(x) x$fn, "")
  q <- set_card_arg(p, "T-99", "plan_cells", "na", "n/a")
  # the template stays, and its items are not written again
  expect_identical(q$spec$outputs[["T-99"]]$template$name, "tflspec_v1/t_dm_baseline")
  expect_identical(fns(q), "plan_cells")
  expect_match(text_of(q), "n/a", fixed = TRUE)
  expect_false(grepl("table_plan|plan_labels|default:|!unset", text_of(q)))
  # the template's other arguments of the item stay in effect
  expect_identical(cells_of(q)$na, "n/a")
  expect_identical(cells_of(q)$default, cells_of(p)$default)
  # a second edit changes the same own item, not a second one
  q <- set_card_arg(q, "T-99", "plan_cells", "na", "NE")
  expect_identical(fns(q), "plan_cells")
  expect_identical(cells_of(q)$na, "NE")
})

test_that("a template report is expanded before tflspec makes its sheets", {
  # a tflspec that writes a template report to its `templates` sheet leaves
  # the expanding to tflplanner: the sheets still hold the report's items
  skip_on_cran()
  p <- .spec_of_fields(.planner_from_yaml(system.file("sample", "SAMPLE-01", package = "tflplanner")), list())
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output("T-99", "table",
                           template = list(name = "tflspec_v1/t_dm_baseline",
                                         args = list(by = "TRT01A", continuous = "AGE", categorical = "SEX"))), "SAF")
  p <- .spec_add_output(p, o, population = "SAF")
  seen <- NULL
  real <- tflspec::tfl_sheets_from_spec
  local_mocked_bindings(tfl_sheets_from_spec = function(study, outputs, ...) {
    if (length(outputs)) seen <<- outputs
    real(study, outputs, ...)
  }, .package = "tflspec")
  forget_rows()
  an <- ard_rows(p, "analyses", "T-99")
  expect_false(.names_template(seen[["T-99"]], p$spec$study$dir))  # (its style, PR-3b)
  expect_true(length(seen[["T-99"]]$content) > 0L)
  # the sheets hold the expanded items: its ARD (demog sets no cell rules of its own)
  expect_true(any(!is.na(an$output_id) & an$output_id == "T-99"))
  # a report with no template is passed as it is
  plain <- p$spec$outputs[["T-99"]]
  plain$id <- "T-98"
  plain$template <- c("tflspec_v1/page_standard", "tflspec_v1/style_table")
  plain$data <- NULL
  plain$content <- list(tflspec::tfl_item("table_plan", list(cols = "TRT01A")))
  p <- .spec_add_output(p, plain)
  plain <- p$spec$outputs[["T-98"]]
  sheet_rows(p, "tables", "T-98")
  expect_identical(seen[["T-98"]], plain)
})
