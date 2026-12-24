#' The plan of a demographics table (a sample content function)
#'
#' A sample of a series function and its definition (tflspec_v1/R/): any R
#' function of the series becomes a card once its roxygen has a
#' `@section tflspec:` (its dictionary entry, below).  It is a content function: it takes the
#' ARD and returns the whole table's plan.  tflspec_v1's
#' templates build this with cards (t_summary's content cards), the template to use; this
#' sample shows how a company defines a function of its own, and may be
#' deleted from its copy of the series.
#'
#' @param ard The ARD of the table's analyses, normalized (normalize_ard()).
#' @param by The column variable(s).
#' @param labels The row label of each variable.
#' @param value_labels The label of each value of a variable.
#' @param nest A variable's rows under one level of another.
#' @param cells The rows of a continuous variable, label to cell template.
#' @param count_cell The cell template of a categorical count.
#' @param col_header The whole column header, one row a cell.
#' @param col_header_values What the header's tokens take.
#' @param max_rows The most rows a page holds.
#' @return A table_plan.
#' @section tflspec:
#' ```yaml
#' # label: the card's title in the card editor and the dictionary (en, ja).
#' label: {en: "Demographics table", ja: "\u4eba\u53e3\u7d71\u8a08\u306e\u8868"}
#' # description: one line saying what the function does (the editor's
#' # help, the AI kit's dictionary).
#' description: "A demographics table's plan from its ARD: the groups across, a variable's rows down."
#' # stage: where its card goes in the content: mapping (it makes the
#' # table's plan or the plot), finishing (it changes them), output.
#' stage: mapping
#' # rank: its place in the recommended order of the cards (lower first).
#' rank: 20
#' # args: an argument's type (the card's widget and the check).  The
#' # names and defaults come from the function's formals, the help from
#' # @param: write only what they cannot say.
#' args:
#'   by: {type: "list<column>"}
#'   labels: {type: "map<column,string|map<string,string>>"}
#'   value_labels: {type: "map<column,map<string,string>>"}
#'   nest: {type: "map<column,map<column,string>>"}
#'   cells: {type: "map<string,string>"}
#'   count_cell: {type: string}
#'   col_header: {type: "rows<line, cols, span, text, align, bold, border_top, border_bottom>"}
#'   col_header_values: {type: "map<string,logical|string|r>"}
#'   max_rows: {type: number}
#' ```
sample_dm_table <- function(ard, by, labels = NULL, value_labels = NULL, nest = NULL, cells = NULL,
                     count_cell = NULL, col_header = NULL, col_header_values = NULL,
                     max_rows = NULL) {
  plan <- table_plan(ard, cols = by, rows = c(group = "variable"))
  if (length(labels) || length(value_labels)) {
    # (a code-to-text map as plan_labels() takes it, a named vector)
    lab <- c(as.list(labels), value_labels)
    plan <- plan_labels(plan, lapply(lab, function(v) if (is.list(v)) unlist(v) else v))
  }
  if (length(nest)) plan <- plan_nest(plan, nest)
  # (an empty count_cell: the study's, its defaults.yml's plan_cells after)
  plan <- if (length(count_cell)) plan_cells(plan, continuous = cells, categorical = count_cell) else
    plan_cells(plan, continuous = cells)
  if (length(col_header)) plan <- plan_col_header(plan, header = col_header, values = col_header_values)
  if (length(max_rows)) plan <- plan_paginate_rows(plan, max_rows = max_rows, split = "group_safe")
  plan
}
