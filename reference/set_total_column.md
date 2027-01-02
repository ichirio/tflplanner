# A Total column for a report

Switches a table's Total column on or off, in both halves of its
definition at once: the `tables` sheet's `total` (the heading) and
`total_position`, written as `plan_total()`; and `overall = TRUE` on the
report's own analyses grouped by the column variable, which makes each
ARD program run those analyses again without their `by` – cards' own
overall rows, with no group, which the table reads as the column and the
ARS writes as an analysis without the grouping. No `"Total"` value of
the arm is made up in the data.

## Usage

``` r
set_total_column(x, output_id, label = "Total", position = c("last", "first"))
```

## Arguments

- x:

  A `tflplanner`.

- output_id:

  The report.

- label:

  The column's heading (`"Total"`); `NULL` or `""` switches the column
  off.

- position:

  Where it goes among the column variable's values.

## Value

The `tflplanner`.

## Examples

``` r
x <- add_output(new_planner(series = "tflspec_v1"), "T-1")
x <- set_ard_rows(x, "analyses", "T-1", data.frame(
  analysis_id = "AGE", method = "continuous", dataset = "ADSL",
  population_id = "SAF", by = "TRT01A", variables = "AGE"))
x <- add_card(x, "T-1", "table_plan", list(cols = "TRT01A"))
x <- set_total_column(x, "T-1", "All subjects")  # switch it on
ard_rows(x, "analyses", "T-1")[, c("analysis_id", "overall")]
#>   analysis_id overall
#> 1         AGE    TRUE
x <- set_total_column(x, "T-1", NULL)  # and off again
```
