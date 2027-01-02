# Where a figure's ARD comes from

Sets the figure's report row `ard_source`: its own analyses (`"own"`), a
table's ARD (`"table:<output_id>"`), or none (`NULL`). An ARD taken in
is
[`use_imported_ard()`](https://ichirio.github.io/tflplanner/reference/use_imported_ard.md).
The figure's program then reads that ARD as `ard`, for the items of the
report that print its numbers.

## Usage

``` r
set_fig_ard_source(x, output_id, source = NULL)
```

## Arguments

- x:

  A `tflplanner`.

- output_id:

  The figure.

- source:

  `"own"`, `"table:<output_id>"` (a table of the study), or `NULL`.

## Value

`x`.

## Examples

``` r
x <- add_output(new_planner(series = "tflspec_v1"), "T-1")
x <- add_output(x, "F-1", type = "figure")
# the figure reads the ARD of a table of the study
x <- set_fig_ard_source(x, "F-1", "table:T-1")
```
