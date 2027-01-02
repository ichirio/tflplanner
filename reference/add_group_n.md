# Count the subjects per group for a report's column headers

Adds to the report's ARD analyses the subjects per group, which clinical
reporting calls big N (`BIGN`: the group counted, by nothing) – what the
column headers' `(N={n})` read, and the only analysis they read it from
– with the data and analysis set of its first analysis (its denominator,
when it has one). A stack by the group then does not count them again
(`.by_stats = FALSE`). A report whose `BIGN` counts the group already is
left as it is; one whose `BIGN` counts something else is an error.

## Usage

``` r
add_group_n(x, output_id, group)
```

## Arguments

- x:

  A `tflplanner`.

- output_id:

  The report.

- group:

  The group column (`TRT01A`).

## Value

The `tflplanner`.

## Examples

``` r
x <- add_output(new_planner(series = "tflspec_v1"), "T-1")
x <- set_ard_rows(x, "analyses", "T-1", data.frame(
  analysis_id = "AGE", method = "continuous", dataset = "ADSL",
  population_id = "SAF", by = "TRT01A", variables = "AGE"))
x <- add_group_n(x, "T-1", "TRT01A")  # the subjects per group, for (N=n)
ard_rows(x, "analyses", "T-1")$analysis_id
#> [1] "BIGN" "AGE" 
```
