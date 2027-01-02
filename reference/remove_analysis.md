# Delete one analysis of a report

Takes an analysis out of a report's ARD definition: one of its own, or
one inside a stack (the stack keeps the others). A stack itself is
deleted with its own Delete button (`stack_remove()`), which says what
becomes of the analyses inside it.

## Usage

``` r
remove_analysis(x, output_id, id)
```

## Arguments

- x:

  A `tflplanner`.

- output_id:

  The report.

- id:

  The analysis.

## Value

`x` without the analysis.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b705e8c0bba is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b705e8c0bba
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b705e8c0bba/studies
# \donttest{
# (a few seconds: it writes the study's spec files)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b705e8c0bba/studies/DMY-001-SAMPLE
a <- ard_rows(s$planner, "analyses", "14.1.1")$analysis_id
# take the last analysis out
x <- remove_analysis(s$planner, "14.1.1", a[length(a)])
ard_rows(x, "analyses", "14.1.1")$analysis_id
#> [1] "BIGN"
# }
options(old)
```
