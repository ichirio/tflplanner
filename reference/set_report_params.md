# Write all of a template report's arguments, or only those it changes

Converts the report's SPEC between its two forms: `"full"` writes every
argument of its template with its value, `"minimal"` the required ones,
the source dataset and those that differ from the template's defaults.
The report's output stays the same
([`tflspec::tfl_report_params()`](https://ichirio.github.io/tflspec/reference/tfl_report_params.html)).

## Usage

``` r
set_report_params(x, output_id, params = c("full", "minimal"))
```

## Arguments

- x:

  A `tflplanner`.

- output_id:

  The report; one that uses no template is left as it is.

- params:

  `"full"` or `"minimal"`.

## Value

The `tflplanner`.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b703fd1973c is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b703fd1973c
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b703fd1973c/studies
# \donttest{
# (a few seconds: the sample study and its data)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b703fd1973c/studies/DMY-001-SAMPLE
p <- set_report_params(s$planner, "14.1.2", "full")
# }
options(old)
```
