# A report's code lists: copy one in

A code list is a report's: every row of the `codelists` sheet names its
report. `import_codelist()` copies another report's code lists into one
(all, or those of some variables); `standard_codelists()` gives the
company standards' (their `codelists` sheet: one row a value, `set`
naming each list), for
[`set_codelist()`](https://ichirio.github.io/tflplanner/reference/read_codelist.md);
given a `study`, the lists of its copies of the series first, then the
workbook's of other names. The rows copied are the report's own: nothing
ties them to where they came from.

## Usage

``` r
import_codelist(x, from_output, output_id, variables = NULL)
```

## Arguments

- x:

  A `tflplanner`.

- from_output:

  The report copied from.

- output_id:

  The report copied into.

- variables:

  Only these variables' code lists; `NULL` for all.

## Value

The `tflplanner`.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b706416df0f is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b706416df0f
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b706416df0f/studies
# \donttest{
# (a few seconds: the sample study and its data)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b706416df0f/studies/DMY-001-SAMPLE
# the code list of RACE in one report is copied into another
p <- import_codelist(s$planner, "14.1.3", "14.1.2", variables = "RACE")
sum(p$sheets$codelists$output_id %in% "14.1.2")
#> [1] 4
# }
options(old)
```
