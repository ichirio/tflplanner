# A study's own ARD functions

The functions defined in the R files the study's ARD programs load (its
ARD definition's study key `source`) and in its
`programs/ard/functions/` (loaded or not), read – not run – with
[`tflspec::tfl_ard_function_info()`](https://ichirio.github.io/tflspec/reference/tfl_ard_function_info.html).

## Usage

``` r
study_ard_functions(study)
```

## Arguments

- study:

  An `rtfstudy`.

## Value

A data frame, one row a function: `name`, `file` (relative to the study
folder), `loaded`, `title`, `description`, `stat_names`, `keywords` (as
[`company_ard_functions()`](https://ichirio.github.io/tflplanner/reference/company_ard_functions.md)).

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b701038a200 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b701038a200
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b701038a200/studies
# \donttest{
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b701038a200/studies/DMY-001-SAMPLE
study_ard_functions(s)[, c("name", "file", "loaded")]
#> [1] name   file   loaded
#> <0 rows> (or 0-length row.names)
# }
options(old)
```
