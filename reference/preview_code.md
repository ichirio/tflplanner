# Run a report's own code and see what it leaves

Runs the report's program up to its report (`data_lines()`: the datasets
it registers and its ARD read, its data step and its content step, each
its own code or as its definition makes it) in a fresh R process from
the study folder – the app does not run the code itself – and gives what
it left as `content`, for a preview.

## Usage

``` r
preview_code(study, output_id, timeout = 300)
```

## Arguments

- study:

  An `rtfstudy`.

- output_id:

  The report (a step of it its own code,
  [`step_code()`](https://ichirio.github.io/tflplanner/reference/step_code.md)).

- timeout:

  Seconds to allow.

## Value

A list: `content` (or `NULL`), `error` (the code's error, or `NULL`),
`code_step` and `code_line` (the step and the line of its code the error
is on, when it is in the report's own code) and `log`.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b702366c9b7 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b702366c9b7
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b702366c9b7/studies
# \donttest{
# (a few seconds: it runs the report's code)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b702366c9b7/studies/DMY-001-SAMPLE
# runs the listing's program up to its report in a fresh R process
res <- preview_code(s, "16.2.7")
res$error  # NULL: the code ran
#> NULL
# }
options(old)
```
