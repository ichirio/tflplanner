# Run a report's analyses, or the whole study's

Runs
[`tflspec::tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.html)
in its own R process from the study folder, after the study's setup
(`programs/study_setup.R`, as the ARD programs run it: the series'
functions a template calls are loaded), and reads back the ARD it makes.

## Usage

``` r
run_ard(study, output_id = NULL, timeout = 600)
```

## Arguments

- study:

  An `rtfstudy`.

- output_id:

  A report, or `NULL` for the study (each report's ARD saved to its own
  file, `output/ard/report/<id>.rds`, with its record `<id>.csv`; the
  study's working folder has no collected study ARD).

- timeout:

  Seconds to allow.

## Value

A list: `ard` (or `NULL`), `objects` (the other objects the code makes,
glanced at: a data frame's first rows, anything else as it prints),
`error`, `log`, `seconds`, `code`.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b7055a7c563 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b7055a7c563
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b7055a7c563/studies
# \donttest{
# (a few seconds: it runs in its own R process)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b7055a7c563/studies/DMY-001-SAMPLE
r <- run_ard(s, "14.1.2")
r$seconds
#> [1] 1
head(ard_view(r$ard), 3)
#>   output_id analysis_id group1 group1_level variable variable_level  context
#> 1    14.1.2        BIGN                       TRT01P        Placebo tabulate
#> 2    14.1.2        BIGN                       TRT01P        Placebo tabulate
#> 3    14.1.2        BIGN                       TRT01P        Placebo tabulate
#>   stat_name stat_label   stat stat_fmt
#> 1         n          n     78       78
#> 2         N          N    160      160
#> 3         p          % 0.4875     48.8
# }
options(old)
```
