# Run a report's data part and keep what its ARD holds

Runs the study's setup (`programs/study_setup.R`), the report's ARD code
and its normalization and rework (`data_lines()`) in a fresh R process,
from the study folder, and reads
[`ard_meta()`](https://ichirio.github.io/tflplanner/reference/ard_meta.md)
from the result: the normalized `data` when the rework ran, the raw
`ard` otherwise. A report whose ARD its ARD definition makes reads its
rows of the study ARD when they are made from the definition as it is
now
([`ard_status()`](https://ichirio.github.io/tflplanner/reference/ard_status.md):
built); else its ARD is made here, in a folder of its own, and the
report's ARD file (`output/ard/report/<id>.rds`) is not written – making
it is
[`update_study_ard()`](https://ichirio.github.io/tflplanner/reference/update_study_ard.md)'s,
and the official run's. The data frames the code loaded (`adsl`, ...)
add what the ARD lacks: each variable's label, and the order of its
values (a factor's levels, or the order of a numeric companion
`<name>N`: `TRT01A` by `TRT01AN`). The result is kept in tflplanner's
home, so it is there the next time the study is opened.

## Usage

``` r
fetch_ard(study, output_id, timeout = 300, home = tflplanner_home())
```

## Arguments

- study:

  An `rtfstudy`.

- output_id:

  The report.

- timeout:

  Seconds to allow.

- home:

  tflplanner's home. `ard_info()` returns the metadata kept,
  `ard_data()` the normalized data kept with it (what the builder's
  preview is planned from), `ard_raw()` the ARD before its normalization
  (`rows = TRUE`: the report's rows as the study ARD has them, with
  their ids), and `ard_preview_state()` whether what is kept is still
  the report's ARD: `"missing"`, `"outdated"` (its definition, its code,
  the study's setup or the data have changed since) or `"current"`.

## Value

The metadata
([`ard_meta()`](https://ichirio.github.io/tflplanner/reference/ard_meta.md))
with `fetched` (the time), `source` (`"data"` or `"ard"`), `error` (the
rework's error, if it failed), `made` (`"here"`: made for the report;
`"study"`: read from the study ARD), `print` (what it was made from,
`ard_preview_state()`) and `log`, invisibly.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b703e59fe9c is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b703e59fe9c
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b703e59fe9c/studies
# \donttest{
# (about 15 seconds: it runs the report's ARD code in another R process)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b703e59fe9c/studies/DMY-001-SAMPLE
m <- fetch_ard(s, "14.1.1")
m$by          # the column variables of its ARD
#> [1] "TRT01P"
m$variables[c("variable", "kind", "n_levels")]
#>   variable        kind n_levels
#> 1    FASFL categorical        1
#> 2    SAFFL categorical        1
#> 3    EFFFL categorical        1
# }
options(old)
```
