# Where each output's ARD stands

For every output the ARD definition has analyses for: `built` (its rows
are in the study ARD, made from the definition as it is now), `outdated`
(made from an earlier definition, or by another program or setup than
the definition gives now: the study's copy of the series' methods,
statistics or functions has changed), `not built`, or `error` (its last
update failed). Many people may work on one study: the study ARD is
updated output by output
([`update_study_ard()`](https://ichirio.github.io/tflplanner/reference/update_study_ard.md)),
and a table is made from whatever of it is there.

## Usage

``` r
ard_status(study, from = c("working", "run"))
```

## Arguments

- study:

  An `rtfstudy`.

- from:

  `"working"` (the default) or `"run"`: where the ARD is read from, see
  Details.

## Value

A data frame: `output_id`, `analyses`, `state`, `rows`, `built`,
`error`.

## Details

There are two places to look. `from = "working"` reads the study's
working ARD (`output/ard/`: what a preview or a hand run of a program
left), the design aids' view. `from = "run"` reads the official runs
(`runs/`): each output's row is the `ard_status.csv` of the latest run
that made its ARD without error (`not built` where there is none), and
it is `error` when a later run's ARD program for it failed. The
`outdated` / `built` test is the same. (A report's ARD is its own file,
`output/ard/report/<id>.rds`, with its record `<id>.csv`; a run's
`ard_status.csv` is those records collected.)

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b7025d7d537 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b7025d7d537
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b7025d7d537/studies
# \donttest{
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b7025d7d537/studies/DMY-001-SAMPLE
head(ard_status(s)[, c("output_id", "analyses", "state")], 3)  # not built yet
#>   output_id analyses     state
#> 1    14.1.1        2 not built
#> 2    14.1.2        5 not built
#> 3    14.1.3        6 not built
# }
options(old)
```
