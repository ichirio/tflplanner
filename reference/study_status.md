# What each report of a study has produced

One row per report: its program (`missing`; `current`, `todo` or
`generated` – untouched since tflplanner wrote it, `generated` meaning
the next save rewrites it; or `edited` by hand), whether its ARD and RTF
exist and when they were made, and a `status`:

## Usage

``` r
study_status(study)
```

## Arguments

- study:

  An `rtfstudy`.

## Value

A data frame. `error` is what the failed run of a report with the status
`error` said first, or why no program can be written from its definition
(`program_state` is then `unwritten`). `preview_error` is `TRUE` for a
report whose last preview failed (the log in `logs/preview/` is newer
than the working RTF): a design aid's fact, apart from `status`.

## Details

- `no program` – save the study to write it

- `unsaved` – the definition changed since the program was written; save
  the study

- `todo` – the program's data part is still to be written

- `not run` – no official run has made the report without error

- `error` – the latest official run of the report failed, and later than
  its last good run, if any (`log` is that run's log)

- `outdated` – the report's program (its md5 is not the one the run
  ran), or a file it sources (the figure setup, say), changed after the
  run; or the report was made with another `programs/study_setup.R` than
  the one there now (its program records it in
  `output/tfl/report_status.csv` of the run); or – a figure printing the
  numbers of an ARD (its own, or a table's) – that ARD's definition is
  not the one it was made from, or that ARD is not made from its
  definition now; or the report's analyses changed since the run that
  made its ARD. A change to the definition reaches the reports it is
  about and no others. A change of the data marks no report: a run is
  the result of the data and the definition of its time, and its folder
  is never touched.

- `ok`

The report's result is the one of the latest official run that made it
without error (`runs/`): `rtf` is when that run ended and `rtf_path` the
report's file in its batch folder (`NA` when no run made it). The
working RTFs of previews and hand runs (`output/tfl/`) are not read
here.

`why` says what made a report `outdated`: `program` (its program or a
file it sources is not the run's), `setup` (the study setup changed), or
`ard:<id>` (the ARD of `<id>` changed, or is to be made again).

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b704e16aac3 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b704e16aac3
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b704e16aac3/studies
# \donttest{
# (a few seconds: the sample study and its data)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b704e16aac3/studies/DMY-001-SAMPLE
# nothing is saved or run yet
head(study_status(s)[, c("output_id", "status")])
#>   output_id  status
#> 1    14.1.1 not run
#> 2    14.1.2 not run
#> 3    14.1.3 not run
#> 4    14.1.4 not run
#> 5    14.1.5 not run
#> 6    14.1.6 not run
# }
options(old)
```
