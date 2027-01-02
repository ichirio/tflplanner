# The official runs of a study, and each report's latest

`tfl_run_index()` reads every finished official run of a study (the
batch folders
[`tfl_runner_code()`](https://ichirio.github.io/tflplanner/reference/tfl_runner_code.md)'s
runner makes): one row per program it ran. `tfl_latest_run()` answers
per report: the newest run that made it without error. A run that failed
still answers for the reports it made; a run of the ARD only answers for
the ARD.

## Usage

``` r
tfl_run_index(study_dir)

tfl_latest_run(study_dir, report_id, part = c("tfl", "ard"))
```

## Arguments

- study_dir:

  The study folder (the one with study.yml).

- report_id:

  Output ids.

- part:

  `"tfl"`: the run that made the report; `"ard"`: the run that made its
  ARD.

## Value

`tfl_run_index()`: a data frame, newest run first: `run` (the batch
folder's name), `started`, `finished` (POSIXct), `part`, `program`,
`output_id`, `status`, `md5` (the program's), `path` (the batch folder).
`tfl_latest_run()`: a data frame with one row per `report_id`, in order:
`output_id`, `run`, `path`, `finished`, `md5`; `NA` where no run made
it.

## Details

A run counts when its `batch.txt` says when it finished (a `Finished :`
time that reads as year-month-day hour:minute:second) and names this
study (study.yml's `study_id`), has the line `Verified : yes` (the
runner writes it last, after `issues.csv`, so the run's end record is
whole) and `Kind : run`, and has no `Re-run :` line, and its `run.csv`
has the `output_id` column. So a run still going, a run folder of
another study put under `runs/`, the runs of an older runner, a preview,
and a batch folder that was run again (even when it is copied back into
`runs/`) do not count.

## Examples

``` r
d <- tempfile()
dir.create(d)
writeLines(c("spec_version: 3", "study_id: S-1"), file.path(d, "study.yml"))
tfl_latest_run(d, c("T-1", "T-2"))
#>   output_id  run path finished  md5
#> 1       T-1 <NA> <NA>     <NA> <NA>
#> 2       T-2 <NA> <NA>     <NA> <NA>
```
