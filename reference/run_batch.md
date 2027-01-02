# Official runs of a study

`run_batch()` runs the study's official-run program – the ARD
(`programs/ard/autoexec_ard.R`), the reports
(`programs/tfl/autoexec_report.R`) or both (`programs/autoexec_all.R`) –
which makes a batch folder `runs/<date>_<time>_<what>/` with each
program's log, what the run made, the R and package versions
(`session_info.txt`, and the study's `renv.lock` when it has one), with
the study's programs and definition files copied in (the folder is the
code: `code` is accepted and does nothing), and with `data = TRUE` the
data files its programs read. `list_batches()` lists a study's batch
folders.

## Usage

``` r
run_batch(
  study,
  parts = c("ard", "tfl"),
  code = TRUE,
  data = FALSE,
  only = NULL,
  exclude = NULL,
  batch = NULL,
  wait = TRUE
)

list_batches(study)
```

## Arguments

- study:

  An `rtfstudy`.

- parts:

  `"ard"` (the ARD only) or `c("ard", "tfl")` (the ARD, then the reports
  from it). There is no run of the reports alone: the reports of a run
  are made from the ARD the same run makes.

- code:

  Keep the code in the batch folder.

- data:

  Keep the data files the programs read in the batch folder.

- only:

  Programs or outputs to run; `NULL` for all.

- exclude:

  Reports to leave out (their ARD program and their report program), by
  output id or program name; `NULL` for none. The batch folder's
  `batch.txt` lists the programs left out.

- batch:

  A named batch
  ([`batch_sets()`](https://ichirio.github.io/tflplanner/reference/batch_sets.md)):
  only its reports run, and the batch folder
  (`runs/<date>_<time>_<what>_<batch>/`) and its `batch.txt` name it.
  `NULL`: every report (or `only` / `exclude`).

- wait:

  `FALSE` returns the running
  [processx::process](http://processx.r-lib.org/reference/process.md) at
  once. The run goes on by itself: closing the app, or R, does not stop
  it, and a study runs one official run at a time. On Windows the run
  keeps the R session's output open until it ends, so a script that
  reads R's output through a pipe waits for the run.

## Value

`run_batch()`: with `wait = TRUE`, a list: `ok`, `batch` (the batch
folder), `result` (its run.csv), `left_out` (the reports asked for and
not run: their program cannot be written from the SPEC, say; `output`
tells why), `output` (what the run printed); otherwise the process.
`list_batches()`: a data frame, one row a batch folder, the newest
first, with its `state` – `"done"` (every program without error),
`"failed"` (`errors` of `programs`), or `"incomplete"` (no record of its
end yet: still running, or stopped) – and when it `finished`.

## Details

The data kept are the files of the data catalog the run's programs read
([`batch_data_plan()`](https://ichirio.github.io/tflplanner/reference/batch_data_plan.md)):
each ARD program its report's datasets, each report program its own (a
listing's, a figure's) or the ARD taken in it reads. They go to the
batch folder's `data/` under the path they have in the study folder
(`data/data/adam/adsl.rds`; a file outside it under `data/external/`),
listed in `data_manifest.csv` with their size, md5 and time. With the
code and the logs, that is everything the run read: a run that can be
made again.

The programs are the saved ones: save the study first. A program that is
not made from the SPEC as it is on file is written again before the run,
as
[`run_study()`](https://ichirio.github.io/tflplanner/reference/run_study.md)
says.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b703b9d1da6 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b703b9d1da6
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b703b9d1da6/studies
# \donttest{
# (needs the sample data and rtfreporter; the run is in child R processes)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b703b9d1da6/studies/DMY-001-SAMPLE
id <- s$planner$outputs$output_id[1]  # one report
b <- run_batch(s, only = id)  # its ARD, then the report
b$ok
#> [1] TRUE
list_batches(s)[, c("batch", "state")]
#>                 batch state
#> 1 20270102_063155_all  done
# }
options(old)
```
