# Preview a study's reports

Runs report programs on their own (a preview), from the study folder –
every report or the ones named – each in its own `Rscript` process. They
write the working RTFs (output/tfl/); what each printed is kept in
`logs/preview/` until the next preview, and no log of record is made. A
table's rows of the study ARD, and those a figure prints numbers of, are
made first when they are not made from the definition as it is now
([`update_study_ard()`](https://ichirio.github.io/tflplanner/reference/update_study_ard.md));
where that stops with an error, the reports that print them are not
made, and a message says so with the error. The official run is
[`run_batch()`](https://ichirio.github.io/tflplanner/reference/run_batch.md).

## Usage

``` r
run_study(study, output_id = NULL, wait = TRUE)
```

## Arguments

- study:

  An `rtfstudy` (saved: the programs run from disk).

- output_id:

  Reports to run; `NULL` runs all.

- wait:

  `FALSE` returns the running
  [processx::process](http://processx.r-lib.org/reference/process.md) at
  once.

## Value

With `wait = TRUE`,
[`study_status()`](https://ichirio.github.io/tflplanner/reference/study_status.md)
after the run; otherwise the process.

## Details

A program that is not made from the SPEC as it is on file (a definition
file changed outside tflplanner and taken in by
[`open_study()`](https://ichirio.github.io/tflplanner/reference/create_study.md),
say) is written again first, and named in a message; no other file of
the study is changed, and when it cannot be written nothing is run. A
program edited by hand runs as it is while the SPEC has not changed for
it, and the message says so; else it is written again too, the edited
one kept in `programs/.edited/`. When it cannot be told whether the SPEC
changed, that report is not run, and the message says so.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b705067aa4 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b705067aa4
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b705067aa4/studies
# \donttest{
# (needs the sample data and rtfreporter; each report runs in its own R process)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b705067aa4/studies/DMY-001-SAMPLE
id <- s$planner$outputs$output_id[1]  # one report
run_study(s, id)[1, c("output_id", "status")]
#>   output_id  status
#> 1    14.1.1 not run
study_status(s)[1, c("output_id", "status")]
#>   output_id  status
#> 1    14.1.1 not run
# }
options(old)
```
