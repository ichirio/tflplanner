# Combine an official run's reports into one RTF with a table of contents

`combine_batch()` puts RTF files an official run made into one RTF file
(spec 5-7): the reports chosen, in the order given, with a cover page, a
table of contents and the book's page number if asked.
`combine_batch_reports()` lists what a run can combine: the study's
reports in its TOC's order, each with its number, title and whether the
run made it well. The SPEC's part – the TOC's order, its lines, a report
set's reports – is
[`tflspec::tfl_combine_rtf()`](https://ichirio.github.io/tflspec/reference/tfl_combine_rtf.html)'s;
these functions pick the run, leave out what it did not make well and
keep the file with the run. The titles, numbers and order are those of
the run: the SPEC is the copy in the run's folder, not the study's as it
is now (which is read only when the run has no copy, or one tflspec no
longer reads).

## Usage

``` r
combine_batch(
  study,
  batch = NULL,
  output_ids = NULL,
  set = NULL,
  file = "combined.rtf",
  overwrite = TRUE,
  cover = NULL,
  toc = TRUE,
  toc_title = NULL,
  book_page
)

combine_batch_reports(study, batch = NULL, set = NULL)
```

## Arguments

- study:

  The study
  ([`open_study()`](https://ichirio.github.io/tflplanner/reference/create_study.md)).

- batch:

  The run's folder name
  ([`list_batches()`](https://ichirio.github.io/tflplanner/reference/run_batch.md));
  `NULL`: the newest official run that made reports.

- output_ids:

  The reports to combine, in their order; `NULL`: every report the run
  made well (or a report set's: `set`), in the TOC's order. A report the
  run did not make well is an error.

- set:

  A report set's name
  ([`batch_sets()`](https://ichirio.github.io/tflplanner/reference/batch_sets.md)):
  with `output_ids = NULL`, only its reports.

- file:

  The combined file's name in the run's `output/` folder (or a full
  path).

- overwrite:

  Whether an existing file may be written over.

- cover:

  `NULL` (no cover page) or `list(title, subtitle, date, version)`
  ([`rtfreporter::assemble_rtf()`](https://ichirio.github.io/rtfreporter/reference/assemble_rtf.html)'s
  `cover`).

- toc:

  Whether the file starts with a table of contents.

- toc_title:

  The table of contents' heading; `NULL`: rtfreporter's.

- book_page:

  The text put into every `{BOOK_PAGE}` slot of the reports: the book's
  page number, e.g. `"Page {AUTO_PAGE} of {AUTO_TOTAL_PAGES}"`; `NULL`:
  none (the slots stay empty). Not given:
  [`tflspec::tfl_combine_rtf()`](https://ichirio.github.io/tflspec/reference/tfl_combine_rtf.html)'s,
  the book's page number (spec 5-7-6). A report with no slot is not
  changed.

## Value

`combine_batch()`: invisibly,
[`tflspec::tfl_combine_rtf()`](https://ichirio.github.io/tflspec/reference/tfl_combine_rtf.html)'s
result – `file`, `included` (the reports in it, in order) – with
`batch`, the run's folder name. `combine_batch_reports()`: a data frame,
one row a report in the TOC's order – `output_id`, `number`, `title`,
`section` (its heading in the TOC), `state` (`"ok"`, `"not made"`,
`"failed"`) and `in_set` (whether `set` has it; all `TRUE` without one);
its attribute `spec` says whose SPEC was read, `"run"` or `"study"`. A
report added to the study since the run comes last, by its ID and the
title the study's report list has.

## Details

- **Not combined, and said:** a report the run did not make, and a
  report whose program failed in the run (its `run.csv`), even if it
  left a file.

- **The file:** in the run's folder, `runs/<run>/output/`, named
  `combined.rtf` unless `file` names another. The run's `batch.txt` gets
  a line `Combined :` naming it.

## See also

[`run_batch()`](https://ichirio.github.io/tflplanner/reference/run_batch.md),
[`list_batches()`](https://ichirio.github.io/tflplanner/reference/run_batch.md)

## Examples

``` r
# \donttest{
home <- tempfile()
old <- options(tflplanner.home = home)
setup_tflplanner(studies_root = file.path(home, "studies"))
#> tflplanner home: /tmp/RtmpxZQdY1/file1b7011ddeb1c
#> new studies go to: /tmp/RtmpxZQdY1/file1b7011ddeb1c/studies
s <- create_study("CMB", series = "tflspec_v1",
                  planner = add_output(new_planner(series = "tflspec_v1"), "T-1"))
# (an official run's folder as run_batch() leaves it: here, made by hand)
b <- file.path(s$path, "runs", "20260101_100000_report")
dir.create(file.path(b, "output", "tfl"), recursive = TRUE)
writeLines(c("part,program,output_id,status", "tfl,programs/tfl/T-1.R,T-1,OK"),
           file.path(b, "run.csv"))
writeLines("Finished : 2026-01-01 10:00:00", file.path(b, "batch.txt"))
# the run made no RTF: nothing it can combine
combine_batch_reports(s, "20260101_100000_report")
#>   output_id  number title section    state in_set
#> 1       T-1 Table 1          <NA> not made   TRUE
options(old)
# }
```
