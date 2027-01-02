# Run the study's AI drafts through: collect, build, status

The person's check from the command line (`run.R` of
[`tfl_ai_prepare()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_prepare.md)
calls it):
[`tfl_ai_collect_answers()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_collect_answers.md)
(read the agent's drafts, check them, write the report files, a repair
prompt for a draft with errors), then the SPEC checks with the study's
data
([`tflspec::tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.html))
of the reports to build – an error keeps a report from being built,
warnings only do not; both go into its status, and its errors and the
warnings of the checks with the data (a `!=` dropping the rows where the
variable is NA, a header N against the counts, an n of subjects counting
a subject twice) into the request's repair
(`ai/repairs/<request>-check.md`, which asks for a fix only where a
document shows the cause, else a question for the statistician) – then
each report written (`ok`, `warning`) built – its ARD
([`tfl_build_ard()`](https://ichirio.github.io/tflspec/reference/tfl_build_ard.html))
and its RTF (rtfreporter) into the study's `output_path` – one report's
failure not stopping the others. It writes `ai/status.md` (each report's
status, its RTF or why none, each request's next step). Nothing is sent
anywhere.

## Usage

``` r
tfl_ai_run(study_dir = ".", rtf = TRUE, requests = NULL, rebuild = FALSE)
```

## Arguments

- study_dir:

  The study folder.

- rtf:

  `FALSE` to build the ARDs only (no rtfreporter).

- requests:

  The requests whose reports are built (`"ae-1"`); `NULL` (the default):
  every request's. Every answer is still read and checked, and
  `ai/status.md` lists them all. `Rscript run.R ae-1` passes them.

- rebuild:

  `TRUE` to build every report again, changed or not.

## Value

A `tfl_ai_collected` (as
[`tfl_ai_collect_answers()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_collect_answers.md))
whose `reports` also have `rtf` (the file made, else `NA`),
`rtf_problem` and `built` (`"built"`, `"kept"` – unchanged since the
last run – or `NA`), invisibly.

## Details

A report is built again only when it changed: its report file, the
study's files (`study.yml`, `spec/data.yml`, `spec/defaults.yml`, its
templates), the ADaM it reads or the packages' versions – else its RTF
(and PNG) of the last run is kept, as `ai/built.csv` says. A report that
passed its checks but could not be built gets a repair
(`ai/repairs/<request>-build.md`) with why, which stays until the
request's reports are built; its RTF (and PNG) of an earlier run are
removed, and `ai/built.csv` keeps why, so that a run of other requests
still says it. A report not built yet (only other requests run) says so
in `ai/status.md`.

When the study's instruction files were made by another tflplanner or
tflspec than the installed one, they are made again first, as
[`tfl_ai_refresh_agents()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_refresh_agents.md)
does (the old ones in `ai/.backup/<stamp>/`), and one line says so; the
requests, decisions and drafts do not change.

## See also

[`tfl_ai_prepare()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_prepare.md),
[`tfl_ai_outputs()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_outputs.md).
