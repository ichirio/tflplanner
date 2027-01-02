# Add the sample study

Copies tflplanner's sample study into a studies folder and registers it:
the fictional study DMY-001 of Example Pharma (Placebo, Drug A 10 mg and
Drug A 20 mg), finished. It holds the SPEC of about thirty reports –
tables, figures and listings of the subjects, efficacy and safety,
nearly every one made with a template of the series, so each shows how
its template is used – the ADaM data, the study's copy of the template
series, and the results of one official run of every report, so the
study opens with its reports made and current. The reports the AI
sample's table of contents asks for
([`create_ai_sample_study()`](https://ichirio.github.io/tflplanner/reference/create_ai_sample_study.md))
are all among them; the study's `README.md` says under which number. The
page footers of those results show a fixed time (24Dec2026 09:00, on
purpose: a rebuild of the results without a change gives the same
files); the Runs tab shows the time the study was made. Changing a
report's SPEC marks that report, and no other, to be made again.

## Usage

``` r
create_sample_study(
  root = studies_root(home),
  run = TRUE,
  study_id = .sample_id,
  title = NULL,
  compound = NULL,
  phase = NULL,
  description = NULL,
  short_title = NULL,
  home = tflplanner_home()
)
```

## Arguments

- root:

  The studies folder (default: where new studies go, see
  [`setup_tflplanner()`](https://ichirio.github.io/tflplanner/reference/setup_tflplanner.md)).

- run:

  Put the results of the reports in place (default), or leave the study
  with none.

- study_id:

  The new study's ID (default `DMY-001-SAMPLE`).

- title, short_title, compound, phase, description:

  The study's fields; `NULL` keeps the sample's.

- home:

  tflplanner's home.

## Value

The study, invisibly.

## Details

With `run = FALSE` the study is made without its results: the SPEC and
the data only, every report still to be run
([`run_batch()`](https://ichirio.github.io/tflplanner/reference/run_batch.md)).
[`setup_tflplanner()`](https://ichirio.github.io/tflplanner/reference/setup_tflplanner.md)`(sample = TRUE)`
adds the sample at setup, and the app's *New study* dialog under a study
ID of your own. The data are SAS transport files, so this needs the
haven package.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b70547e3676 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b70547e3676
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b70547e3676/studies
# \donttest{
# (a few seconds: it writes the study's spec files and data)
s <- create_sample_study(run = FALSE)  # run = TRUE puts its results in too
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b70547e3676/studies/DMY-001-SAMPLE
list_studies()
#>         study_id
#> 1 DMY-001-SAMPLE
#>                                                                  title
#> 1 A Phase 2 Study of Drug A in Patients With Solid Tumours (fictional)
#>   short_title compound phase               saved
#> 1        <NA>   Drug A     2 2027-01-02 06:26:40
#>                                                                 path folder
#> 1 /tmp/RtmpxZQdY1/tflplanner-home1b70547e3676/studies/DMY-001-SAMPLE   TRUE
#>   description reports analyses saved_with   old
#> 1        <NA>      37       99 0.0.2.9286 FALSE
# }
options(old)
```
