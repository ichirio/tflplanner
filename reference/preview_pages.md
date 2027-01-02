# The table as it will print

Plans the report's table from the definition as it stands (saved or not)
and the report's normalized data, and gives its pages – what
[`tflspec::tfl_report()`](https://ichirio.github.io/tflspec/reference/tfl_report.html)
lays out – or an HTML rendering of them.

## Usage

``` r
preview_pages(x, output_id, data)
```

## Arguments

- x:

  An `tflplanner`.

- output_id:

  The report.

- data:

  Its normalized data (`ard_data()`).

## Value

A list of `rtftable` pages.

## Details

With a study's spec, the definition is the report resolved – its
template chain and the study's copy of its series (its stub, cells,
blanks, columns and column header) – planned as its program plans it
([`tflspec::tfl_content_run()`](https://ichirio.github.io/tflspec/reference/tfl_content_run.html),
without its data steps: `data` is normalized); a planner with no spec
plans it from its sheets.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b7043fdcd95 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b7043fdcd95
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b7043fdcd95/studies
# \donttest{
# (a few seconds: it writes the study's spec files)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b7043fdcd95/studies/DMY-001-SAMPLE
s <- save_study(s)
invisible(update_study_ard(s, "14.1.1"))  # the report's ARD, made by its program
ard <- rtfreporter::normalize_ard(study_ard(s, "14.1.1"))
pages <- preview_pages(s$planner, "14.1.1", ard)
head(pages[[1]]$data)
#>                row_label    Placebo Drug A 10 mg Drug A 20 mg      Total
#> 1      Full analysis set  78  (100)    41  (100)    41  (100) 160  (100)
#> 2    Safety analysis set  78  (100)    39 (95.1)    41  (100) 158 (98.8)
#> 3 Efficacy-evaluable set  78  (100)    39 (95.1)    40 (97.6) 157 (98.1)
# }
options(old)
```
