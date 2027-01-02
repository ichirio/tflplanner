# A report's analysis set

The one value the report list, the TOC and step 1 share:
`set_report_population()` writes it on the report's own analysis data,
as step 1's form does: the data that carry the set it had take the new
one (data of another set, a denominator, keep theirs), and the analyses
that read them, or name that set themselves, follow. A report of no set
gets it on its subjects' data – of several, the one `BIGN` counts; its
other data of all subjects, and the analyses with another set of their
own, are named in attribute `left`. A report with no analysis data yet
has the set's made (`adsl_<set>`, attribute `made`), and so has a report
that is in no SPEC file yet, whose analyses move to it. The set is
written where the report's data keeps it: a listing's row (its
`population_id`); in the study's YAML spec, a figure's and a listing's
data (`data: population`), a table's subjects rows or its template's set
argument (never `common:`), and the report's TOC line with it.

## Usage

``` r
set_report_population(x, output_id, population)
```

## Arguments

- x:

  A `tflplanner`.

- output_id:

  The report.

- population:

  A population_id of the study (`NA`: none).

## Value

The `tflplanner`, with attributes `made` (the analysis data added) and
`left`.

## Details

Taking the set off (`NA`) stops, with nothing changed, when it could not
be put back as it was – more than one data or analysis of the report
carry it, or the report has data of another set too: change the set of
each data instead – and when the report's template needs a set.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b703759acd is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b703759acd
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b703759acd/studies
# \donttest{
# (a few seconds: the sample study and its data)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b703759acd/studies/DMY-001-SAMPLE
# the report moves from the safety set to the full analysis set
p <- set_report_population(s$planner, "14.1.1", "FAS")
p$outputs$population[p$outputs$output_id == "14.1.1"]
#> [1] "FAS"
# }
options(old)
```
