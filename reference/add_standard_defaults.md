# Add the company's study defaults a study lacks

For a study made without them (before a new empty study started from the
company standards): its tokens, and the names of its reports' files and
programs, are the company's when it has none, and its analysis sets and
data catalog get the company's they do not have (by id). Nothing already
there is changed. The company's look (header, footer, cells, layout ...)
is not added: a study's look is its copy of its series.

## Usage

``` r
add_standard_defaults(x, study_id)
```

## Arguments

- x:

  A `tflplanner`.

- study_id:

  The study's id (`{STUDY_ID}` in the defaults).

## Value

The `tflplanner`, with attribute `added` (the parts added to).

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b70117d5eee is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b70117d5eee
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b70117d5eee/studies
x <- add_standard_defaults(new_planner(series = "tflspec_v1"), "STUDY-1")
# the parts that got the company's defaults
attr(x, "added")
#> [1] "tokens"      "report"      "populations" "datasets"   
options(old)
```
