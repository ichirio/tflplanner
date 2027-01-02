# The company's setup code

The code every program of a study runs first: `setup_code.yml` of the
series the study is made with, with `{STUDY_ID}` filled in. A new study
gets a copy (`programs/company_setup.R`); a later change to the series
does not change a study made before.

## Usage

``` r
setup_code(study_id = NA, study = NULL, series = NULL)
```

## Arguments

- study_id:

  The study's id (`{STUDY_ID}`); `NA` leaves it.

- study:

  A study's folder: the code of its copy of its series.

- series:

  The name of a series
  ([`tflspec::tfl_series_list()`](https://ichirio.github.io/tflspec/reference/tfl_series_list.html)):
  its code. With neither, the code of the series tflspec ships.

## Value

The code, one element per line.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b7068e95768 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b7068e95768
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b7068e95768/studies
setup_code("ABC-1")  # the series' lines, with the study's id in
#> [1] "library(cards)"            "library(dplyr)"           
#> [3] "library(rtfreporter)"      "options(warn = 1)"        
#> [5] "days_per_week <- 7"        "days_per_month <- 30.4375"
#> [7] "days_per_year <- 365.25"  
options(old)
```
