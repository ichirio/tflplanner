# The rows of a listing, as they will print

Runs a listing's data part (`data_lines()`) from the study folder and
gives its first pages, for a preview.

## Usage

``` r
preview_listing(study, output_id)
```

## Arguments

- study:

  An `rtfstudy`.

- output_id:

  The listing.

## Value

A list of `rtftable` pages.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b7052b1fac1 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b7052b1fac1
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b7052b1fac1/studies
# \donttest{
# (a few seconds: it runs the listing's data part)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b7052b1fac1/studies/DMY-001-SAMPLE
# runs the listing's data part in a fresh R process
pages <- preview_listing(s, "16.2.7")
#> 
#> Attaching package: ‘dplyr’
#> The following objects are masked from ‘package:stats’:
#> 
#>     filter, lag
#> The following objects are masked from ‘package:base’:
#> 
#>     intersect, setdiff, setequal, union
length(pages)
#> [1] 7
# }
options(old)
```
