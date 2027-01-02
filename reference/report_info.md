# Where a report's program and RTF go

Where a report's program and RTF go

## Usage

``` r
report_info(x, output_id)
```

## Arguments

- x:

  An `tflplanner`.

- output_id:

  A report id.

## Value

A list: `type`, `program` (file name, with `.R`), `file` (the RTF,
joined to `output_path`).

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b706459e7dc is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b706459e7dc
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b706459e7dc/studies
# \donttest{
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b706459e7dc/studies/DMY-001-SAMPLE
report_info(s$planner, "14.1.1")  # the program and the RTF of a report
#> $type
#> [1] "table"
#> 
#> $program
#> [1] "14.1.1.R"
#> 
#> $file
#> [1] "output/tfl/14.1.1.rtf"
#> 
# }
options(old)
```
