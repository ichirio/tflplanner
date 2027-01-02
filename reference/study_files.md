# Files in a study folder

Files in a study folder

## Usage

``` r
study_files(study, folder = "data")
```

## Arguments

- study:

  An `rtfstudy`.

- folder:

  A folder of
  [`study_layout()`](https://ichirio.github.io/tflplanner/reference/study_layout.md)
  (`"adam"`, `"tfl"`, ...), or `"data"` for all three data folders.

## Value

A data frame: `folder`, `file`, `size_kb`, `modified`, `path`.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b7057685ce3 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b7057685ce3
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b7057685ce3/studies
# \donttest{
# (a few seconds: the sample study and its data)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b7057685ce3/studies/DMY-001-SAMPLE
head(study_files(s)[, c("folder", "file", "size_kb")])
#>      folder      file size_kb
#> 1 data/adam  adae.xpt   270.1
#> 2 data/adam  adlb.xpt  1920.1
#> 3 data/adam  adpc.xpt    61.0
#> 4 data/adam  adrs.xpt    30.2
#> 5 data/adam  adsl.xpt    96.7
#> 6 data/adam adtte.xpt   178.0
# }
options(old)
```
