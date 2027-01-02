# Check the definition the way the report programs will read it

Writes the planner's YAML spec to a temporary study folder (as a save
writes it) and reads each report back the way every report program reads
it:
[`tflspec::tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.html),
then
[`tflspec::tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.html)
against the study. (What needs the data – a column the ARD lacks – shows
only when the program runs.)

## Usage

``` r
check_planner(x)
```

## Arguments

- x:

  An `tflplanner`.

## Value

A data frame: `output_id`, `ok`, `message`, one row a report. When the
spec cannot be written or its study does not read, one row `"(spec)"`
with what went wrong.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b706118883c is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b706118883c
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b706118883c/studies
# \donttest{
# (a few seconds: the spec is written and each report read back)
x <- add_output(new_planner(series = "tflspec_v1"), "F-1", type = "figure")
check_planner(x)  # one row a report: ok, and the message when not
#>   output_id   ok message
#> 1       F-1 TRUE        
# }
options(old)
```
