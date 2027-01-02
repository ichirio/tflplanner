# The functions a study's programs call

`programs/study_helpers.R`: the code of the functions the generated
programs call as they run – `set_levels()` (a report's code lists on its
data: each listed column a factor in the list's order, its values the
labels; a value not listed stops the program), `tag_ard()`, `fmt_ard()`,
`fmt_pvalue()`, `keep_stats()` and `save_ard()` – as tflspec gives them
([`tflspec::tfl_helpers_code()`](https://ichirio.github.io/tflspec/reference/tfl_helpers_code.html)).
The study's setup sources it, so its programs do not call tflspec for
these. They still need tflspec to run in some cases: a report that reads
an imported ARD calls
[`tflspec::tfl_read_ard()`](https://ichirio.github.io/tflspec/reference/tfl_read_ard.html),
and a KM curve or forest plot calls tflspec's `km_curves()` or
`forest_hr()`. Saving the study writes it again when tflspec's have
changed (one edited by hand is copied to `programs/.edited/` first).

## Usage

``` r
study_helpers_code(date = Sys.Date())
```

## Arguments

- date:

  The date stamped in the banner.

## Value

The code, one element per line.

## Examples

``` r
# the functions the study's programs call
code <- study_helpers_code()
head(code)
#> [1] "# ============================================================================"
#> [2] "#  Program    : programs/study_helpers.R"                                      
#> [3] "#  The functions the study's programs call: the code lists on a data,"         
#> [4] "#  the ARD's ids and formats, the study ARD.  The study's setup sources it."   
#> [5] "#  Generated  : tflplanner 0.0.2.9286 (tflspec 0.0.24.9239), 2027-01-02"       
#> [6] "# ============================================================================"
```
