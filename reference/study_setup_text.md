# The setup code every report runs first

The Study tab's "Setup code every report runs first (library(), common
data)": `study_setup_text()` gives the code (`NA`: none) and
`set_study_setup_text()` sets it; `NA` or blank clears it. The subject
key and the study's own ARD functions' R files are the study ARD rows:
`ard_rows(x, "study")` and
[`set_ard_rows()`](https://ichirio.github.io/tflplanner/reference/ard_rows.md).

## Usage

``` r
study_setup_text(x)

set_study_setup_text(x, code)
```

## Arguments

- x:

  A `tflplanner`.

- code:

  The R code, as one text.

## Value

`study_setup_text()`: the text or `NA`; `set_study_setup_text()`: the
`tflplanner`.

## Examples

``` r
x <- set_study_setup_text(new_planner(series = "tflspec_v1"), "library(dplyr)")
study_setup_text(x)
#> [1] "library(dplyr)"
```
