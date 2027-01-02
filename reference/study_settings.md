# The study's settings

The same as the Study tab: `study_settings()` gives the study's rounding
(`"sas"` or `"r"`), treatment variable, the two words reports' headers
say (`{COMPANY}`, `{ANALYSIS_TYPE}`), and the font, its language and its
size in points. `set_study_settings()` changes those given; one given as
`NA` or `""` is cleared (the report writer's own again), one not given
stays as it is. `copy_company_cells()` copies the cell statistics of the
company standard to the study's (the tab's "Copy from the company
standard"). The edit is in the planner as it is open;
[`save_study()`](https://ichirio.github.io/tflplanner/reference/save_study.md)
writes it.

## Usage

``` r
study_settings(x)

set_study_settings(
  x,
  rounding = NULL,
  treatment = NULL,
  company = NULL,
  analysis_type = NULL,
  font = NULL,
  font_lang = NULL,
  font_size = NULL
)

copy_company_cells(x, keys = NULL)
```

## Arguments

- x:

  A `tflplanner`.

- rounding:

  `"sas"` or `"r"`.

- treatment:

  The treatment variable's name (`"TRT01P"`).

- company, analysis_type:

  The words for `{COMPANY}` and `{ANALYSIS_TYPE}`.

- font:

  The font family (`"Courier New"`).

- font_lang:

  The font by script (`"latin = Courier New | east_asian = MS Mincho"`).

- font_size:

  The font size in points (`9`).

- keys:

  For `copy_company_cells()`: the items to copy, as the tab's list names
  them (`"default"`, `"categorical"`, `"continuous:<row>"`); `NULL` (the
  default): every item that differs.

## Value

`study_settings()`: a named character vector (`NA`: not set); the
others: the `tflplanner`.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b701a80afb is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b701a80afb
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b701a80afb/studies
# \donttest{
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b701a80afb/studies/DMY-001-SAMPLE
p <- set_study_settings(s$planner, rounding = "r", company = "Acme Pharma",
                        font = "Courier New", font_size = 9)
study_settings(p)
#>         rounding        treatment          company    analysis_type 
#>              "r"               NA    "Acme Pharma" "Final Analysis" 
#>             font        font_lang        font_size 
#>    "Courier New"               NA              "9" 
# }
options(old)
```
