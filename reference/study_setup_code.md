# The study's setup programs

Every ARD, report and figure program of a study starts with its setup:
each sources `programs/study_setup.R` first (a figure's then
`programs/tfl/fig_setup.R`, which sources it too). The study's setup is
three files, run in this order:

## Usage

``` r
study_setup_code(
  meta,
  date = Sys.Date(),
  study = NULL,
  ard = NULL,
  setup = NA_character_
)

company_setup_code(meta, date = Sys.Date(), study = NULL, series = NULL)
```

## Arguments

- meta:

  The study's fields (`study_id`, `title`, ...), as an `rtfstudy`'s
  `meta`.

- date:

  The date the banner says it was generated (or, for the company's code,
  copied).

- study:

  The study's spec
  ([`tflspec::tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.html)),
  or a table / report spec of the sheets, whose rounding, data, font,
  tokens, header and footer `study_setup.R` sets; `NULL` (the default):
  none.

- ard:

  The study's ARD definition
  ([`tflspec::tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.html)):
  the ARD section; `NULL`: none.

- setup:

  The study's setup code (the study's "Setup code"), written once after
  the company's code; `NA`: none.

- series:

  For the company's code: the name of the series it is copied from. With
  `study`, a study's folder, it is that study's copy of its series; with
  neither, the series tflspec ships
  ([`setup_code()`](https://ichirio.github.io/tflplanner/reference/setup_code.md)).

## Value

The program, one element per line.

## Details

1.  `programs/company_setup.R`, the company's code:
    [`setup_code()`](https://ichirio.github.io/tflplanner/reference/setup_code.md),
    copied when the study is made (`company_setup_code()`; its first
    line says when, and which series). It is the study's after that:
    tflplanner never writes it again.

2.  `programs/study_setup.R` (`study_setup_code()`), written by
    tflplanner on every save – do not edit it: the study's folders
    ([`study_layout()`](https://ichirio.github.io/tflplanner/reference/study_layout.md):
    `path_adam`, `path_sdtm` ...), what it is (`study_id`,
    `study_title`, `study_short_title`, `study_compound`, `study_phase`,
    `study_description` from `study.yml`), the study's setup code, its
    rounding and data
    ([`tflspec::tfl_study_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_study_setup_code.html)),
    and the helpers
    ([`study_helpers_code()`](https://ichirio.github.io/tflplanner/reference/study_helpers_code.md))
    – its common section –; the ARD programs' packages, statistics and
    formats (its ARD section, from the ARD definition and the company's
    ARD catalogs); the reports' font, tokens, header and footer,
    `record_report()` and the checks of a report's own code (its page
    section)
    ([`tflspec::tfl_setup_program()`](https://ichirio.github.io/tflspec/reference/tfl_setup_program.html)).
    It runs the other two: the company's first, the user's last. An ARD
    records the md5 of its common and ARD sections, a report the whole
    file's: a change of the page does not mark the ARDs outdated.

3.  `programs/study_user.R`, the study's own code; tflplanner never
    writes it again.

`study_setup.R` runs once per program run: every ARD and report program
sets the option `tflplanner.run` (a token of this run) when it starts
and clears it at its end, and a figure report, which sources the study's
setup twice (itself, and through `fig_setup.R`), runs it once, so the
company's code and the user's run once and what the user's sets stays.
The program run again (in the same R or not) runs it again, as does
another study folder; the setup sourced without a program's run (by
hand, the Plot Designer) runs each time. `rm(.tfl_free_ran)` runs it
again by hand. A `study_setup.R` edited by hand is written again on the
next save, the edited one first put in `programs/.edited/`.

A study made before has one `study_setup.R` of three marked parts. Its
first save splits it: part 1 to `company_setup.R` and part 3 to
`study_user.R`, byte for byte, and `study_setup.R` is written new (the
old one kept in `programs/.edited/`). When its marker lines are missing
or repeated, its part 2 was edited, or `company_setup.R` or
`study_user.R` is there already with other content, nothing is
converted: the old file stays as it is and runs, a copy goes to
`programs/.edited/`, and the save says why.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b704b2bce8e is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b704b2bce8e
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b704b2bce8e/studies
meta <- list(study_id = "ABC-1", title = "A study of Drug X")
head(study_setup_code(meta), 12)
#>  [1] "# ============================================================================"
#>  [2] "#  Program    : programs/study_setup.R"                                        
#>  [3] "#  What every ARD and report program of the study starts with (fig_setup.R"    
#>  [4] "#  sources it too).  tflplanner writes it on every save: do not edit it."      
#>  [5] "#  The company's code is in company_setup.R and yours in study_user.R:"        
#>  [6] "#  this file runs them, the company's first and yours last."                   
#>  [7] "#  Its sections: common (every program), ARD (the ARD programs), page"         
#>  [8] "#  (the report programs).  An ARD records the md5 of the common and ARD"       
#>  [9] "#  sections, a report the whole file's."                                       
#> [10] "#  Generated  : tflplanner 0.0.2.9286, 2027-01-02"                             
#> [11] "# ============================================================================"
#> [12] ""                                                                              
company_setup_code(meta)
#>  [1] "# The company's code (programs/company_setup.R): copied from the company"       
#>  [2] "# standards (series tflspec_v1) on 2027-01-02.  The study's own now: tflplanner"
#>  [3] "# never writes it again.  Every program runs it first (study_setup.R)."         
#>  [4] ""                                                                               
#>  [5] "library(cards)"                                                                 
#>  [6] "library(dplyr)"                                                                 
#>  [7] "library(rtfreporter)"                                                           
#>  [8] "options(warn = 1)"                                                              
#>  [9] "days_per_week <- 7"                                                             
#> [10] "days_per_month <- 30.4375"                                                      
#> [11] "days_per_year <- 365.25"                                                        
options(old)
```
