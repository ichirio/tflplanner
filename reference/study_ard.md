# One report's ARD, wherever it comes from

The rows a report's table reads: from the ARD taken in when the report
row says `ard_source = import:<file>`, else from the report's ARD its
ARD definition makes (its own file, `output/ard/report/<id>.rds`). The
id columns are dropped, as
[`tflspec::tfl_ard_for()`](https://ichirio.github.io/tflspec/reference/tfl_ard_for.html)
does.

## Usage

``` r
study_ard(study, output_id)
```

## Arguments

- study:

  An `rtfstudy`.

- output_id:

  The report.

## Value

The ARD, or `NULL` when there is none yet.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b7060a4dfa is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b7060a4dfa
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b7060a4dfa/studies
# \donttest{
# (a few seconds: it writes and runs the ARD program)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b7060a4dfa/studies/DMY-001-SAMPLE
s <- save_study(s)
update_study_ard(s, "14.1.2")$ok  # makes the report's rows of the study ARD
#> [1] TRUE
head(study_ard(s, "14.1.2"), 3)
#> # An ARD data frame: 3 × 12
#>   group1 group1_level variable variable_level context stat_name    stat stat_fmt
#>   <chr>  <list>       <chr>    <list>         <chr>   <chr>      <list> <list>  
#> 1 NA     <NULL>       TRT01P   Placebo        tabula… n          78     78      
#> 2 NA     <NULL>       TRT01P   Placebo        tabula… N         160     160     
#> 3 NA     <NULL>       TRT01P   Placebo        tabula… p           0.488 48.8    
#> # ℹ 4 more variables: stat_label <chr>, fmt_fun <list>, warning <list>,
#> #   error <list>
# }
options(old)
```
