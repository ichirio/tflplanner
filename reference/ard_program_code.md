# The ARD programs of a study

`ard_program_code()` is one output's program,
`programs/ard/<output_id>.R`. It sources the study's setup
(`programs/study_setup.R`, see
[`study_setup_code()`](https://ichirio.github.io/tflplanner/reference/study_setup_code.md)),
whose ARD section holds cards, the statistics tflplanner computes
([`tflspec::tfl_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_ard_statistics.html),
the company standards' catalog), the stat_fmt formats, and the option
that makes `save_ard()` (the study's `programs/study_helpers.R`, see
[`study_helpers_code()`](https://ichirio.github.io/tflplanner/reference/study_helpers_code.md))
record the study setup each ARD was built with. `ard_autoexec_code()` is
`programs/ard/autoexec_ard.R`, which runs them from the study folder –
all, or the ones named (`Rscript programs/ard/autoexec_ard.R T-14-1-1`)
– each in its own R process with its log in `logs/ard/`.

## Usage

``` r
ard_program_code(
  spec,
  output_id,
  date = Sys.Date(),
  dir = ".",
  codelists = NULL
)

ard_autoexec_code(spec, date = Sys.Date())
```

## Arguments

- spec:

  An
  [`tflspec::tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.html).

- output_id:

  The output.

- date:

  The date stamped in the banner.

- dir:

  The study folder: the fingerprint recorded with the ARD reads the
  study's own analysis functions (its key `source`) from it.

- codelists:

  The reports' code lists (the table definition's `codelists` sheet,
  every row a report's), or `NULL`: each column the report's analyses
  read that its code lists list becomes a factor in their order before
  the analyses, so the ARD keeps the order and counts a value no record
  has (0)
  ([`tflspec::tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.html)).
  They are part of the fingerprint.

## Value

The code, one element per line.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b701ff0288f is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b701ff0288f
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b701ff0288f/studies
# \donttest{
# (a few seconds: it makes the sample study)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b701ff0288f/studies/DMY-001-SAMPLE
spec <- tflspec::tfl_ard_spec(s$planner$ard)
head(ard_program_code(spec, spec$analyses$output_id[1]), 12)
#>  [1] "# ============================================================================"
#>  [2] "#  Program    : programs/ard/14.1.1.R"                                         
#>  [3] "#  Output     : 14.1.1 -> output/ard/report/14.1.1.rds"                        
#>  [4] "#  Analyses   : BIGN (Subjects per group), SETS (Subjects in each analysis"    
#>  [5] "#               set)"                                                          
#>  [6] "#  Generated  : tflplanner 0.0.2.9286, 2027-01-02"                             
#>  [7] "# ============================================================================"
#>  [8] ""                                                                              
#>  [9] "stopifnot(\"run it from the study folder\" = file.exists(\"study.yml\"))"      
#> [10] "# this run of the program: the study's setup runs once in it"                  
#> [11] "options(tflplanner.run = basename(tempfile(\"run\")))"                         
#> [12] "source(\"programs/study_setup.R\")"                                            
# }
options(old)
```
