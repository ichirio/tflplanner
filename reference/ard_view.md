# An ARD as a plain table to read

An ARD as a plain table to read

## Usage

``` r
ard_view(ard)
```

## Arguments

- ard:

  An ARD.

## Value

A data frame of text: the ids, the groups, the variable and its level,
the context, the statistic's name, label and value.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b70582720dd is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b70582720dd
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b70582720dd/studies
# \donttest{
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b70582720dd/studies/DMY-001-SAMPLE
s <- save_study(s)
r <- run_ard(s, "14.1.2")
head(ard_view(r$ard), 3)  # the ARD as a plain table of text
#>   output_id analysis_id group1 group1_level variable variable_level  context
#> 1    14.1.2        BIGN                       TRT01P        Placebo tabulate
#> 2    14.1.2        BIGN                       TRT01P        Placebo tabulate
#> 3    14.1.2        BIGN                       TRT01P        Placebo tabulate
#>   stat_name stat_label   stat stat_fmt
#> 1         n          n     78       78
#> 2         N          N    160      160
#> 3         p          % 0.4875     48.8
# }
options(old)
```
