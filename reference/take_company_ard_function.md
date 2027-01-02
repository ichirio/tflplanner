# Replace a study's copy of an ARD function with the company's

The study's file of that function is overwritten with the company's
(when the company's is newer, say). The study's results change only when
its ARD is made again.

## Usage

``` r
take_company_ard_function(study, name, home = tflplanner_home())
```

## Arguments

- study:

  An `rtfstudy`.

- name:

  The function.

- home:

  The tflplanner home.

## Value

The study file's path, invisibly.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b7042a74a2d is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b7042a74a2d
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b7042a74a2d/studies
# \donttest{
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b7042a74a2d/studies/DMY-001-SAMPLE
# a function in the company standards, and a copy of it in the study
s <- new_ard_function(s, "ard_my_mean", where = "company", test = FALSE)
own <- own_ard_functions(s)
dir.create(file.path(s$path, "programs/ard/functions"), showWarnings = FALSE)
file.copy(own$company_file, file.path(s$path, "programs/ard/functions"))
#> [1] TRUE
own_ard_functions(s)[, c("name", "where")]
#>          name where
#> 1 ard_my_mean  both
# the study's copy is overwritten with the company's
take_company_ard_function(s, "ard_my_mean")
# }
options(old)
```
