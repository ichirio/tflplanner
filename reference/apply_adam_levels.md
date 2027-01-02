# The study's ADaM levels: apply a define.xml or a Define Spec, or clear them

The same as the Data tab's ADaM levels: `apply_adam_levels()` reads a
define.xml or a Define Spec (.xls, .xlsx) and puts its code lists'
levels into the study (kept as `spec/adam_meta/<source>.yml`, copied
into `defaults.yml`'s `adam_meta:`; the study's `adam_levels` settings
say which file and when); `clear_adam_levels()` takes the choice away,
so that no levels are applied. The edit is in the study as it is open;
[`save_study()`](https://ichirio.github.io/tflplanner/reference/save_study.md)
writes it to the files.

## Usage

``` r
apply_adam_levels(study, file)

clear_adam_levels(study)
```

## Arguments

- study:

  A study
  ([`open_study()`](https://ichirio.github.io/tflplanner/reference/create_study.md),
  [`create_study()`](https://ichirio.github.io/tflplanner/reference/create_study.md)).

- file:

  The define.xml or Define Spec: a path, or one relative to the study's
  folder.

## Value

The study, with the levels applied or cleared (not saved).

## See also

[`save_study()`](https://ichirio.github.io/tflplanner/reference/save_study.md)

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b7037e245da is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b7037e245da
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b7037e245da/studies
# \donttest{
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b7037e245da/studies/DMY-001-SAMPLE
def <- system.file("extdata", "define", "define.xml", package = "tflspec")
if (nzchar(def)) {
  s <- apply_adam_levels(s, def)  # the levels of the define.xml
  s <- clear_adam_levels(s)       # and none again
}
# }
options(old)
```
