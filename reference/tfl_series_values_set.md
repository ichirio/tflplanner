# Change a series's values in a study's copy

`tfl_series_values_set()` writes `values:` in the study's copy of a
series's `series.yml` (`<study_dir>/spec/series/<series>/series.yml`,
made by
[`tfl_copy_templates()`](https://ichirio.github.io/tflplanner/reference/tfl_copy_templates.md)):
each value given is set, and a `NULL` value removes its key. The rest of
the file is kept as it is, its comments too (a `values:` written in flow
style, `values: {...}`, is written again in block style, its tags kept).
A template's `!series K` reads the study's value from there.

## Usage

``` r
tfl_series_values_set(study_dir, series, values)
```

## Arguments

- study_dir:

  The study folder (holds `study.yml` and `spec/`).

- series:

  The series's name.

- values:

  A named list: the values to set; `NULL` for a key removes it.

## Value

The `series.yml` path, invisibly.

## See also

[`tfl_copy_templates()`](https://ichirio.github.io/tflplanner/reference/tfl_copy_templates.md),
[`tflspec::tfl_series_read()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.html)

## Examples

``` r
study <- tempfile("study")
dir.create(study)
invisible(tfl_copy_templates(study, "tflspec_v1/t_hierarchy"))
tfl_series_values_set(study, "tflspec_v1",
                      list(any_row_label = "Subjects with at least one TEAE"))
f <- file.path(study, "spec", "series", "tflspec_v1", "series.yml")
yaml::read_yaml(f)$values$any_row_label
#> [1] "Subjects with at least one TEAE"
unlink(study, recursive = TRUE)
```
