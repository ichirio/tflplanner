# A new, empty study definition

A new, empty study definition

## Usage

``` r
new_planner(study = NULL, series = getOption("tflplanner.series"))
```

## Arguments

- study:

  Named study keys (`rounding`, `output_path`, `program_dir`,
  `treatment`, `sd_missing`).

- series:

  The template series of the study, one of
  [`tflspec::tfl_series_list()`](https://ichirio.github.io/tflspec/reference/tfl_series_list.html)'s
  names (such as `"tflspec_v1"`): a report added without a template
  takes its page and look from it. Default: the option
  `tflplanner.series`; with none, no report can be added.

## Value

An `tflplanner` object.

## Examples

``` r
p <- new_planner(c(rounding = "sas"), series = "tflspec_v1")
p <- add_output(p, "DM", description = "Demographics")
p
#> <tflplanner> 1 report(s): DM
```
