# Copy the templates a study uses into the study

A study reads its templates from its own copy, never from the source
folders (the company's series and tflspec's own,
[`tflspec::tfl_series_dir()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.html)).
`tfl_copy_templates()` copies a series's `series.yml` (once) and each
template asked for, whole, into
`<study_dir>/spec/series/<series>/series.yml` and
`<study_dir>/spec/series/<series>/templates/<name>.yml`, and records in
`<study_dir>/spec/series/<series>/copied.yml` (written by these
functions only) where each file came from (the source folder, `package`,
`user`, `dir` or `option`, and tflspec's version for the package's
series), when, and its md5. It never overwrites a file the study has.

## Usage

``` r
tfl_copy_templates(
  study_dir,
  templates = NULL,
  as = NULL,
  dir = NULL,
  series = NULL
)

tfl_template_status(study_dir, dir = NULL)

tfl_template_diff(study_dir, template)

tfl_recopy_templates(study_dir, templates)
```

## Arguments

- study_dir:

  The study folder (holds `study.yml` and `spec/`).

- templates:

  Template ids, `"<series>/<name>"` (and, to `tfl_recopy_templates()`, a
  part file's or the series' own file's, `"<series>/series.yml"`, as
  `tfl_template_status()` names it). `NULL` (`tfl_copy_templates()`):
  every template the report SPECs (`spec/outputs/*.yml`) name that the
  study has not copied yet; with `series`, none.

- as:

  A new name for the copy (one template only, not with `series`): a
  template of this study only.

- dir:

  A folder (or folders) of series, looked in first for the source, as
  [`tflspec::tfl_series_dir()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.html)
  does.

- series:

  Series names (`"tflspec_v1"`): each is copied whole, its `series.yml`,
  its R files and all its templates. `NULL`: none.

- template:

  One template id, `"<series>/<name>"` (or an R file's,
  `"<series>/R/<file>.R"`, a part file's, or `"<series>/series.yml"`).

## Value

`tfl_copy_templates()` and `tfl_recopy_templates()`: a data frame, one
row a file – `series`, `template` (the copy's name; `NA` for
`series.yml`; `R/<file>.R` for one of the series' R files; the file's
name for a part file, `ard_methods.yml`), `file` (the study's copy),
`from` (the source file), `md5` (the copy's) and `status` (`"copied"` or
`"present"`, already in the study and left as it is; `"recopied"`).

`tfl_template_status()`: a data frame, one row a copied file – `series`,
`template` (`series.yml` for the series' own file, `R/<file>.R` for an R
file, the file's name for a part file: `series` and `template` make the
id the other functions take), `file`, `from`, `copied_at` and `status`:
`"same"`, `"source_changed"` (the source's md5 differs from
`copied.yml`), `"study_changed"` (the copy's md5 differs from
`copied.yml`), `"both_changed"` or `"source_missing"`.

`tfl_template_diff()`: the lines of the copy against the current source,
in unified style: `"--- copy"`, `"+++ source"`, then each line starting
with `" "` (in both), `"-"` (the copy's only) or `"+"` (the source's
only).

## Details

A series with R functions of its own (`R/` beside its `series.yml`, or
`../R` when `series.yml` is in a package source's `inst/`: the functions
its templates' cards call,
[`tflspec::tfl_series_read()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.html))
has them copied with its `series.yml`, each R file whole, into
`<study_dir>/spec/series/<series>/R/`, and recorded the same way (the
key `R/<file>.R`); the study's programs
[`source()`](https://rdrr.io/r/base/source.html) that copy. They are
copied only with a `series.yml` that names the series' `package:` (the
one copied, or the study's copy already there): a study whose copy of
`series.yml` names none keeps its copy as it is, with no `R/`. A series
installed as a package has no R files there: its functions are called
from the package, and nothing is copied.

A company series holds its part SPEC files beside its `series.yml`
(`options.yml`, `ard_methods.yml`, `ard_statistics.yml`,
`code_templates.yml`, `setup_code.yml`: tflspec's part files, and the
company standards' workbook `company_standards.xlsx`, each as it is).
Each one it has is copied with its `series.yml`, whole, into
`<study_dir>/spec/series/<series>/`, and recorded the same way (the key
is the file's name). While the study is open, tflplanner reads the ARD
methods, the ARD statistics, the code templates and the settings
(`listing_type`) from that copy (the built-in ones when the copy has
none), not from the company standards.

With `series`, it copies each series named whole: its `series.yml`, its
R files and every template in its `templates/` folder, from the same
source and with the same record as one template. Files the study has
already are kept as they are (`"present"`). `series` and `templates`
together copy both (each file once); with `series` and no `templates`,
no other template is copied.

The study changes a template by editing its copy, and a series's values
in its copy's `values:`
([`tfl_series_values_set()`](https://ichirio.github.io/tflplanner/reference/tfl_series_values_set.md)).
A report SPEC names a template as
`template: name: tflspec_v1/t_summary`; a report that names a template
the study has not copied stops (in tflspec), with the call that copies
it. With `as`, a template is copied under a new name: a template of this
study only (`copied.yml` keeps the original's name).

When a source changes, `tfl_template_status()` lists each copied file's
state, `tfl_template_diff()` shows a copy's lines against its source,
and `tfl_recopy_templates()` copies the chosen templates again (the
study's own edits of them are replaced, with a warning; the file as it
was is kept under `spec/.backup/`). An R file is named as they list it,
`"<series>/R/<file>.R"`.

## See also

[`tfl_series_values_set()`](https://ichirio.github.io/tflplanner/reference/tfl_series_values_set.md),
[`tflspec::tfl_template_resolve()`](https://ichirio.github.io/tflspec/reference/tfl_template_resolve.html),
[`tflspec::tfl_series_list()`](https://ichirio.github.io/tflspec/reference/tfl_series_list.html)

## Examples

``` r
study <- tempfile("study")
dir.create(file.path(study, "spec", "outputs"), recursive = TRUE)
writeLines(c("id: T-1", "kind: table", "template:", "  name: tflspec_v1/t_summary",
             "  by: TRT01A", "  continuous: [AGE]"),
           file.path(study, "spec", "outputs", "T-1.yml"))
tfl_copy_templates(study)[, c("series", "template", "status")]
#>        series                   template status
#> 1  tflspec_v1                       <NA> copied
#> 2  tflspec_v1     R/sample_dm_ard_rows.R copied
#> 3  tflspec_v1        R/sample_dm_table.R copied
#> 4  tflspec_v1 R/sample_km_legend_theme.R copied
#> 5  tflspec_v1         R/sample_km_plot.R copied
#> 6  tflspec_v1       R/sample_shift_ard.R copied
#> 7  tflspec_v1                options.yml copied
#> 8  tflspec_v1            ard_methods.yml copied
#> 9  tflspec_v1         ard_statistics.yml copied
#> 10 tflspec_v1         code_templates.yml copied
#> 11 tflspec_v1             setup_code.yml copied
#> 12 tflspec_v1                  t_summary copied
#> 13 tflspec_v1              page_standard copied
#> 14 tflspec_v1                style_table copied
tfl_copy_templates(study, "tflspec_v1/t_summary", as = "summary_wide")$status
#>  [1] "present" "present" "present" "present" "present" "present" "present"
#>  [8] "present" "present" "present" "present" "copied"  "present" "present"
tfl_template_status(study)[, c("template", "status")]
#>                      template status
#> 1                  series.yml   same
#> 2      R/sample_dm_ard_rows.R   same
#> 3         R/sample_dm_table.R   same
#> 4  R/sample_km_legend_theme.R   same
#> 5          R/sample_km_plot.R   same
#> 6        R/sample_shift_ard.R   same
#> 7             ard_methods.yml   same
#> 8          ard_statistics.yml   same
#> 9          code_templates.yml   same
#> 10                options.yml   same
#> 11             setup_code.yml   same
#> 12              page_standard   same
#> 13                style_table   same
#> 14               summary_wide   same
#> 15                  t_summary   same

# a whole series; the files the study has already are kept
table(tfl_copy_templates(study, series = "tflspec_v1")$status)
#> 
#>  copied present 
#>      35      14 

# the study edits its copy; the copy now differs from the source
f <- file.path(study, "spec", "series", "tflspec_v1", "templates", "t_summary.yml")
writeLines(c(readLines(f), "# the study's note"), f)
tfl_template_status(study)$status
#>  [1] "same"          "same"          "same"          "same"         
#>  [5] "same"          "same"          "same"          "same"         
#>  [9] "same"          "same"          "same"          "same"         
#> [13] "same"          "same"          "same"          "same"         
#> [17] "same"          "same"          "same"          "same"         
#> [21] "same"          "same"          "same"          "same"         
#> [25] "same"          "same"          "same"          "same"         
#> [29] "same"          "same"          "same"          "same"         
#> [33] "same"          "same"          "same"          "same"         
#> [37] "same"          "same"          "same"          "same"         
#> [41] "same"          "same"          "same"          "same"         
#> [45] "same"          "same"          "same"          "study_changed"
#> [49] "same"          "same"         
tail(tfl_template_diff(study, "tflspec_v1/t_summary"), 2)
#> [1] "   footnotes: ~"     "-# the study's note"
suppressWarnings(tfl_recopy_templates(study, "tflspec_v1/t_summary"))$status
#> [1] "recopied"
unlink(study, recursive = TRUE)
```
