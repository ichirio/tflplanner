# tflspec_v1: tflspec's own series of templates

A series is one folder of template SPECs, the version in its name
(`tflspec_v1`); a company series is a copy of it under a new name, then changed.

- `series.yml`: the common file: `name`, `label`, `released`, `needs`, `fixes` and `values:`.
- `templates/<name>.yml`: one template each; a report names it `tflspec_v1/<name>`.
- `R/`: the series' own R functions (`package: tflspecv1` in `series.yml`), below.
- The part SPEC files, the series' standards (canon 12-12): `options.yml` (the
  company's tokens), `ard_methods.yml`, `ard_statistics.yml`, `code_templates.yml`
  and `setup_code.yml`. tflspec has no standards of its own: with no study it reads
  these through the series' folder (`tflspec::tfl_series_dir("tflspec_v1")`), and a
  study reads its copy's; a part its copy has not is an error naming the file.

`!series <key>` in a template reads `values: <key>` of the `series.yml` read.

A study does not read this folder. tflplanner's `tflplanner::tfl_copy_templates()`
copies the whole series (`series.yml`, every template and the part files) into
`<study>/spec/series/tflspec_v1/`, and the study reads only its copy. The study
changes a template by editing its copy, and a value in its copy's `values:`
(`tflplanner::tfl_series_values_set()`). When this folder changes (a new tflspec),
tflplanner's `tfl_template_status()`, `tfl_template_diff()` and
`tfl_recopy_templates()` list, show and copy the changes again.

A template is written like a report SPEC (`data:` rows, `analysis:` items with `method:`, `content:`, `page:`)
plus a `params:` block: argument definitions in the schema's shape (`type`, `input`,
`choices`, `default`, `step`, `tier`, `description`). Each `"{name}"` is filled from a param.

## Functions (R/)

A series may bring R functions of its own (tflspec#1096). Any R works: a
function becomes a card once its roxygen has a `@section tflspec:` (its
definition in the function dictionary), and a study's `study_setup.R`
loads them from its copy's `R/`. The functions here are samples of such
definitions, each with a template that calls it:

| Function | Kind | Its sample template | The template to use |
|---|---|---|---|
| `sample_dm_ard_rows()` | analysis (a definition table, one row an analysis variable) | `sample_dm_rows`, `sample_dm_fn` | `t_summary` |
| `sample_dm_table()` | content (the whole table's plan) | `sample_dm_fn` | `t_summary` |
| `sample_shift_ard()` | analysis (conditions, one row an analysis) | `sample_shift_fn` | `t_shift` |
| `sample_km_plot()` | content (the whole figure) | `sample_km_fn` | `f_km` |
| `sample_km_legend_theme()` | a part (one card among cards) | `sample_km_hybrid` | `f_km` |

Each gives the same output as the template to use. The templates use
cards by default: the program generated from cards shows what it does to
an R programmer, where a function's program shows only its call. A company
deletes what it does not need from its copy (and renames `package:`). The
same demographics in three forms: `system.file("examples",
"dm-three-forms", package = "tflspec")`.

A function that a data row's `then:` calls and that adds no column (it checks,
reorders or drops records) says so in the comment right above its definition:
`# adds-no-column: <a few words>`. The review's check of the columns against the
data then reads past it; without the line it leaves the analyses on that data
out of the check.
