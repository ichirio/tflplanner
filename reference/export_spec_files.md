# Copy the definition files out, and bring an edited copy back

The usual way to edit a study's definition outside tflplanner (#274):
copy the files out with `export_spec_files()`, edit the YAML files of
the copy (renamed as you like), and bring it back with
`import_spec_files()`. The copy is YAML files only. The import from
Excel is not available: a workbook given to an import, on its own or in
a zip or folder, stops it (the message names the workbook). (Editing
`spec/` directly works too:
[`open_study()`](https://ichirio.github.io/tflplanner/reference/create_study.md)
takes it in.)

## Usage

``` r
export_spec_files(study, path, home = tflplanner_home())

preview_spec_import(study, path, home = tflplanner_home())

import_spec_files(study, path, parts = NULL, home = tflplanner_home())
```

## Arguments

- study:

  A registered study's id, or an `rtfstudy`.

- path:

  `export_spec_files()`: a folder, or a `.zip` file, to write.
  `preview_spec_import()` / `import_spec_files()`: what to bring back –
  a folder (a study folder, its `spec/`, or the files), a `.zip`, or one
  file. A file is known by what it holds, not its name: `.json` as the
  ARD definition, a `.yml` with a `study_id` as `study.yml`, another
  `.yml` as the figure design of the report its name starts with.

- home:

  tflplanner's home.

- parts:

  The files to take in, as `preview_spec_import()$parts` names them
  (`"spec/outputs/T-14-1-1.yml"`; `"series"`: the copy of the series);
  `NULL`: every file that differs.

## Value

`export_spec_files()`: the paths written. `preview_spec_import()`: a
list – `parts` (what differs), `labels`, `summary` (what changed in
each, before and after, in a few words), `changes` (the same whole: a
data frame a file, `place`, `before`, `after`), `outputs` (the reports
touched), `problems`, `ok` (no error). `import_spec_files()`: the study,
with `backup` (the folder of the copy made before).

## Details

`preview_spec_import()` says what an import would do, changing nothing:
the copy is read in a temporary folder – every reader's check, every
cell that holds R parsed, tflspec's checks of the ARD definition and the
figure designs, and the programs of the reports it touches written and
parsed – and compared with the study file by file, each file that
differs with what changed in it.

`import_spec_files()` then takes in the files chosen (all that differ,
unless `parts` says which): each replaces the study's file as it is
written in the copy, its comments too, and no other file is touched. Of
`study.yml` the study keeps its own ID and fields (its title, compound
...), and a copy with no ADaM levels (`adam_meta:` in `defaults.yml`)
leaves the study's. Before it changes anything it copies the study's
definition files as they are to `spec/.backup/<time>/`. A copy with
errors changes nothing (class `tflplanner_spec_invalid`, its `problems`
the file, sheet, row, column and message of each); warnings do not stop
it. An import that stops changes nothing either, and leaves no backup.

The copy holds the study's copy of its series too (`spec/series/`: the
study's look – header and footer, font and size – and the templates its
reports name). A copy whose series differs from the study's offers it as
`"series"`, taken whole; a copy with none is read with the study's.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b703af831e2 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b703af831e2
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b703af831e2/studies
# \donttest{
# (a few seconds: it writes the study's spec files)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b703af831e2/studies/DMY-001-SAMPLE
# copy the definition files out; edit the copy, then import_spec_files()
copy <- file.path(tempdir(), "spec-copy")
export_spec_files(s, copy)
# }
options(old)
```
