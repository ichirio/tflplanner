# Create, open, register and list studies

A study is known to tflplanner by its saved state in the home
([`setup_tflplanner()`](https://ichirio.github.io/tflplanner/reference/setup_tflplanner.md));
its folder holds the data, the programs and the deliverables.

## Usage

``` r
create_study(
  study_id,
  series,
  title = NA,
  compound = NA,
  phase = NA,
  description = NA,
  short_title = NA,
  planner = NULL,
  root = studies_root(home),
  home = tflplanner_home()
)

open_study(study, home = tflplanner_home())

register_study(path, home = tflplanner_home())

unregister_study(study_id, home = tflplanner_home())

list_studies(home = tflplanner_home())
```

## Arguments

- study_id:

  The study's id, which is also its folder name.

- series:

  The template series the study starts from, one of
  [`tflspec::tfl_series_list()`](https://ichirio.github.io/tflspec/reference/tfl_series_list.html)'s
  names (such as `"tflspec_v1"`): the whole series is copied into the
  study, which reads its reports' templates and styles from that copy
  only. There is no default: a study's series is chosen when it is made.
  With `planner` from a study that has its own copy, that copy is taken
  as it is (its `copied.yml` too), and `series` is one of its series.

- title, short_title, compound, phase, description:

  What the study is (`short_title`: the title for a header or footer,
  `{STUDY_SHORT_TITLE}`).

- planner:

  An `tflplanner` to start from (e.g. an earlier study's
  `open_study(...)$planner`); `NULL` starts from the company standards:
  their study-default rows, analysis sets, data catalog and code lists
  (`spec/defaults.yml` `codelists:`). A study copied from one with a
  folder takes that folder's own files too: the setup code
  (`programs/company_setup.R`, `programs/study_user.R`), the ARD
  functions and the R files those source, and what else its `spec/`
  holds; not its data, imported ARDs, results and runs, nor the old
  states kept in `spec/.backup/`. A message names the reports that read
  an imported ARD and the R files outside the study folder, which are
  not copied.

- root:

  The folder the new study folder goes in; defaults to the one set up
  with
  [`setup_tflplanner()`](https://ichirio.github.io/tflplanner/reference/setup_tflplanner.md).

- home:

  tflplanner's home.

- study:

  A registered study's id, or a study folder.

- path:

  A study folder.

## Value

`create_study()`, `open_study()` and `register_study()` return an
`rtfstudy`: `path`, `meta` (the study.yml fields) and `planner`.
`list_studies()` returns a data frame.

## Details

- `create_study()` makes the study folder – layout, `study.yml`, an
  RStudio project, its copy of the template series it starts from
  (`spec/series/<series>/`,
  [`tfl_copy_templates()`](https://ichirio.github.io/tflplanner/reference/tfl_copy_templates.md))
  – and saves the study, which registers it.

- `open_study()` returns a study as it was last saved, its definition
  files compared with what tflplanner last wrote or read: one changed
  outside tflplanner (edited by hand, copied in) is read and taken in
  (`$spec` says what changed; see
  [`reload_from_spec()`](https://ichirio.github.io/tflplanner/reference/reload_from_spec.md)).
  Given the folder of a study tflplanner does not know yet, it registers
  it first. A save that did not finish is put back first; one that may
  still be going on stops the open (see
  [`save_study()`](https://ichirio.github.io/tflplanner/reference/save_study.md)).

- `register_study()` adds an existing study folder: its `study.yml` and
  its YAML spec in `spec/`. A folder unregistered before comes back as
  it was (its saved state, history and unsaved changes). A folder with
  no RStudio project (`.Rproj`) gets one.

- `unregister_study()` takes a study off the list. Its folder is not
  deleted: what tflplanner kept about it goes into the folder
  (`.tflplanner/`; into tflplanner's home when the folder cannot be
  reached), for `register_study()` to take back. tflplanner never
  deletes a study folder; to delete one, delete it yourself (in the file
  manager it goes to the recycle bin).

- `list_studies()` lists the registered studies.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b7050f46a67 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b7050f46a67
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b7050f46a67/studies
# \donttest{
# (a few seconds: it writes the study's spec files)
s <- create_study("ABC-101", series = "tflspec_v1", title = "A phase 2 study")
list_studies()
#>   study_id           title short_title compound phase               saved
#> 1  ABC-101 A phase 2 study        <NA>     <NA>  <NA> 2027-01-02 06:26:51
#>                                                          path folder
#> 1 /tmp/RtmpxZQdY1/tflplanner-home1b7050f46a67/studies/ABC-101   TRUE
#>   description reports analyses saved_with   old
#> 1        <NA>       0        0 0.0.2.9286 FALSE
s <- open_study("ABC-101")
# }
options(old)
```
