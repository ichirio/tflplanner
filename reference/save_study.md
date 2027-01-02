# Save a study

Writes the study folder, then saves the study's state in tflplanner's
home (the copy
[`open_study()`](https://ichirio.github.io/tflplanner/reference/create_study.md)
reads; the one before goes to its history). In the folder: the YAML spec
in `spec/` and `study.yml`, the report programs, `autoexec_report.R`,
`programs/study_setup.R` (made when missing; otherwise its tflplanner
part only, see
[`study_setup_code()`](https://ichirio.github.io/tflplanner/reference/study_setup_code.md)),
and `study.yml`. The programs are the definition's: each is written from
it whenever it changes. One edited by hand since (its banner's checksum
no longer matches) is written again too, its edited copy first put in
`programs/.edited/` (named after its place and the time) – what it
changed belongs in the definition (the data code, a user-code report, a
custom analysis, where / derive).

## Usage

``` r
save_study(
  study,
  home = tflplanner_home(),
  base = NULL,
  spec = c("check", "overwrite"),
  fill_widths = FALSE
)
```

## Arguments

- study:

  An `rtfstudy`.

- home:

  tflplanner's home.

- base:

  The study as it was opened (or last saved) by whoever saves now. Given
  it, the save merges: a part (a study field, a key of a study-wide
  file, a report) this person did not change keeps what is saved now –
  someone else may have changed it –, a report both changed in different
  places has both changes, and one both changed in the same place is a
  conflict that stops the save (class `tflplanner_conflict`).

  The definition files are the study's source (#274): a save never
  writes over one changed outside tflplanner since it last wrote or read
  them. Such a save stops (class `tflplanner_spec_changed`, its `files`
  the files changed): open the study again, or
  [`reload_from_spec()`](https://ichirio.github.io/tflplanner/reference/reload_from_spec.md),
  to take the files in; or write them back from the last save
  ([`write_spec()`](https://ichirio.github.io/tflplanner/reference/reload_from_spec.md)).
  A study whose files do not read (open as it was last saved) is not
  saved either (class `tflplanner_spec_invalid`): put them right, then
  [`reload_from_spec()`](https://ichirio.github.io/tflplanner/reference/reload_from_spec.md).

- spec:

  `"check"` (the default) stops when a definition file was changed
  outside tflplanner; `"overwrite"` writes over it, after copying it to
  `spec/.rejected/` (what
  [`write_spec()`](https://ichirio.github.io/tflplanner/reference/reload_from_spec.md)
  does).

- fill_widths:

  `TRUE` (the app's save): a report new or changed in this save that
  says no column widths gets the default ones
  ([`tflspec::tfl_fill_widths()`](https://ichirio.github.io/tflspec/reference/tfl_fill_widths.html)),
  and a table whose columns changed has its old widths replaced.

## Value

The study, invisibly, with `files`: what was written (status `written`,
`rewritten` for a program edited by hand, `unchanged`, ...).

## Details

While it saves, the folder holds a journal (`.tflplanner-saving.rds`:
the files as they were), removed once the state is saved too. When R
ends before that, the next open (or save) of the study on the same
computer puts the files back as they were, keeps the replaced ones in
`.unfinished-save/` and says that the save's changes are lost. While
another process is saving the study, opening and saving stop (class
`tflplanner_save_unfinished`). A journal of another computer stops them
for an hour, then counts as ended; a save whose journal is taken away
meanwhile stops, writing nothing more (class
`tflplanner_save_overtaken`).

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b706fae3643 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b706fae3643
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b706fae3643/studies
# \donttest{
# (a few seconds: it writes the study's spec files)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b706fae3643/studies/DMY-001-SAMPLE
s <- save_study(s)  # writes the definition files and the programs
head(s$files)
#>                                                                                         file
#> 1           /tmp/RtmpxZQdY1/tflplanner-home1b706fae3643/studies/DMY-001-SAMPLE/spec/data.yml
#> 2       /tmp/RtmpxZQdY1/tflplanner-home1b706fae3643/studies/DMY-001-SAMPLE/spec/defaults.yml
#> 3        /tmp/RtmpxZQdY1/tflplanner-home1b706fae3643/studies/DMY-001-SAMPLE/spec/options.yml
#> 4 /tmp/RtmpxZQdY1/tflplanner-home1b706fae3643/studies/DMY-001-SAMPLE/spec/outputs/14.1.1.yml
#> 5 /tmp/RtmpxZQdY1/tflplanner-home1b706fae3643/studies/DMY-001-SAMPLE/spec/outputs/14.1.2.yml
#> 6 /tmp/RtmpxZQdY1/tflplanner-home1b706fae3643/studies/DMY-001-SAMPLE/spec/outputs/14.1.3.yml
#>      status
#> 1 unchanged
#> 2 unchanged
#> 3 unchanged
#> 4 unchanged
#> 5 unchanged
#> 6 unchanged
# }
options(old)
```
