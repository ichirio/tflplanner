# Put a TOC into a study's definition

Adds the TOC's new reports (their type, program, file, titles and
footnotes) and, for the reports already there, puts in what the TOC
holds by the rule
[`toc_changes()`](https://ichirio.github.io/tflplanner/reference/toc_changes.md)
describes: a line added, updated or removed; one edited here and changed
in the TOC only when `use_toc` says so; the lines added here after the
TOC's. A report's type is not changed, nor anything the TOC does not
hold; a report no longer in the TOC stays. A report the TOC gives
footnotes: the footnote lines of its template (not those of its page
style) that the footnotes do not have are left out of the report
(`!unset`); a footnote equal to a template line is that line (blanks at
the ends and case aside), not printed twice. A report the TOC gives no
footnote keeps its template's lines.

## Usage

``` r
toc_apply(
  x,
  spec,
  changes,
  use_toc = character(),
  types = character(),
  last = changes$last,
  title_offset = changes$title_offset %||% toc_title_offset(x),
  populations = character(),
  make_data = FALSE,
  again = FALSE
)
```

## Arguments

- x:

  A `tflplanner`.

- spec:

  What
  [`tflspec::tfl_read_toc()`](https://ichirio.github.io/tflspec/reference/tfl_read_toc.html)
  returned.

- changes:

  What
  [`toc_changes()`](https://ichirio.github.io/tflplanner/reference/toc_changes.md)
  returned.

- use_toc:

  What was edited here to take from the TOC: the `"ask"` and `kept`
  lines, as `"<output_id>|<sheet>|<line>"`, and the `"keep"` and `"ask"`
  items of the information, as `"<output_id>|info|<name>"`.

- types:

  The types of new reports, named by output id (a guessed type
  corrected); the TOC's otherwise.

- last, title_offset:

  As
  [`toc_changes()`](https://ichirio.github.io/tflplanner/reference/toc_changes.md)
  was given them (kept in `changes`).

- populations:

  The reports' analysis sets, a population_id named by report (see
  `toc_populations()`): each one that differs from the report's is set
  as
  [`set_report_population()`](https://ichirio.github.io/tflplanner/reference/set_report_population.md)
  sets it (its data made, its analyses moved, the set written where the
  report's data keeps it, its TOC line with it); the reports already
  there whose set moved are in attribute `set_moved` (`output_id`,
  `from`, `to`).

- make_data:

  Make the analysis data of each new report's datasets (the TOC's
  `datasets`): `<dataset>_<set>`, kept to the subjects of its analysis
  set (`adsl_<set>`), found or made.

- again:

  With `make_data`, also for the reports taken in before (those deleted
  since are made again).

## Value

The `tflplanner`, with attributes `made` (the analysis data made),
`set_moved` and `of_template` (the reports made from a template, whose
analysis data stay the template's), and `left` (`<report>: <data>`, data
of all subjects the report's set was not put on).

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b7048d75ade is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b7048d75ade
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b7048d75ade/studies
# a TOC read with tflspec, put into a planner that has one of its reports
f <- tempfile(fileext = ".csv")
writeLines(c("No.,Title,Population",
             "T-14-1-1,Demographics,Safety Population",
             "T-14-2-1,Adverse events,Safety Population"), f)
spec <- tflspec::tfl_read_toc(f, map = c(output_id = "No.", title = "Title",
                                         population = "Population"))
x <- add_output(new_planner(series = "tflspec_v1"), "T-14-1-1", type = "table")
x <- toc_apply(x, spec, toc_changes(x, spec))  # adds T-14-2-1
output_ids(x)
#> [1] "T-14-1-1" "T-14-2-1"
options(old)
```
