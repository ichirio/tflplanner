# What taking in a TOC would change

Compares the report sheets a TOC gives
([`tflspec::tfl_read_toc()`](https://ichirio.github.io/tflspec/reference/tfl_read_toc.html))
with the study's definition and with what the last TOC taken in said
(`last`, see `toc_snapshot()`).

## Usage

``` r
toc_changes(x, spec, last = NULL, title_offset = toc_title_offset(x))
```

## Arguments

- x:

  A `tflplanner`.

- spec:

  What
  [`tflspec::tfl_read_toc()`](https://ichirio.github.io/tflspec/reference/tfl_read_toc.html)
  returned.

- last:

  The snapshot of the TOCs taken in before, or `NULL` the first time.

- title_offset:

  The study's own title lines (see `toc_title_offset()`): a TOC's title
  line 1 is the line after them.

## Value

A list: `reports` (one row a report: `output_id`, `status` – `"new"`,
`"changed"`, `"same"` or `"missing"` (taken in from a TOC before, not in
this one) –, `type_now`, `type_toc`, `guessed`), `lines` (one row a
title or footnote line that changes: `output_id`, `sheet`, `line` (its
place among the TOC's lines), `now`, `toc`, `action` – `"add"`,
`"update"`, `"remove"` (the TOC dropped a line not edited here), `"ask"`
(edited here and changed in the TOC), `"move"` (a line added here, now
after the TOC's lines: `to`) or `"unset"` (a footnote line of the
report's template the TOC's footnotes do not have: the report leaves it
out) – and `to`, the line it will be), `kept` (the lines edited here the
TOC did not change: kept unless chosen), `info` (one row an item of a
report's information that differs: `output_id`, `name`
(`"OUTPUT_LABEL"`, `"OUTPUT_TITLE"`, `"OUTPUT_POPULATION"`,
`"OUTPUT_SECTION"`), `now`, `toc`, `action` – `"add"`, `"update"`,
`"keep"` (edited or cleared here, the TOC unchanged) or `"ask"`); and
the `last` and `title_offset` it was given.

## Details

A report's title and footnote lines are of two kinds: those the TOC gave
(the lines the last TOC had; the first time, the lines where this TOC
has one) and those added here. The TOC's lines are compared line by
line: one not edited here takes the TOC's new text; one edited here
keeps its text unless the TOC's is chosen (`use_toc` of
[`toc_apply()`](https://ichirio.github.io/tflplanner/reference/toc_apply.md)),
when the TOC did not change it as when it did. The lines added here are
not compared: they stay, after the TOC's lines. The report's information
– its label, title and analysis set text (those the study's pages say)
and its section – is compared the same way.

What a report prints already is no line of its own: the title and the
analysis set where the page header prints them, a footnote its template
or its footer has.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b705e21a25a is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b705e21a25a
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b705e21a25a/studies
# what taking in a TOC would change in a planner with one of its reports
f <- tempfile(fileext = ".csv")
writeLines(c("No.,Title,Population",
             "T-14-1-1,Demographics,Safety Population",
             "T-14-2-1,Adverse events,Safety Population"), f)
spec <- tflspec::tfl_read_toc(f, map = c(output_id = "No.", title = "Title",
                                         population = "Population"))
x <- add_output(new_planner(series = "tflspec_v1"), "T-14-1-1", type = "table")
toc_changes(x, spec)$reports[c("output_id", "status")]
#>   output_id  status
#> 1  T-14-1-1 changed
#> 2  T-14-2-1     new
options(old)
```
