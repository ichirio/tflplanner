# A report's page: values and lines

The same as the Page step of the report tab, for one report (or, as the
tab does, a pattern, `"@name"`): `page_arg()` gives a value of one of
rtfreporter's page functions (`rtf_page`, `rtf_style`, `rtf_document`,
`rtf_tables`, `rtf_figures`, `rtf_titles`, `rtf_footnotes`) as the
report has it, whichever layer it comes from (the report, its template's
chain, the study's copy of the series); `set_page_arg()` sets it in the
report's own page. `page_lines()` lists the lines of a band (`header`,
`footer`, `titles`, `footnotes`) with the layer each comes from, and
`set_page_line()` adds, replaces or takes away the report's own line.

## Usage

``` r
page_arg(x, output_id, fn, arg)

set_page_arg(x, output_id, fn, arg, value)

page_lines(x, output_id, band = c("header", "footer", "titles", "footnotes"))

set_page_line(
  x,
  output_id,
  band = c("header", "footer", "titles", "footnotes"),
  line = NULL,
  left = NA,
  center = NA,
  right = NA,
  how = c("replace", "add", "omit", "drop")
)
```

## Arguments

- x:

  A `tflplanner`.

- output_id:

  A report, or a style of the study's copy of a series,
  `"@tflspec_v1/page_small"` (`"@<series>/<name>"`): the edit is then
  the style's, in the study's copy of the series, written when the study
  is saved; the reports' own files stay as they are.

- fn:

  The page function: `"rtf_page"` ...

- arg:

  Its argument, as the YAML says it (`"margin_left_in"`).

- value:

  The value as typed in the tab: `"0.75"`, `"landscape"`; `""` or
  `NULL`: back to what the layers below say; `"(none)"`: none.

- band:

  `"header"`, `"footer"`, `"titles"` or `"footnotes"`.

- line:

  The line's number (`"1"`; a configuration's `"first:1"`).

- left, center, right:

  The line's three cells. `NA` or `""`: none (a cell the layers below
  say is taken away).

- how:

  `"replace"` (the default): the report's own line `line` as given;
  `"add"`: a new line after the last one (`line` is ignored); `"omit"`:
  the line is left out of this report; `"drop"`: the report's own line
  is removed, the layers' line shows again.

## Value

`page_arg()`: the value as the tab shows it (`NA`: none);
`page_lines()`: a data frame (`line`, `left`, `center`, `right`,
`from`); `set_page_arg()` and `set_page_line()`: the `tflplanner`.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b70514ff018 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b70514ff018
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b70514ff018/studies
# \donttest{
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b70514ff018/studies/DMY-001-SAMPLE
p <- s$planner
page_arg(p, "14.1.1", "rtf_page", "orientation")
#> [1] "landscape"
p <- set_page_arg(p, "14.1.1", "rtf_page", "orientation", "portrait")
p <- set_page_line(p, "14.1.1", "footnotes", "1", left = "Source: ADSL")
page_lines(p, "14.1.1", "footnotes")
#>   line         left center right from
#> 1    1 Source: ADSL   <NA>  <NA>  own
# a style of the study's copy of the series, for every report that uses it
p <- set_page_arg(p, "@tflspec_v1/page_small", "rtf_page", "margin_left_in", "0.6")
# }
options(old)
```
