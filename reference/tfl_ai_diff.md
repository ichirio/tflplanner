# What a drafting answer changes

Compares the current state with a read answer
([`tfl_ai_parse()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_parse.md)),
item by item, for a review where each item is accepted or rejected.

## Usage

``` r
tfl_ai_diff(current, answer, task = NULL)
```

## Arguments

- current:

  What there is now: `toc`, a data frame of TOC rows
  ([`tfl_read_toc()`](https://ichirio.github.io/tflspec/reference/tfl_read_toc.html)'s
  fields as columns; `NULL` for none); `figure`, the figure's report (a
  `tfl_output`,
  [`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.html);
  `NULL` for none). A `tfl_ai_answer` is accepted too.

- answer:

  A `tfl_ai_answer`, or what `current` is.

- task:

  One of
  [`tfl_ai_tasks()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_tasks.md);
  by default the answer's.

## Value

A data frame, one row an item and, for a changed item, one a changed
field: `part` (`toc`, or the section), `key` (the output id; the piece's
name, with `#2` for a second one of a name), `status` (`added`,
`changed`, `removed`, `moved`, `same`), `field`, `was`, `now` (for
`changed` the field's values; for `moved` the positions).

## Details

- `toc`: the rows matched by `output_id`; a changed row has one row a
  changed column.

- `figure`: the template report's parts: its `template` as one piece
  (the template's name and each argument a field), its `data` rows
  matched by their `id`, its `content` items by their function in order
  of appearance (the second `geom_hline` with the second). A piece that
  keeps its fields but changes its order relative to the others is
  `moved` (one inserted in the middle moves nothing).

## Examples

``` r
cur <- tflspec::tfl_output("F-14-2-1", kind = "figure",
  template = list(name = "tflspec_v1/f_km", args = list(population = "FAS", by = "TRT01P")))
new <- cur
new$template$args$x_label <- "Time (Months)"
new$content <- list(tflspec::tfl_item("geom_hline", list(yintercept = 0.5)))
d <- tfl_ai_diff(cur, new, "figure")
d[d$status != "same", ]
#>       part        key  status   field  was           now
#> 1 template   template changed x_label <NA> Time (Months)
#> 2  content geom_hline   added    <NA> <NA>             1
```
