# Named batches of a study's reports

A named batch is a set of reports an official run can take by name
([`run_batch()`](https://ichirio.github.io/tflplanner/reference/run_batch.md)`(batch = )`).
A report's batches are the report list's `batches` column
(`"Topline | Final"`).

## Usage

``` r
batch_sets(x)

set_batch(x, name, output_ids)

rename_batch(x, from, to)

remove_batch(x, name)
```

## Arguments

- x:

  A `tflplanner`.

- name, from, to:

  A batch's name.

- output_ids:

  The reports of the batch.

## Value

`batch_sets()`: a named list of output ids. `set_batch()`,
`rename_batch()`, `remove_batch()`: the `tflplanner`.

## Details

- `batch_sets()`: every name and its reports, in the report list's
  order.

- `set_batch()`: the batch `name` is these reports (and no other): a new
  name, or one overwritten.

- `rename_batch()`, `remove_batch()`: the name changed, or taken off
  every report (the reports stay) and every report the TOC plans.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b705a629786 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b705a629786
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b705a629786/studies
# \donttest{
# (a few seconds: the sample study and its data)
p <- create_sample_study(run = FALSE)$planner
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b705a629786/studies/DMY-001-SAMPLE
p <- set_batch(p, "Topline", "14.1.1")
p <- set_batch(p, "Final", c("14.1.1", "14.1.2"))
batch_sets(p)
#> $Topline
#> [1] "14.1.1"
#> 
#> $Final
#> [1] "14.1.1" "14.1.2"
#> 
# }
options(old)
```
