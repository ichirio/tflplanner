# Set an argument of a card, or add a card

The same as the card of a table in the report tab: `set_card_arg()` sets
one argument of a card (a call of the report's table plan, `plan_cells`
...), `add_card()` adds a card. A value the argument's definition does
not accept (a word that is not one of its choices, text for a number) is
an error that says what the argument takes; R code
([`tflspec::tfl_r()`](https://ichirio.github.io/tflspec/reference/tfl_r.html)),
`NULL`, `NA` and a blank are never one. The edit is in the planner as it
is open;
[`save_study()`](https://ichirio.github.io/tflplanner/reference/save_study.md)
writes it.

## Usage

``` r
set_card_arg(x, output_id, fn, arg, value, k = 1L)

add_card(x, output_id, fn, args = list())
```

## Arguments

- x:

  A `tflplanner`.

- output_id:

  A report.

- fn:

  The card's function (`"plan_cells"` ...).

- arg:

  The argument.

- value:

  The value; `NULL`, `NA` or `""` takes the argument away (the
  function's default).

- k:

  Which call of `fn`, where the plan has more than one. `add_card()`
  writes the first call: a function the plan has already takes the
  arguments given.

- args:

  For `add_card()`: a named list of arguments.

## Value

The `tflplanner`.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b7057dd1297 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b7057dd1297
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b7057dd1297/studies
# \donttest{
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b7057dd1297/studies/DMY-001-SAMPLE
p <- add_card(s$planner, "14.1.2", "plan_paginate_rows", list(max_rows = 40L))
p <- set_card_arg(p, "14.1.2", "plan_paginate_rows", "max_rows", 30)
# }
options(old)
```
