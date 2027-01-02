# Edit the report list

`add_output()` puts a report on the list; `copy_output()` gives a new
report the definition of an existing one (the quickest start for a
report like one already defined); `rename_output()` changes an id
everywhere; `remove_output()` takes a report's definition and its entry
of the TOC out; `sort_outputs()` puts the list in its ids' order.

## Usage

``` r
add_output(
  x,
  output_id,
  description = NA_character_,
  type = "table",
  process_code = NA_character_,
  section = NA_character_,
  population = NA_character_,
  at = c("natural", "end"),
  template = NULL,
  params = NULL
)

sort_outputs(x)

copy_output(x, from, to)

rename_output(x, from, to)

remove_output(x, output_id)
```

## Arguments

- x:

  An `tflplanner`.

- output_id, from, to:

  Report ids.

- description:

  A short description shown in the report list.

- type:

  The report's type, one of `report_types()`; anything but `"table"` is
  written on the `report` sheet.

- process_code:

  A table's: its Rework, optional R that runs after
  [`rtfreporter::normalize_ard()`](https://ichirio.github.io/rtfreporter/reference/normalize_ard.html)
  and before
  [`rtfreporter::table_plan()`](https://ichirio.github.io/rtfreporter/reference/table_plan.html).
  It starts from `data`, the normalized ARD
  (`data <- ard |> normalize_ard()`, with the table's arguments, is
  written before it), and leaves the result in `data`, what the plan is
  given (`mutate()` ...); `NA`: none, the table's plan normalizes `ard`
  (`ard |> normalize_ard() |> table_plan()`). A listing's: a rework of
  its `data` before it is sorted. (A step that is the report's own code
  instead:
  [`set_step_code()`](https://ichirio.github.io/tflplanner/reference/step_code.md).)

- section:

  The section of the TOC the report is under (its heading, "14.1
  Demographics"); `NA`: from its ID's numbers.

- population:

  The report's analysis set, a population_id, written as
  [`set_report_population()`](https://ichirio.github.io/tflplanner/reference/set_report_population.md)
  writes it.

- at:

  Where the new report goes: `"natural"` (where its id sorts among the
  others) or `"end"`.

- template:

  For a report of a template: the template and its arguments,
  `list(name = "tflspec_v1/t_summary", by = "TRT01A")`. The study needs
  its YAML spec. The report goes where its id sorts (`at` is not used),
  and takes no `process_code`.

- params:

  The template's arguments written in the report SPEC: `"full"` (every
  argument with its value) or `"minimal"` (the required ones and those
  that differ from the template's defaults); `NULL`: the app's setting
  (`setup_tflplanner(report_params = )`).

## Value

The updated `tflplanner`.

## Details

A report copied or renamed onto an id the TOC plans (an entry, no report
yet) keeps the planned title and section and has its own analysis set; a
message says what was kept.

The list's order is the order the reports are made in (the official run
too). A new report goes where its id sorts among the others – by the
numbers in the id, as numbers (`T-14-1-2` after `T-14-1-1` and before
`T-14-1-10`; `T-14-0-1` before `F-14-2-1`, the sections' order), then
its letters (`T-14-1-1` before `T-14-1-1S`) – before the first report
whose id sorts after it, so a list kept in id order stays so; one
ordered by hand keeps that order. `at = "end"` puts it last (a TOC's
reports come in the TOC's order).

## Examples

``` r
p <- add_output(add_output(new_planner(series = "tflspec_v1"), "T-14-1-10"), "T-14-1-1")
p <- add_output(p, "T-14-1-2")
p$outputs$output_id
#> [1] "T-14-1-1"  "T-14-1-2"  "T-14-1-10"
```
