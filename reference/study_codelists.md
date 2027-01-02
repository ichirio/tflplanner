# The study's code lists

The values, the order and the labels that hold for every report of the
study. `study_codelists()` lists them, and says where each comes from;
`study_codelist()` gives one list's values in their order;
`set_study_codelist()` changes a list or adds one;
`reset_study_codelist()` takes the study's away, so that the series'
list holds again.

## Usage

``` r
study_codelists(x)

study_codelist(x, name)

set_study_codelist(x, name, values)

reset_study_codelist(x, name)
```

## Arguments

- x:

  A `tflplanner`.

- name:

  The list's name: the variable's (`"SEX"`).

- values:

  A data frame, a row a value in the order to show them: `value` as the
  data has it, and `label`, what it is shown as (none or blank: the
  value itself). With a column `order` (as
  [`read_codelist()`](https://ichirio.github.io/tflplanner/reference/read_codelist.md)
  gives), its numbers are the order. The columns `colour`, `fill`,
  `shape` and `linetype` say how figures draw the value's group; without
  them the list's values keep the ones they have.

## Value

`study_codelists()`: a data frame, a row a list: `name`; `variables`,
the variables it is for (`"ADSL.SEX"`; without the dataset when no
define says it); `n`, how many values it has; `from`, where it comes
from: `"series"` (as the series has it), `"changed"` (the series',
written in the study), `"added"` (the study's own, no list of the
series) or `"define"` (read only); `used_by`, the reports that name the
list or take it by their variable's name, and `own_list`, the reports
with a list of their own for the variable (`" | "` between them; `NA`:
none). `study_codelist()`: a data frame, a row a value in the list's
order: `value`, `label`, and `in_series`, whether the series' list has
the value (`NA`: the series has no such list). `set_study_codelist()`
and `reset_study_codelist()`: the `tflplanner`.

## Details

A changed list is written whole into the study's `spec/defaults.yml`
(`codelists:`); the study's copy of the series stays as it is. A report
with a code list of its own keeps it. A list read from a define is read
only: to change it, write its values as the study's list of the variable
(`set_study_codelist(x, "COMPLFL", study_codelist(x, "CL.NY"))`). The
edit is in the planner as it is open;
[`save_study()`](https://ichirio.github.io/tflplanner/reference/save_study.md)
writes it.

A value or a list that a report picks by name
(`codelists: SEX: {list: SEX, codes: [F]}`) cannot be taken away: it
stops and names the reports. The data is not read here: a value the data
has and the list has not stops the program of a report whose code list
it is (`{list: SEX}`), naming the variable and the value.

## See also

[`set_codelist()`](https://ichirio.github.io/tflplanner/reference/read_codelist.md)
for one report's own code list

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b706ec1342d is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b706ec1342d
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b706ec1342d/studies
# \donttest{
s <- create_study("ABC-101", series = "tflspec_v1", title = "A phase 2 study")
p <- s$planner
study_codelists(p)
#>     name variables n   from used_by own_list
#> 1    SEX       SEX 2 series    <NA>     <NA>
#> 2 AGEGR1    AGEGR1 2 series    <NA>     <NA>
#> 3   RACE      RACE 6 series    <NA>     <NA>
#> 4 ETHNIC    ETHNIC 4 series    <NA>     <NA>
# men first, and shown as M / F, in every report
p <- set_study_codelist(p, "SEX", data.frame(value = c("M", "F"), label = c("M", "F")))
study_codelist(p, "SEX")
#>   value label in_series
#> 1     M     M      TRUE
#> 2     F     F      TRUE
# the series' list again
p <- reset_study_codelist(p, "SEX")
# }
options(old)
```
