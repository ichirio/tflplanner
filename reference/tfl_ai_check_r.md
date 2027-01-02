# Check the R functions an AI-written report SPEC draft uses

An AI-written report SPEC draft may hold R (`!r` values, and the R
fields of its data and analysis rows), which runs with the user's rights
when the report is built. This check reads that R without running it (no
data, no package loaded) and reports each function it calls that the
table `inst/ai/r_allowlist.csv` does not allow. The AI kit runs it on
the drafts the AI writes
([`tfl_ai_check()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_check.md),
[`tfl_ai_run()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_run.md),
[`tfl_ai_adopt()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_adopt.md));
tflspec's `tfl_check_spec()` does not, and a SPEC a person writes has no
such limit.

## Usage

``` r
tfl_ai_check_r(drafts, study = NULL)
```

## Arguments

- drafts:

  The drafts: report files (`.yml`), a folder of them, a report
  ([`tflspec::tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.html))
  or a list of reports.

- study:

  The study (its folder, or
  [`tflspec::tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.html)'s
  value), for the functions its copy of the series registers and its ARD
  methods; `NULL`: the series' search folders and the core series'
  methods.

## Value

A data frame, one row a problem: `output_id`, `part` (the report's key),
`item` (the place of the R, `data$adae_sub$where`), `level` (`error`),
`message` (the function and the place) and `kind`: `call` (a function
the table has no row for), `pkg` (a `pkg::name` the table has no row
for), `denied` (a function the table denies), `value` (a function of
base, stats, utils or methods as a value), `nonname` (a call of
something that is not a name), `assign` (a value given to an allowed
function's name), `parse` (R that does not read), `unknown` (a field
naming a function nothing registers or allows), `walk` (R that could not
be checked) or `file` (a file that does not read). No rows when the
drafts use only allowed functions.

## Details

The R is what tflspec's `tfl_spec_r_exprs()` finds: every `!r` value,
the R fields of the data and analysis rows written without `!r`
(`where`, `derive`, `then`, `code`, `args`, `post`), a figure's data
steps, the code a figure card makes of an argument's text, each string
of a list of strings, and the fields that name a function. What is an
error:

- a call of a function the table does not allow, or denies (a deny row
  wins over an allow row);

- `pkg::fn` and `pkg:::fn` the table has no row for, as the pair;

- a call of something that is not a function's name (`(f)(x)`);

- a denied function's name used as a value (`lapply(x, system)`);

- a name of a function or an environment of base, stats, utils or
  methods used as a value (`across(x, cat)`, `.BaseNamespaceEnv$rev`)
  when the table does not allow it and it is not a column (a name in
  upper case, an argument of `aes()`) or a name the R defines itself (a
  formal, a name assigned before, the `data` the program gives);
  `pkg::name` used as a value, as the pair;

- a value given to the name of an allowed function (`filter <- ...`,
  `"paste" <- ...`, a formal `function(x, paste = ...)`);

- R that does not read, and a place or file that could not be read (it
  fails closed);

- a field that names a function (a card, a value
  `{fn:, args:, package:}`, an analysis' `method`) the study's series,
  the function dictionary or the ARD methods do not register (its
  package matched) and the table does not allow; a registered one only
  when the table denies it.

A function named in a text (`fun: median`,
`method = "coxph", package = "survival"`) is held against the same list,
and so is a call in the braces of a text. A function of the study's own
series with a description there may be used as a listed one, its
arguments judged as any other's; one without is refused.

## See also

[`tfl_ai_check()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_check.md),
which runs it on an answer's draft files.

## Examples

``` r
d <- tempfile("drafts")
dir.create(d)
writeLines(c(
  "id: T-1",
  "kind: table",
  "template: {name: tflspec_v1/t_summary}",
  "label: Fictional summary",
  "data:",
  "  - id: adae_sub",
  "    from: ADAE",
  "    where: !r TRTEMFL == \"Y\" & nchar(Sys.getenv(\"HOME\")) > 0"),
  file.path(d, "T-1.yml"))
tfl_ai_check_r(d)[, c("item", "message")]
#>                  item
#> 1 data$adae_sub$where
#>                                                                                                             message
#> 1 `Sys.getenv()` may not be used in an AI-written draft (the environment, the time or the OS) (data$adae_sub$where)
```
