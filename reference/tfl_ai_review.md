# Review the spec an AI assistant wrote

Checks what the assistant returned – a study folder its answer was
unpacked into
([`tfl_ai_unpack()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_unpack.md)),
or one file: a workbook holding any of the ARD, table, report and
listing specs, or a report file of the YAML spec – and sorts what it
finds by **who acts on it**:

## Usage

``` r
tfl_ai_review(
  file,
  toc = NULL,
  adam = NULL,
  others = NULL,
  metadata = NULL,
  write = TRUE,
  overwrite = FALSE
)
```

## Arguments

- file:

  A study folder of the YAML spec (each report file against the schema;
  the definition through the workbook's checks, each finding named by
  its file and key; `spec/_assumptions.yml`), a spec workbook (`.xlsx`),
  or one report of the YAML spec (`spec/outputs/<id>.yml`: its items
  against the schema, and its `!r` where the schema has a form of its
  own).

- toc:

  The TOC the specs were written from: a
  [`tfl_read_toc()`](https://ichirio.github.io/tflspec/reference/tfl_read_toc.html)
  result, or a list of its arguments (`path`, `map`, `sheet`, `skip`).
  With it, the outputs, titles and footnotes are checked against it.

- adam:

  The study's data
  ([`tfl_read_adam()`](https://ichirio.github.io/tflspec/reference/tfl_read_adam.html)),
  for the checks against the data; `NULL` for none.

- others:

  Specs of the same study already read, for the checks across specs when
  the file holds only some: a list with any of `ard`
  ([`tflspec::tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.html)),
  `table`
  ([`tflspec::tfl_read_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_table_spec.html))
  and `listing`
  ([`tflspec::tfl_listing_spec()`](https://ichirio.github.io/tflspec/reference/tfl_listing_spec.html)).

- metadata:

  The study's ADaM metadata
  ([`tfl_adam_metadata()`](https://ichirio.github.io/tflplanner/reference/tfl_adam_metadata.md),
  or the kit's `08_adam_metadata.csv` read back), for the checks of the
  names a workbook writes: a dataset or variable it does not have is the
  AI's to fix (K14, with the nearest names), and so is a code list value
  that is not among a variable's levels (K15). `NULL` for none.

- write:

  Write `<file>_repair.md` and `<file>_questions.md` next to the file.

- overwrite:

  Write over them if they are there.

## Value

A `tfl_ai_review`: the rows of
[`tfl_review_spec()`](https://ichirio.github.io/tflspec/reference/tfl_review_spec.html)
plus `who` (`ai` or `human`), with attributes `file`, `kinds`,
`assumptions` (the assistant's own list), `repair` and `questions` (the
two texts) and `paths` (the files written). Invisibly when
`write = TRUE`.

## Details

- **the AI**: what it can correct from the kit
  ([`tflplanner_ai_manual()`](https://ichirio.github.io/tflplanner/reference/tflplanner_ai_manual.md))
  and the TOC: a sheet or column that is not the spec's, an output that
  is not the TOC's, a title or footnote that differs from it, `(N=86)`
  where `(N={n})` belongs, analyses no table uses, a missing
  `_assumptions` sheet, and every error and check of the review
  ([`tfl_review_spec()`](https://ichirio.github.io/tflspec/reference/tfl_review_spec.html),
  the schema's checks of a report's items);

- **the person**: what only they can decide – each assumption the
  assistant listed, each analysis set's flag, each percentage's
  denominator, each test or model, each fixed order of levels – and the
  review's items that are set by hand.

The first half is written as a prompt to paste back into the same chat
(`<file>_repair.md`), the second as a checklist the person answers and
pastes back (`<file>_questions.md`), next to the file – a study folder's
in the folder, named after it. The kit's rules and who acts on each
review rule are `inst/review/ai_rules.csv`.

## See also

[`tflplanner_ai_manual()`](https://ichirio.github.io/tflplanner/reference/tflplanner_ai_manual.md)
for the kit the assistant works from.

## Examples

``` r
# \donttest{
kit <- tflplanner_ai_manual(file.path(tempdir(), "kit-review"), overwrite = TRUE)
#> tflspec AI kit: 8 files, 483 KB, in /tmp/RtmpxZQdY1/kit-review
#>   00_START_HERE.md  (  7 KB)
#>   01_tflspec-ai-user-manual.md  (121 KB)
#>   02_tflspec-ai-toc-shell-guide.md  ( 43 KB)
#>   03_spec_schema.yml  (281 KB)
#>   04_blank_spec.md  (  6 KB)
#>   05_example_toc_shell.xlsx  ( 14 KB)
#>   06_example_spec.md  ( 10 KB)
#>   08_stat_knowhow.md  (  1 KB)
#> Attach all files in /tmp/RtmpxZQdY1/kit-review, plus your TOC and shells, and paste the request in 00_START_HERE.md.
# the example's answer, unpacked into a study folder
st <- file.path(tempdir(), "XYZ-001")
tfl_ai_unpack(kit[basename(kit) == "06_example_spec.md"], st, overwrite = TRUE)
r <- tfl_ai_review(st, write = FALSE)
#> Warning: F-1: kept as it is (its template not expanded): template tflspec_v1/f_trend is not copied into the study: copy it with tflplanner::tfl_copy_templates("/tmp/RtmpxZQdY1/XYZ-001", "tflspec_v1/f_trend").
summary(r)
#>        level
#> who     error check hand
#>   ai        1     0    0
#>   human     0     0   12
head(as.data.frame(r)[r$who == "human", c("output_id", "rule", "message")])
#>   output_id rule
#> 2      <NA>  K09
#> 3      <NA>  K09
#> 4      <NA>  K09
#> 5       T-1  K09
#> 6       T-1  K09
#> 7       T-2  K09
#>                                                                                                 message
#> 2              Safety set: the flag SAFFL == "Y" on ADSL, because the TOC names the set SAF and no flag
#> 3                                Datasets: read from data/adam/<dataset>.rds, because no path was given
#> 4                                      Arm levels: the arms as the data name them, in the shells' order
#> 5                          Code list of SEX: the data code sex as M / F, because no code list was given
#> 6 Treatment variable for the columns: TRT01A (actual), because the analysis set is the safety set (SAF)
#> 7                 AE denominator: the analysis set of each column (SAF), because the shell does not say
# }
```
