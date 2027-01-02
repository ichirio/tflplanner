# Adopt the AI's drafts into the study's report files

The AI drafts a study's report files apart from the study's own (in a
study with `ai/spec/outputs/`,
[`tfl_ai_migrate()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_migrate.md)):
every collection
([`tfl_ai_collect_answers()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_collect_answers.md),
`run.R`) writes the drafts there and builds them into `ai/output/`. A
draft the person finds finished is adopted: copied to `spec/outputs/`,
where the study's lists, programs and runs read it, and the AI never
writes over it. Adopting again after the AI redrafted a report replaces
the adopted file only with `overwrite = TRUE` – a person may have
changed it since.

## Usage

``` r
tfl_ai_adopt(study_dir, outputs = NULL, overwrite = FALSE, dry_run = FALSE)
```

## Arguments

- study_dir:

  The study folder.

- outputs:

  The reports to adopt (their ids); `NULL`, every draft.

- overwrite:

  `TRUE` to write over a report already adopted (or written by hand)
  that differs from its draft. A report adopted that the study's
  `spec/toc.yml` does not list (a part the AI wrote, a report it named
  otherwise) gets an entry there – after its number's, else at the end –
  so the study's report list shows it.

- dry_run:

  `TRUE` to copy nothing and say what adopting would do: `status` `new`
  (no study file yet), `replace` (the study's file differs from the
  draft: adopting writes over it, with `overwrite = TRUE`), `same`,
  `no draft`, `refused` – for a screen's question before it adopts.

## Value

A data frame, one row a report: `output_id`, `status` (`adopted`, `same`
– the study's file is the draft already –, `kept` – the study's file
differs and was left, pass `overwrite = TRUE` –, `skipped (error)` – the
draft has an error and was not copied; the error is in `problem` –,
`refused` – the draft's R calls a function a draft may not; not copied
–, `no draft`), `file` (the study's file; `NA` for `skipped (error)`,
`refused` and `no draft`), `problem` (the draft's first error for
`skipped (error)`; for `refused`, each function and the place of its R;
else `NA`), `toc` (`added`: its entry was added to `spec/toc.yml`; with
`dry_run`, `add`), `title` and `label` (a draft with no `label:` of its
own: `filled`, and `label` the title the list of reports
(`spec/toc.yml`) gave it, written as the draft's and the study's
`label:`; or `missing`, the list has none either, copied without – the
Check shows the ERROR –; a draft's own label is never touched, `NA`).
The adoptions are recorded in `ai/adopted.csv` (the report, when, the
draft's md5).

## Details

A draft that has no column widths (it went through neither
[`tfl_ai_collect_answers()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_collect_answers.md)
nor `run.R`) gets tflspec's first, as
[`tfl_fill_widths()`](https://ichirio.github.io/tflspec/reference/tfl_fill_widths.html)
writes them – into the draft, so that the adopted file is the draft –
with their assumption; a report that has its widths is adopted as it is.
Where they cannot be filled, the report is adopted without, and a
message says so.

A draft that does not read – its YAML cannot be read as a report file –
is never copied, and never written over a study file: it is skipped
(`skipped (error)`), the other drafts are adopted, and one message names
each skipped report with its first error. A draft that reads is copied
whatever the check found in it (an unknown template, analysis set or
variable: step 3 says WARNING, "reads, no program can be made yet"); the
check's record and the files' times do not decide it. When every draft
asked for has an error, nothing is copied (and it is not an R error). A
report with no draft (a request never answered) is `no draft`, quietly.

Before anything is copied, each draft's R is checked for the functions
an AI-written draft may use
([`tfl_ai_check_r()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_check_r.md),
the list in `ai/AGENTS.md`): a draft that calls another is never copied,
its status `refused` (with `dry_run` too), the function and the place of
the R in `problem`, and a message names it.

## See also

[`tfl_ai_migrate()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_migrate.md),
[`tfl_ai_collect_answers()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_collect_answers.md)
