## The skeleton (what a draft holds)

A draft is a report file, `ai/spec/outputs/<id>.yml`, in the form above
(one report; no `tflspec_ai` header, no `reports` list).  Its keys are
these only: `id`, `kind`, `label`, `tokens`, `template`,
`codelists` (before `data`), `data`, `analysis`, `content`
(several objects: its named items, placed by `page: layout:`), `page`,
`note`, and `ai` last.  Any other key stops the
read: one message a file, each key and how to fix it.  It holds the
report's skeleton and nothing of its look:

- `id`, `kind` (`table`, `listing`, `figure`), `label` (the TOC's title;
  when the printed title differs, an assumption that says so),
  `tokens` (`OUTPUT_POPULATION: <text>`: the text the title's
  `{OUTPUT_POPULATION}` prints when the report has no analysis set);
- `data`: a flat list of the datasets the analyses read, one definition
  each (a table of statistics writes no `data: {source: ard}`; a listing's
  records as the listing section says).  The analysis set is on the
  report's subjects row, `{id: adsl_sub, from: ADSL, population: SAF}`
  (`population` is the set's id from `spec/data.yml`), or it is the
  template's `population` argument; never a top-level `population:`.  The
  arm is not written apart: it is `table_plan: {cols: TRT01A}` and the
  analyses' `by`;
- `analysis`: the list of the report's analyses (`id`, `method`, `by`,
  `variables`, `denominator`, `where`), each reading a data row by
  `data: <row id>` -- never `analysis: analysis_data`, which is `data:`;
- the content: `template: {name: <template>, <argument>: <value>}` (the
  arguments are written beside `name`, only the ones that differ from the
  default; the content then holds only what the template does not do).  The
  template is the one the TOC or the request names (a SAS template name: a
  template of that name, else the nearest; say which under `ai: confirm`),
  else the series' template that fits the report's purpose, else the series'
  basic templates (`<series>/page_standard` and `<series>/style_table`, or
  `style_figure`) with the report written as
  its own items -- `content:` with `table_plan` (`cols`, `rows`, `label`) and
  `plan_cells`, and nothing else -- or the nearest template, the page
  differences as override cards after the report's own items.  Take a
  template only from the study's series (with the series it extends): there
  are no others.  When none fits, write the report as its own items, as
  above, or ask.  A default that differs from the shell is no reason that a
  template does not fit: write the argument.  Write the template you took
  and why as one `ai: confirm` item, `{where: template, item: <template>,
  why: <one sentence>}`;
- a figure's own layers: `content:` items, one a layer, the layer's
  name the key -- `- geom_hline: {yintercept: 40, linetype: dashed}`;
- the digits, only when the shell shows them (`xx.x`): in the cell
  templates (`{mean:.1f} ({sd:.2f})`) or a `plan_digits` item; a shell
  without them takes the study's default -- do not ask (except a summary
  by parameter, below), and do not invent
  a rule of your own (one decimal for Min and Max, ...): a rule the shell
  does not show is the study's, not yours.  Digits that differ by
  parameter (a lab table's rows) are a question when the shell does not
  show them per row -- unless `ai/adam_summary.md` lists them from the
  define (its "Value level" section by parameter; `[define.xml: digits
  1]` on a variable, for a table not by parameter): those are the
  study's digits, use them and say
  so in an assumption (`from: define`).  In a summary by parameter (a
  lab, vital-signs or ECG table) only a parameter's own digits (the
  define's value level) are the study's: the variable-level digits are
  not known to be the collected precision of each parameter.  So when
  the shell shows no digits, ask one question that lists the parameters
  without digits of their own, the estimated digits (else the
  variable-level digits, if any) as the default offered; do not apply one
  rule to all.  The summary's "Digits by
  parameter" section gives each parameter's digits and their source
  (`define.xml` is the study's, `collected` is as written, `estimated` is
  a guess to offer for the person to confirm, `not settled` has no
  number: ask).  Write the answers and
  the define's digits by parameter (*Digits that differ by parameter*,
  below);
- the titles: {{titles_rule}}  (A TOC row for one shell that covers
  several reports often has only the common part of the title, without
  Part 1 or Part 2.)  `label` stays the TOC's title.  When the two differ,
  say so in an assumption; it is not a question.  And the shell's footnotes:
  {{shell_footnotes}}
  A footnote is the shell's text as it is: never reworded, none added.  A
  footnote of a statistic the table does not show (`SD = Standard
  deviation.` under an AE table) is dropped, with an assumption that says
  so;
- a cell template is Python's `format()` of a number with tflspec's `%`:
  `.1f%` is the proportion times 100 with one decimal -- **no `%` sign**;
  a sign the shell shows is written after the brace.  The shell's form,
  as the cell template:
  - `xx (xx.x%)`: `"{n} ({p:.1f%}%)"`;
  - `xx (xx.x)`: `"{n} ({p:.1f%})"`;
  - `xx.x` (a percent alone): `"{p:.1f%}"`.
  `{p:.1%}` is not one -- the build stops (`Unknown format spec '.1'`);
- **the shell's cell form against the study's**: `study_facts.md` says
  the study's count cell and how it prints.  When the shell's differs
  (`xx (xx.x%)` where the study prints `xx (xx.x)`), write the shell's
  for this report: a template's `count_cell` argument, or a report SPEC's
  `plan_cells: {categorical: ...}`.  When they agree, write none;
- **the N under the arm**: when the shell's column headers show
  `(N=xx)` under each arm and `study_facts.md` says the study's header
  has no N (and the template's own header does not have it -- `t_by_visit`
  and `t_shift` have it -- and each arm heads one value column, not a Value
  and a Change column under it), write this
  one item, nothing more of the header: `plan_col_header: {header: [{line:
  "1", cols: .values, span: each, text: "{col}\n(N={n})"}]}`.  The N is
  the report's `BIGN` analysis: when the report has none, add it (`id:
  BIGN`, `method: categorical`, `data:` the report's subjects data,
  `variables: [<the column variable>]`); without it the header prints
  `N=NA` and `tfl_check_spec()` warns;
- a `data:` definition that `code` makes may name its `population`: the
  set's subjects are made first and are in reach as `<dataset>_sub`
  (`adsl_sub`); its other fields (`where`, `add`, `derive` ...) stay blank.
- a text holding a comma, a colon or a `#` is quoted: `{left: "MedDRA
  version 27.0, fictional dictionary."}` -- unquoted, the text after the
  comma is lost and the check refuses the draft.

Not in a draft, ever: header rows (`plan_col_header`, but the N under the
arm above), pages (`plan_paginate_*`), blank rows, borders, fonts,
`plan_style`.  The study's copy of its series and the person's builder do those.
The column widths are in every table and listing draft, each from a
basis (the shell's proportions, else the content; ai/AGENTS.md, step 5):
for a table a `plan_columns` item in `content:`, `- plan_columns:
{widths: {...}}` -- never a template argument; `width:` for a listing
column.  A figure has no column widths: write none.
A zero count the SAP or the standard prints as `0`: a guarded list (a
guard sees the cell's statistics), a `plan_cells: {categorical:
[!r 'n == 0 ~ "0"', "{n} ({p:.1f%}%)"]}` item in `content:` -- never a
template's `count_cell`, which takes one text.
When the SAP prints a small percent as `<0.1%` (its own limit in place of 0.1), the cell has three lines:
`[!r 'n == 0 ~ "0"', !r 'p > 0 & p < 0.0005 ~ "{n} (<0.1%)"', "{n} ({p:.1f%}%)"]`.
A Mean (SD) cell whose SD the study's own SAP or conventions do not show
under a limit (say "an SD with fewer than two values") has the guard
before the template, with THAT limit (the `2` below is an example's):
`Mean (SD): [!r 'N < 2 ~ "{mean:.1f} (-)"', "{mean:.1f} ({sd:.2f})"]`.
With no such rule nothing is hidden; a template's default drops the SD
only at n = 1.
What the study's copy of its series already gives -- the cell rules, the
digits, in `spec/series/<series>/templates/style_table.yml` and the
templates it extends; `study_facts.md` states them -- is not written again; a
cell form or an N the shell shows otherwise is (above).
Nor what a template does by default: a template argument is written only
when its value differs (no list of every visit, no `plan_levels` of a
variable the table does not show, `plan_empty: {text: ...}` with no other
key).

Under a top-level `ai:` key: `assumptions` (what you took from a document,
`from: shell` / `SAP` / `define`; from a decision, `from: D<n>`; from the
usual convention for this kind of table, `from: "programmer convention"`;
or on your own after three rounds) and `confirm` (what the person decides
in the builder), as ai/AGENTS.md shows.  The order is always: the
documents, else the convention, else a question (ai/AGENTS.md, *Every
open point*).

## A draft, whole: the forms to copy

A table of statistics, as a report SPEC (an AE table by SOC and PT):

```yaml
id: T-14-3-1
kind: table
label: Treatment-Emergent Adverse Events by System Organ Class and Preferred Term
template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}
data:
  - {id: adsl_sub, from: ADSL, population: SAF}
  - {id: adae_sub, from: ADAE, subjects_in: adsl_sub, where: !r TRTEMFL == "Y"}
analysis:
  - id: AE
    method: hierarchical
    data: adae_sub
    by: [TRT01A]
    variables: [AEBODSYS, AEDECOD]
    args: !r over_variables = TRUE
content:
  - normalize_ard: {hierarchy: [AEBODSYS, AEDECOD], overall: Subjects with at least one TEAE}
  - table_plan: {cols: TRT01A, rows: {group1: AEBODSYS}}
  - plan_cells: {categorical: "{n} ({p:.1f%})"}
  - plan_sort: {keys: [.overall, group1, .depth, -n, label]}
page:
  titles:
    "1": {center: Table 14.3.1}
    "2": {center: Treatment-Emergent Adverse Events by System Organ Class and Preferred Term}
    "3": {center: Safety Analysis Set}
  footer:
    "1": {left: "MedDRA version 27.0, fictional dictionary."}
ai:
  assumptions:
    - {where: data, item: where, assumption: "treatment-emergent is TRTEMFL == 'Y'", value: "TRTEMFL == \"Y\"", from: D3}
  confirm:
    - {where: analysis, item: denominator, why: "the shell shows n (%) but not whether the % is of the arm or of all"}
```

The same table with a template (the required arguments -- `population`, `param`
where the template has no default for them -- and the source datasets, `from` and (where the template has it) `subject_from`, also
at their defaults, always; the others only when they
differ from the template's default; nothing the template does on its own):

```yaml
id: T-14-3-1
kind: table
label: Treatment-Emergent Adverse Events by System Organ Class and Preferred Term
template:
  name: tflspec_v1/t_hierarchy
  population: SAF
  from: ADAE
  subject_from: ADSL
  by: TRT01A
  hierarchy: [AEBODSYS, AEDECOD]
  any_row: true
  any_row_label: Any TEAE
data:
  - {id: rec_sub, where: !r TRTEMFL == "Y"}
page:
  titles:
    "1": {center: Table 14.3.1}
    "2": {center: Treatment-Emergent Adverse Events by System Organ Class and Preferred Term}
```

An analysis data made by code (a per-subject worst category), its
population named so that `adsl_sub` is in reach; the analysis then reads
it by `data`, with no `dataset` and no `population` of its own:

```yaml
data:
  - id: lb_worst
    from: ADLB
    population: SAF
    code: !r 'post <- dplyr::filter(adlb, USUBJID %in% adsl_sub$USUBJID, ONTRTFL == "Y"); dplyr::summarise(dplyr::group_by(post, USUBJID, TRT01A, PARAMCD), WORST = max(ANRIND), .groups = "drop")'
analysis:
  - {id: SHIFT, method: categorical, data: lb_worst, by: [TRT01A, PARAMCD], variables: [WORST], denominator: column}
```

A figure from a series template (`tflspec_v1/f_km`, made of cards): the
template by `name` and its arguments beside it.  The template reads and
selects its own data: the endpoint is its required `param` argument, the
analysis set its required `population` argument (each written once,
beside `name`), a record condition the shell names its `where` argument.
**No `data:` map and no `plot:`**: a `data:` map (`{source: ..., steps: ...}`)
is a check error, and a figure made of cards does not read `plot:`.  Its
own data, if it needs any, are data rows (a flat list under `data:`, as a
table's).  The axis titles, limits and the legend are the template's
arguments (`x_label`, `y_label`, `x_max`, `y_max`, `legend_position`).
The template makes the time unit and the fit (`survfit`) itself.

```yaml
id: F-14-2-2
kind: figure
label: "Kaplan-Meier Plot of Overall Survival"
template:
  name: tflspec_v1/f_km
  from: ADTTE
  subject_from: ADSL
  population: ITT
  param: OS
  by: TRT01P
  time_unit: months
  legend_position: inside
  x_label: "Time (Months)"
  y_label: "Survival Probability"
page:
  titles:
    "1": {center: "Figure 14.2.2"}
    "2": {center: "Kaplan-Meier Plot of Overall Survival"}
```

A figure's draft goes into the program as you write it, so the build holds
it to these rules (every agent of tflspec#512 tripped on them):

- A data row's `then:` text is pasted as it is.
- The `args` of a `content:` item are a mapping, one key an argument; an R value is `!r` (`breaks: !r c(0.5, 1, 2)`,
  `axis.text.x: !r element_text(angle = 45)`); a plain value is plain
  (`scales: free_x`, not `'"free_x"'`).
- A list of numbers under `template:` (`x_breaks: [0.25, 0.5, 1, 2, 4]`)
  is several numbers.

## The fields, exactly

`data` (a table's or listing's flat list of definitions), one item each: `id`, `from` (a dataset of
`spec/data.yml`, or an analysis data above it), `population`, `subjects_in`,
`where`, `add`, `derive`, `arrange`, `keep`, `distinct`, `code` -- no other key (a data has no
`label`: its `id` names it; a note is a YAML comment).
`population` and `subjects_in` are one or the other; with `code`, only `id`,
`from` and `population`.
Every data row that is not the subjects' own row (the one with `population`) names its
subjects: `subjects_in: <the subjects row's id>`, or `subjects_in: none` for every subject
of the dataset. A row without it is kept to the subjects of `adsl_sub` when the report has
such a row, else it reads every subject.
`arrange` is the rows' order, a list of columns (of the data so far, after `derive`),
`-COL` for descending (`arrange: [USUBJID, -ASTDT]`): write a listing's sort here, in
the data, not in `code`; `distinct` then keeps the first row in that order.

`analysis`, one item each: `id`, `method`, `data` (the id of a data row of
this report; no `dataset`, no `population`: the set is on the row), `where`, `by`, `variables`, `strata`,
`overall`, `denominator`, `args`, `statistics`, `label`, `parent`,
`records`, `groups`, `optional`, `formats`, `post`, `code`, `purpose`,
`reason` -- no other key.  `method` is one of: continuous, categorical,
dichotomous, missing, hierarchical, max, subjects, total_n,
proportion_ci, mean_ci, ttest, wilcox, chisq, fisher, cmh, prop_diff,
lsmeans, lsmeans_diff, adjusted_means, km, logrank, abnormal, incidence_rate, regression,
anova, kruskal, paired_ttest, paired_wilcox, mcnemar, km_diff,
hierarchical_count, onesample_ttest, onesample_wilcox, smd, poisson,
oneway, aov, mcnemar_long, records, labels, nested_models,
regression_basic, cohens_d, hedges_g, paired_cohens_d, paired_hedges_g,
mood, vif, wald, stack, subgroups, pairwise (a `parent`'s), custom (or a `pkg::function` the instructions list).  `denominator` is `population`,
`row`, `column`, `cell`, or an analysis data's id.  For a percent of the
subjects tested, name a data row of its own, never a record row (one with
several records a subject): `{id: lb_den, from: <the records>, distinct:
[USUBJID, PARAMCD]}`; for a laboratory shift take the template
`tflspec_v1/t_lab_shift` or `tflspec_v1/t_lab_shift_grade`, which do it
themselves.

`table_plan`: `cols` names a `by` variable of the analyses (the arms),
`rows` the variables or the groups (`{group1: AEBODSYS}`); the levels of
the `variables` are rows, never columns -- a column by a variable's level
needs that variable in `by`.

## What shells often ask for, and the item that does it

- **The rows ordered by one column's count** (the SOCs and PTs by the
  Drug A 20 mg column, most first, ties alphabetical): `plan_sort: {keys:
  [.overall, "-n@group1[Drug A 20 mg]", group1, .depth, "-n[Drug A 20 mg]",
  label]}` -- `-n@group1[<column>]` orders the SOCs by their own count in
  that column, `group1` right after it keeps each SOC's rows together when
  two SOCs have the same count (without it their rows mix), `-n[<column>]`
  the PTs by theirs; `-n` alone is the count over every column.  `group1`
  alone in place of the `@` key keeps the SOCs alphabetical, whatever the
  PTs are sorted by.
  With the template `tflspec_v1/t_hierarchy`, its `sort_column` argument names the column whose count orders the rows.
- **Digits that differ by parameter** (an example, a lab table: ALT one
  decimal, BILI three; the digits are the define's or the shell's): by the parameter as the ARD holds it -- the variable the
  analyses' `by` names, each value its code as the data has it, not the
  label a code list prints.  On the `t_by_visit`
  template, its `formats` argument by the parameter's code (`PARAMCD`):
  `formats: {ALT: {mean: 1, sd: 2, median: 1, min: 0, max: 0}, BILI:
  {mean: 2, sd: 3, median: 2, min: 1, max: 1}}` -- a parameter it leaves
  out keeps the template's (one decimal, the SD two); its cells are
  written without digits, so leave them as they are.  The same as an
  item, on a template or a report SPEC: `plan_digits: {PARAMCD: {ALT: {mean:
  1, sd: 2}, BILI: {mean: 2, sd: 3}}}`, the key a variable of the
  analyses' `by` (`PARAM: {...}` matches nothing when the analyses are by
  `PARAMCD`, as `t_by_visit`'s and `t_shift`'s are, and stops the build).
  A report SPEC's own cells: guarded cell templates, one a parameter, the
  last one for the rest -- `plan_cells: {continuous: [!r 'PARAMCD ==
  "ALT" ~ "{mean:.1f} ({sd:.2f})"', !r 'PARAMCD == "BILI" ~ "{mean:.3f}
  ({sd:.4f})"', "{mean:.2f} ({sd:.3f})"]}` (a guard is `<row key> ==
  "<value>" ~ "<template>"`, as `!r`).  The same list under one row's
  label when only that row differs: `continuous: {"Mean (SD)": [!r '...',
  "..."], Median: "{median:.1f}"}` (not the label as an entry of its own:
  `plan_cells: {"Mean (SD)": [...]}` is refused).  A guard compares the
  value as the ARD holds it: the code, with a code list too (`PARAMCD ==
  "BILI"`, not `"Bilirubin (umol/L)"`); a guard on the label matches
  nothing and every row takes the last template.  `plan_digits` by a
  value gives digits only to a cell written without them (`{mean}
  ({sd})`), as `t_by_visit`'s are; a cell with its own (`{mean:.1f}`)
  keeps them.
  A template's `cells:` argument (a map, label to cell template) replaces
  the template's whole map: write every row the table shows, in order
  (`n`, `Mean (SD)`, `Median`, `Min, Max`), the guarded one as a list
  under its own label; a row left out is not printed.
- **Every row the shell shows** (Race's Multiple, ECOG 0 to 3): each
  value in `codelists` (value and label, in the shell's order) -- a value
  the data does not have too: it prints as a 0 row.  A value left out of
  the code list has no row.  A variable's heading as the shell's (`Baseline
  ECOG performance status, n (%)`), in the template's `labels` -- without
  it the heading is the variable's name.
- **A title line that changes with the page** ("Parameter: <PARAM>", one
  parameter a page): the templates `t_by_visit` and `t_shift` do it
  themselves (`param_var`, `page_heading`); else `plan_paginate_rows: {page_by: [PARAMCD], heading:
  "Parameter: {PARAM}", heading_at: title}` -- the heading goes under the
  report's titles on each page, as their last line.  A shell with the
  Parameter line **above** the population line writes it where it is, a
  `page: titles` row whose whole text is `{PAGE_HEADING}` (`"3": {left:
  "{PAGE_HEADING}"}` between the shell's second and its population line;
  the row's alignment is the line's).  With no such row the heading is the
  last title line; `{PARAM}` is that page's value of the
  column.  `page_by` names a column the table holds, as it holds it: a
  `table_plan` whose `rows: {group1: PARAM}` makes the column `group1`,
  so `page_by: [group1]`, `heading: "Parameter: {value}"` and
  `plan_hide: {cols: [group1]}` (a `page_by: [PARAMCD]` there is not
  found and the build fails).  Group by the label (`PARAM`) when the
  heading shows the label.  Several keys: `page_by: [ANALYTE, RENALGR]` and a heading of two
  lines, `"Analyte: {ANALYTE}
Group: {RENALGR}"`.
- **Every subject** (a report of all subjects, no flag): the subjects
  row's `population: ALL` (or the template's `population: ALL`) -- the
  study's `spec/data.yml` lists it beside the flags' sets.
- **A p-value column** (a test of each variable between the arms, beside
  the counts): one analysis a test, the same `by` and `variables` as the
  counts', and a comparison column that reads its record --
  `analysis: [..., {id: P_SEX, method: fisher, data: adsl_sub, by:
  [TRT01A], variables: [SEX]}, {id: P_AGE, method: kruskal, data: adsl_sub,
  by: [TRT01A], variables: [AGE]}]` and
  `plan_compare: {p: [!r 'p.value < 0.001 ~ "<0.001"', "{p.value:.3f}"]}`
  (the column's name is yours: `p`, `pvalue`; the usual form is `<0.001`
  below 0.001, else 3 decimals, the SAP's own limit and decimals when it
  gives them -- write the limit, never `"{p.value:.3f}"` alone, which
  prints `0.000`).  The methods: `fisher`, `chisq`
  (categorical), `ttest` (two arms), `wilcox`, `kruskal`, `oneway`
  (continuous, any number of arms).  A method whose note says "by and
  variables blank" (`oneway`, `aov`, `anova`, `lsmeans_diff`,
  `regression` ...) takes a formula or a model in `args` instead, and no
  `by` or `variables`: `{id: P_AGE, method: oneway, data: adsl_sub,
  args: !r 'formula = AGE ~ TRT01A'}`.  The p-value goes
  on the variable's first row; a p-value the shell puts on a row of its
  own is a question.
- **The arms in their order**: the data's order (TRT01AN beside TRT01A)
  is the program's default; write a code list (`codelists: {TRT01A:
  [...]}`) only when the shell's order or labels differ from the data's.
- **A table with a second block of rows under it** (a listing of the
  values and their summary): `plan_append` with its own `data` and
  `content` (the instructions' item list), after the first table's items.
- **PK concentrations by subject with their summary** (a row a subject
  `ID/Age/Sex`, the time points across, BLQ; N, Mean, SD ... under them, a
  page an analyte and arm): the template `tflspec_v1/t_pk_conc` does it (its
  `from`, `across`, `by`, `param_var`, `value`, `blq`); else write the
  report on `[<series>/page_standard, <series>/style_table]` with its own `data`, `analysis` and
  `content` items, the page groups by `page_by` (the shell says the rest).
- **A shift table of counts** (baseline category down, worst post-baseline
  category across): the template `tflspec_v1/t_shift` (its
  `from`, `by`, `baseline`, `post`, `param_var`) counts a subject once a
  parameter, with a row for the subjects with no baseline category
  (`missing_row`) and a page a parameter; the records the study counts (the
  parameters, the records after baseline) are the report's own row of the
  same id: `data: [{id: rec_sub, where: !r ...}]` (its `where` is added to
  the template's condition; both hold).
- **A laboratory shift table**: by the reference range (Low, Normal, High) the
  template `tflspec_v1/t_lab_shift`, by the toxicity grade the template
  `tflspec_v1/t_lab_shift_grade` (`param`, `where` for the records counted);
  both divide by the subjects tested, so no `denominator` is written.
- **A shift table with percents of the Total row** (the % of the arm's
  subjects with a post-baseline value for the parameter, the Missing row
  among them): the template `tflspec_v1/t_shift` with a cell with `{p}`:

  ```yaml
  template:
    name: tflspec_v1/t_shift
    population: SAF
    from: ADLB
    by: TRT01A
    count_cell: "{n} ({p:.1f%}%)"
  data:
    - {id: rec_sub, where: !r 'PARAMCD %in% c("ALT", "AST", "BILI", "HGB", "NEUT", "PLAT") & ONTRTFL == "Y"'}
  ```

  A zero count the SAP prints as `0`: the cell a guarded list, a
  `plan_cells: {categorical: [!r 'n == 0 ~ "0"', "{n} ({p:.1f%}%)"]}` item
  in `content:` (`count_cell` takes one text).

- **A figure's time axis**: its label carries the unit, `Time (Months)`
  (the data's `AVALU`), never `Time` alone.  A template's own argument
  (`censor_mark`, `risktable`) says what the figure shows.  A figure
  from a series template (`tflspec_v1/f_km`) reads no `plot:`: the look
  the shell asks for is the template's arguments under `template:`
  (`x_label`, `y_label`, `x_max`, `y_max`, `legend_position`).  Set one
  thing in one place only.  A `content:` item (a layer of the
  figure's own, `- geom_hline: {yintercept: 0.5, linetype: dashed}`) is for
  what no argument or setting does -- never both for one thing.
- **A listing**: a listing column's `width:` in the shell's proportions,
  wide enough for its longest value (a subject id on one line) and its
  heading's longest word -- a short column too (`Age/Sex`, `64/M`: about
  10).  The widths are scaled to the page, so their sum fits it (a
  landscape page about 120 characters): the room comes from the long
  text column, not the short ones; a column
  heading's line breaks as the shell's, `"Start Date\n(Study
  Day)"`; a mark after a term with its space, `paste0(AEDECOD, " #")`; a
  missing date blank, `ifelse(is.na(ASTDT), "", format(ASTDT, ...))`.

## SAS and R: missing values first

Shells and SAPs are often written in SAS.  R treats a missing value
otherwise, and a condition copied as it is can keep no record.

- **A blank is `NA`.**  The setup reads every blank text value of the
  ADaM (SAS's `''`) as `NA` (`dplyr::na_if(x, "")`): a flag is `"Y"` or
  `NA`.  `x == ""` finds nothing; SAS `missing(x)` and `x = ''` are
  `is.na(x)`.
- **A comparison with `NA` is `NA`, and a `where` drops the row.**
  SAS `ABLFL ne 'Y'` keeps the blanks; R `ABLFL != "Y"` drops them, and
  keeps no record when ABLFL is blank on every other row.  Write
  `!ABLFL %in% "Y"`.  SAS `x not in ('A', 'B')` is `!x %in% c("A",
  "B")`; `in` is `%in%` (`%in%` is never `NA`: a missing value is simply
  not in the list).
- **A missing number.**  SAS takes it as smaller than every number
  (`AVAL < 5` keeps it); R's `AVAL < 5` is `NA` and drops it.  Keep the
  SAS meaning only when the shell means it: `is.na(AVAL) | AVAL < 5`.
- **Sorting.**  SAS sorts missing values first; `dplyr::arrange()` puts
  `NA` last and `sort()` drops it.  A shell's order is written as an
  order (a code list, a `sort`), not left to the data.
- **Counting.**  `sum(x == "Y")`, `mean(AVAL)` and `max(AVAL)` are `NA`
  when one value is; `table()` leaves `NA` out.  In your own code write
  `sum(x %in% "Y")`, `mean(AVAL, na.rm = TRUE)`.  A template counts its
  missing values itself (the Missing row, `missing_row`).

## Easy mistakes (the check refuses these)

| wrong | right |
|---|---|
| `{left: MedDRA version 27.0, fictional dictionary.}` | `{left: "MedDRA version 27.0, fictional dictionary."}` -- a comma, a colon or `#` in a text: quote it |
| `label: Shift Table of Laboratory Values: Baseline versus Worst` | `label: "Shift Table of Laboratory Values: Baseline versus Worst"` -- `: ` inside a value is a YAML error; quote every free text |
| `template: {name: tflspec_v1/f_km, ...}` with a `data:` map (`{source: ..., steps: [...]}`), or with `plot:` | the template's arguments only -- `param`, `population`, `where`, `x_label`, `y_label`, `legend_position`; no `data:` map and no `plot:`: the template's own data rows do the rest
| `where: !r TRTEMFL == "Y"` (works, but needs no tag) | `where: TRTEMFL == "Y"` -- a condition is written bare (names, numbers, strings, `== != < <= > >=`, `& \| !`, `%in% c(...)`, `is.na()`, parentheses); R beyond that (`between()`) carries `!r` |
| an analysis with `dataset: ADSL` or `population: SAF` | `data: <row id>` alone: the set is on the data row (`population:`) |
| an analysis data with `code` **and** `where` / `add` / `derive` | `code` with `id`, `from`, `population` only |
| `table_plan: {cols: [TRT01A, WORST]}` with `variables: [WORST]` | `cols: TRT01A` -- a variable's levels are rows; to have them across, put the variable in `by` |
| `plan_cells: {categorical: {n} ({p:.1f%})}` | `plan_cells: {categorical: "{n} ({p:.1f%})"}` -- braces in a text: quote it |
| `"{n} ({p:.1%})"` | `"{n} ({p:.1f%}%)"` -- `.1%` is not a tflspec format; `.1f%` prints no sign, so the shell's `%` goes after the brace |
| a key of your own (`notes:`, `comment:`, `denominator_note:`) | none: a key the schema does not have is refused; a note is an `ai: assumptions` or `ai: confirm` item |
| `population: Safety Analysis Set` | the subjects row's `population: SAF` (`data: [{id: adsl_sub, from: ADSL, population: SAF}]`) or the template's `population` argument -- the id from `spec/data.yml`; never a top-level `population:` |
| `common: {population: SAF, treatment: TRT01A, population_label: ...}` | no `common`: the set on the subjects row (or the template's `population`), the arm in `table_plan: {cols: TRT01A}` and the analyses' `by`, the label in `tokens: {OUTPUT_POPULATION: ...}` |
| `ard: {analysis_data: [...], analyses: [...]}` | `data: [...]` (the definitions) and `analysis: [...]` |
| `ard: {analyses: [...]}` (and `template: {ard: ...}`) | `analysis: [...]`: the same list under `analysis:`; `ard:` is not read |
| `analysis: {analyses: [...]}` | `analysis: [...]`: the list itself; the map of only `analyses:` is not read |
| `data: {source: ard}` in a table | nothing: a table always reads its ARD |
| a table's rework steps under `data:` or `ard: data:` | the first item of `content:`: `- rework: {steps: [...]}` |
| `kind: Table` | `kind: table` |

## Before you save a draft: read it once more

1. Every key is one the schema or this file names; none of your own.
2. Indentation is two spaces a level; a list is `- ` items or `[a, b]`.
3. Every free-text value (`label`, titles, footnotes, assumption text)
   is in double quotes -- always one with `: ` or `#`, one starting with
   `[ { * & ! | > ' " % @`, or yes / no / on / off or a number meant as
   text; R code has `!r`.
4. `id` is the report's id as the request gives it; the file is `<id>.yml`.
5. Each analysis reads a data row by `data` (no `dataset`, no
   `population`); each `data` names a data row of this report; each variable is in
   `ai/adam_summary.md` or made by a `code` / `derive` of this report.
6. `table_plan` `cols` is a `by` variable; `rows` are variables or groups.
7. Nothing of the look; the digits only where the shell shows them.
8. `ai:` is the last top-level key: `assumptions` (each with `from` when
   from a decision) and `confirm`.
9. A figure from a series template (`tflspec_v1/f_km`) has no `data:`
   map and no `plot:`: the endpoint is its `param` argument, the
   analysis set its `population` argument, the axes and legend its
   arguments.
