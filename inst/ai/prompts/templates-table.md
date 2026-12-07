## Templates first

These templates are available: a report kind written from a few arguments (the templates are listed below). When one fits a report, write that report as the template, not as its analyses and items:

- `template: {name: <template>, <argument>: <value>, ...}` (the arguments beside `name`) in place of `analysis`, `data` and the template's `content`. Give only the arguments the shell asks to differ from the default; the analysis set goes in the report's `common: {population: <id>}` (or the `population` argument; `demog` and `stf_t02_demog` take it from the report's `common: population` only). `demog` and `stf_t02_demog` need `by` and `continuous` and/or `categorical` (no default variables), in `analysis:`.
- Keep `id`, `kind`, `label`, `common`, `codelists` and `page` as for any report.
- `content`: only the report's own items, for what the template does not do (an item of the same function changes the template's: `plan_labels`, `plan_cells` ... merged by key).
- When no template fits, or the shell needs analyses no template has, write the report as the schema above says (a report SPEC) on the series' most basic template, written as its own items (or the nearest template, the page differences as override cards after the report's own items). Never mix: a report has `template` or `analysis`, not both.
- An argument a template does not list is an error. Name only the templates and arguments below.

An example: a demographics table as its template, and the adverse events by SOC / PT with one item of its own.

```yaml
tflspec_ai: {task: table, version: 1, outputs: [T-14-1-1, T-14-3-1]}
outputs:
  - id: T-14-1-1
    kind: table
    label: "Demographic and Baseline Characteristics"
    common: {population: SAF}
    template:
      name: demog
      by: TRT01A
      continuous: [AGE]
      categorical: [AGEGR1, SEX, RACE]
    page:
      titles:
        "1": {center: Table 14.1.1}
        "2": {center: Demographic and Baseline Characteristics}
  - id: T-14-3-1
    kind: table
    label: "Treatment-Emergent Adverse Events by System Organ Class and Preferred Term"
    common: {population: SAF}
    template:
      name: hierarchical
      hierarchy: [AEBODSYS, AEDECOD]
      where: TRTEMFL == "Y"
      any_row: true
      any_row_label: "Subjects with at least one TEAE"
    content:
      - plan_paginate_rows: {max_rows: 18}
    page:
      titles:
        "1": {center: Table 14.3.1}
assumptions:
  - {output_id: T-14-3-1, where: template, item: hierarchical, assumption: "Template: the standard SOC / PT table, because the shell has the same rows and columns", value: hierarchical, question: ~}
```
