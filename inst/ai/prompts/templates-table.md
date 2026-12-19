## Templates first

These templates are available: a report kind written from a few arguments (the templates are listed below). When one fits a report, write that report as the template, not as its analyses and items:

- `template: {name: <template>, <argument>: <value>, ...}` (the arguments beside `name`) in place of `analysis`, `data` and the template's `content`. Always give the required arguments (marked * below: the `population` of a template that has no default for it, `param`) and the source datasets (`from`, and `subject_from` where the template has it, also when they are the default); give any other argument only when it differs from the default. The analysis set is the template's `population` argument. `tflspec_v1/t_summary` needs `population`, `by` and `continuous` and/or `categorical` (no default variables).
- Keep `id`, `kind`, `label`, `codelists` and `page` as for any report.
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
    template:
      name: tflspec_v1/t_summary
      from: ADSL
      population: SAF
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
    template:
      name: tflspec_v1/t_hierarchy
      population: SAF
      from: ADAE
      by: TRT01A
      hierarchy: [AEBODSYS, AEDECOD]
      any_row: true
      any_row_label: "Subjects with at least one TEAE"
    data:
      - {id: rec_sub, where: !r TRTEMFL == "Y"}
    content:
      - plan_paginate_rows: {max_rows: 18}
    page:
      titles:
        "1": {center: Table 14.3.1}
assumptions:
  - {output_id: T-14-3-1, where: template, item: t_hierarchy, assumption: "Template: the standard SOC / PT table, because the shell has the same rows and columns", value: tflspec_v1/t_hierarchy, question: ~}
```
