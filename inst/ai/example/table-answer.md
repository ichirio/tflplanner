# The table task's example answer

Two report files of tflspec's oncology sample study, shown in the `table`
prompt as the shape of an answer (`tfl_ai_prompt("table")`).

```yaml
tflspec_ai: {task: table, version: 1, outputs: [T-14-1-1, T-14-3-1]}
reports:
  - {id: T-14-1-1, title: Demographic and Baseline Characteristics, split: ~, toc: "14.1.1"}
  - {id: T-14-3-1, title: TEAEs by SOC and PT, split: ~, toc: "14.3.1"}
outputs:
  - id: T-14-1-1
    kind: table
    label: Demographic and Baseline Characteristics
    template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}
    data:
      - {id: adsl_sub, from: ADSL, population: SAF}
    analysis:
      - {id: N, method: total_n, data: adsl_sub}
      - {id: AGE, method: continuous, data: adsl_sub, by: [TRT01A], overall: true, variables: [AGE]}
      - {id: CAT, method: categorical, data: adsl_sub, by: [TRT01A], overall: true, variables: [SEX, AGEGR1, RACE]}
    codelists:
      SEX:
        - {value: M, label: Male}
        - {value: F, label: Female}
    content:
      - table_plan: {cols: TRT01A, rows: {group: variable}}
      - plan_cells:
          continuous: {n: "{N:.0f}", Mean (SD): "{mean:.1f} ({sd:.2f})", Median: "{median:.1f}", "Min, Max": "{min:.0f}, {max:.0f}"}
      - plan_total: {label: Total}
      - plan_labels: {AGE: Age (years), SEX: "Sex, n (%)", AGEGR1: "Age group, n (%)", RACE: "Race, n (%)"}
      - plan_levels: {variable: [AGE, SEX, AGEGR1, RACE], TRT01A: [Drug X, Control]}
      - plan_col_header:
          header:
            - {line: "1", cols: .values, span: each, text: "{col}"}
            - {line: "2", cols: row_label, text: Characteristic}
            - {line: "2", cols: .values, span: each, text: "(N={n})"}
    page:
      titles:
        "1": {center: Table 14.1.1}
        "2": {center: Demographic and Baseline Characteristics}
        "3": {center: Safety Population}
  - id: T-14-3-1
    kind: table
    label: Treatment-Emergent Adverse Events by System Organ Class and Preferred Term
    template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}
    data:
      - {id: adsl_sub, from: ADSL, population: SAF}
      - {id: adae_sub, from: ADAE, subjects_in: adsl_sub, where: !r TRTEMFL == "Y"}
    analysis:
      - {id: AE, method: hierarchical, data: adae_sub, by: [TRT01A], variables: [AEBODSYS, AEDECOD], args: !r over_variables = TRUE}
    content:
      - normalize_ard: {hierarchy: [AEBODSYS, AEDECOD], overall: Subjects with at least one TEAE}
      - table_plan: {cols: TRT01A, rows: {group1: AEBODSYS}}
      - plan_levels: {TRT01A: [Drug X, Control]}
      - plan_sort: {keys: [.overall, group1, .depth, -n, label]}
      - plan_col_header:
          header:
            - {line: "1", cols: row_label, text: System Organ Class}
            - {line: "1", cols: .values, span: each, text: "{col}"}
            - {line: "2", cols: row_label, text: "  Preferred Term"}
            - {line: "2", cols: .values, span: each, text: "(N={n})"}
    page:
      titles:
        "1": {center: Table 14.3.1}
        "2": {center: Treatment-Emergent Adverse Events by System Organ Class and Preferred Term}
        "3": {center: Safety Population}
      footnotes:
        "1": {left: A subject is counted once in a system organ class and once in a preferred term.}
assumptions:
  - {output_id: T-14-1-1, where: analysis, item: arm, assumption: "Treatment variable for the columns: TRT01A (actual), because the analysis set is the safety set (SAF)", value: TRT01A, question: "Actual (TRT01A) or planned (TRT01P) treatment?"}
  - {output_id: T-14-3-1, where: data, item: where, assumption: "treatment-emergent is TRTEMFL == 'Y'", question: "Is TRTEMFL the treatment-emergent flag?"}
```
