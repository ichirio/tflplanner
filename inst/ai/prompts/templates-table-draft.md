An example: a demographics table as its template (`spec/outputs/T-14-1-1.yml`), and the adverse events by SOC / PT with one argument that differs (`spec/outputs/T-14-3-1.yml`) -- one file a report.

```yaml
id: T-14-1-1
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
    "1": {center: "Table 14.1.1"}
    "2": {center: "Demographic and Baseline Characteristics"}
```

```yaml
id: T-14-3-1
kind: table
label: "Treatment-Emergent Adverse Events by System Organ Class and Preferred Term"
template:
  name: tflspec_v1/t_hierarchy
  population: SAF
  from: ADAE
  subject_from: ADSL
  by: TRT01A
  hierarchy: [AEBODSYS, AEDECOD]
  any_row: true
  any_row_label: "Subjects with at least one TEAE"
data:
  - {id: rec_sub, where: !r TRTEMFL == "Y"}
page:
  titles:
    "1": {center: "Table 14.3.1"}
ai:
  assumptions:
    - {where: template, item: t_hierarchy, assumption: "the standard SOC / PT table: the shell has the same rows and columns", value: tflspec_v1/t_hierarchy}
```
