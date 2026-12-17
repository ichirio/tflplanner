An example: Kaplan-Meier curves of progression-free survival by arm, with a dashed line at the median (`spec/outputs/F-14-2-1.yml`).  The `data` steps are the data stage only -- `read`, `param` (the analysis set is the report's, `population:` on its data, never a step); the template makes the time unit and the fit (`survfit`): never write those, and never leave `data.steps` out.  `plot:` changes the template's settings as a designed figure's `plot:` does (axis titles, limits and steps, the legend); a `content:` item adds a layer after the template's (`- geom_hline: {...}`).

```yaml
id: F-14-2-1
kind: figure
label: "Kaplan-Meier Plot of Progression-Free Survival"
template:
  name: tflspec_v1/f_km_fn
  from: ADTTE
  subject_from: ADSL
  population: FAS
  param: PFS
  by: TRT01A
  time_unit: months
data:
  source: code
  population: FAS
  steps:
    - {step: read, dataset: ADTTE}
    - {step: param, value: PFS}
plot: {legend: bottom}
content:
  - geom_hline: {yintercept: 0.5, linetype: dashed}
page:
  titles:
    "1": {center: "Figure 14.2.1"}
ai:
  assumptions:
    - {where: template, item: km_simple, assumption: "the KM plot by arm in months, the legend at the bottom", value: tflspec_v1/f_km_fn}
```
