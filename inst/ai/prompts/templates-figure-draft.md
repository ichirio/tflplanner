An example: Kaplan-Meier curves of progression-free survival by arm, with a dashed line at the median (`spec/outputs/F-14-2-1.yml`).  The template reads its own data: the endpoint is its `param` argument and the analysis set its `population` argument -- no `data:` map (a check error) and no `plot:` (a figure of cards does not read it); the axis titles, limits and the legend are its arguments (`x_label`, `y_label`, `x_max`, `legend_position`).  A row of its own would be a data row in a flat `data:` list.  A `content:` item adds a layer after the template's (`- geom_hline: {...}`).

```yaml
id: F-14-2-1
kind: figure
label: "Kaplan-Meier Plot of Progression-Free Survival"
template:
  name: tflspec_v1/f_km
  from: ADTTE
  subject_from: ADSL
  population: FAS
  param: PFS
  by: TRT01A
  time_unit: months
content:
  - geom_hline: {yintercept: 0.5, linetype: dashed}
page:
  titles:
    "1": {center: "Figure 14.2.1"}
ai:
  assumptions:
    - {where: template, item: km_simple, assumption: "the KM plot by arm in months, the legend at the bottom", value: tflspec_v1/f_km}
```
