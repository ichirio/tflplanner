Here is F-14-2-2, a template report.

```yaml
tflspec_ai: {task: figure, version: 1, output_id: F-14-2-2}
template:
  name: tflspec_v1/f_km
  from: ADTTE
  subject_from: ADSL
  population: ITT
  param: OS
  by: TRT01P
  time_unit: months
  x_label: Time (Months)
  y_label: Survival Probability
  legend_position: inside
assumptions:
- {output_id: F-14-2-2, where: template, item: arm, assumption: "the curves by the planned treatment, TRT01P (the Intent-To-Treat population)", question: "Planned (TRT01P) or actual (TRT01A) treatment for the curves?"}
- {output_id: F-14-2-2, where: template, item: time, assumption: "the time axis in months, as the shell's; AVAL is converted from its unit (AVALU)", question: "Is OS's AVAL in months?"}
- {output_id: F-14-2-2, where: template, item: x axis, assumption: "the x axis' breaks are the template's default; the shell gives none", question: "Ticks every 6 months?"}
```
