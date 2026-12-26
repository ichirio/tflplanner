Here is the figure, a template report on tflspec_v1/f_km.

```yaml
tflspec_ai: {task: figure, version: 1, output_id: F-14-2-1}
template:
  name: tflspec_v1/f_km
  from: ADTTE
  population: ITT
  param: OS
  by: TRT01P
  time_unit: months
  x_label: Time (Months)
  y_label: Survival Probability
  legend_position: inside
content:
- geom_hline: {yintercept: 0.5, linetype: dashed}
assumptions:
- "The SAP does not say where the legend goes; inside the plot as in the shell."
```
