## Templates first

These figure templates are available: a figure kind written from a few arguments (listed below). When one fits the figure, answer with it instead of a design:

- After the header: `template: {name: <template>, <argument>: <value>, ...}` -- a mapping with the arguments beside `name`, unlike a design's `template` (a preset's name). Always give the required arguments (marked * below: `population`, `param`) and the source datasets (`from`, and `subject_from` where the template has it, also when they are the default); give any other argument only when it differs from the default.
- No `data:` map and no `plot`: the template's rows make its data from its arguments (`from`, `subject_from`, `param`; the analysis set is its `population`), and its axes and legend are its arguments too (`x_label`, `y_label`, `x_max`, `y_max`, `legend_position`). The check refuses an answer with a template and a `data:` map or `plot`. A row of the figure's own is a data row in a flat `data:` list.
- `layers`: only the figure's own items, for what the template does not draw (a reference line, a label), each as a design's layer.
- Then `assumptions`, as always.
- When no template fits, answer with the design, as the schema above says (the series' most basic figure template, written as its own layers).
- An argument a template does not list is an error. Name only the templates and arguments below.
- Kaplan-Meier figures: `tflspec_v1/f_km`, with `by` (the curves' variable, required), `population` (required: the analysis set, no default), `param` (required: the PARAMCD of the endpoint, no default), `time_unit`, `x_label`, `y_label` and `legend_position` as arguments. The look (censor marks' shape, line widths, palette, theme) is the study's figure style, not an argument.

An example: Kaplan-Meier curves of progression-free survival by arm, with a dashed line at the median. The template reads ADTTE's PFS records of the analysis set's subjects and makes the fit; the dashed line is the figure's own layer.

```yaml
tflspec_ai: {task: figure, version: 1, output_id: F-14-2-1}
template:
  name: tflspec_v1/f_km
  from: ADTTE
  subject_from: ADSL
  population: FAS
  param: PFS
  by: TRT01A
  time_unit: months
  legend_position: inside
layers:
  - {layer: geom_hline, yintercept: 0.5, linetype: dashed}
assumptions:
  - {output_id: F-14-2-1, where: template, item: km_simple, assumption: the shell is the KM plot by arm in months, with the legend inside, question: ~}
```
