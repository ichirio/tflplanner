## Templates first

These figure templates are available: a figure kind written from a few arguments (listed below). When one fits the figure, answer with it instead of a design:

- After the header: `template: {name: <template>, <argument>: <value>, ...}` -- a mapping with the arguments beside `name`, unlike a design's `template` (a preset's name). Always give the required arguments (marked * below: `population`, `param`) and the source datasets (`from`, and `subject_from` where the template has it, also when they are the default); give any other argument only when it differs from the default.
- `data`: the data stage, when the template's arguments do not hold it (the Kaplan-Meier types): a design's data steps -- `read`, `param`, `filter`, `derive` -- before the template's call (the analysis set is the report's, the request's: the program joins the records to its subjects; never a step -- no `join` to ADSL's set, no `flag` on its flag), which makes the rest (the time's unit, the fit).  With a template, never write the call's own steps (`time_unit`, `survfit`, the statistics) in `data.steps`: the check refuses a draft that does.
- `layers`: only the figure's own items, for what the template does not draw (a reference line, a label), each as a design's layer.
- Then `assumptions`, as always.
- When no template fits, answer with the design, as the schema above says (the series' most basic figure template, written as its own layers).
- An argument a template does not list is an error. Name only the templates and arguments below.
- Kaplan-Meier figures: `tflspec_v1/f_km`, with `by` (the curves' variable, required), `population` (required: the analysis set, no default), `param` (required: the PARAMCD of the endpoint, no default), `time_unit`, `x_label`, `y_label` and `legend_position` as arguments. The look (censor marks' shape, line widths, palette, theme) is the study's figure style, not an argument.

An example: Kaplan-Meier curves of progression-free survival by arm, with a dashed line at the median.  The `data` steps are the data stage only -- `read`, `param` (the analysis set is the report's, never a step); the template makes the time unit and the fit (`survfit`): never write those, and never leave `data` out.

```yaml
tflspec_ai: {task: figure, version: 1, output_id: F-14-2-1}
data:
  - {step: read, dataset: ADTTE}
  - {step: param, value: PFS}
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
