## Templates first

These figure templates are available: a figure kind written from a few arguments (listed below). When one fits the figure, answer with it instead of a design:

- After the header: `template: {name: <template>, <argument>: <value>, ...}` -- a mapping with the arguments beside `name`, unlike a design's `template` (a preset's name). Give only the arguments the shell asks to differ from the default.
- `data`: the data stage, when the template's arguments do not hold it (the Kaplan-Meier types): a design's data steps -- `read`, `param`, `filter`, `derive` -- before the template's call (the analysis set is the report's, the request's: the program joins the records to its subjects; never a step -- no `join` to ADSL's set, no `flag` on its flag), which makes the rest (the time's unit, the fit).  With a template, never write the call's own steps (`time_unit`, `survfit`, the statistics) in `data.steps`: the check refuses a draft that does.
- `layers`: only the figure's own items, for what the template does not draw (a reference line, a label), each as a design's layer.
- Then `assumptions`, as always.
- When no template fits, answer with the design, as the schema above says (the series' most basic figure template, written as its own layers).
- An argument a template does not list is an error. Name only the templates and arguments below.
- Kaplan-Meier figures: `km`, with the form written as arguments.  The survival S(t): `y_type: survival, median_line: true, risk_table: true, ci: none, pvalue: true, censor_marks: true, legend: inside`.  The cumulative percentage 1 - S(t) (FDA STF Figures 1, 4 and 13): `y_type: risk, y_percent: true, ci: bars, risk_table: true, median_line: false, pvalue: true, censor_marks: false, legend: bottom`.  Give each of these arguments the shell does not change from the form it shows. `by` (the curves' variable) is required; the dataset, the analysis set and the parameter are `data` steps, not arguments. The look (censor marks' shape, line widths, palette, theme) is the study's figure style, not an argument. The risk table's heading prints "Number of Patients at Risk" unless the report sets it: either `plot: {risk_title: <the shell's heading>}` or the `risk_title` argument.
- FDA STF Figures 1, 4 and 13 are written as `km` with the cumulative form's arguments above, `data` steps (the parameter), `time_unit: weeks` and the axes' labels: see `system.file("extdata", "report-definitions", package = "tflspec")` (`stf_f01_km_disc.yml`, `stf_f04_km_ae_onset.yml`, `stf_f13_km_lfu.yml`).
- The log-rank p-value of the forms above prints unless `pvalue: false`. Read the shell for it: when the shell shows no p-value, write `pvalue: false`; when it does, leave it out.

An example: Kaplan-Meier curves of progression-free survival by arm, with a dashed line at the median.  The `data` steps are the data stage only -- `read`, `param` (the analysis set is the report's, never a step); the template makes the time unit and the fit (`survfit`): never write those, and never leave `data` out.

```yaml
tflspec_ai: {task: figure, version: 1, output_id: F-14-2-1}
data:
  - {step: read, dataset: ADTTE}
  - {step: param, value: PFS}
template:
  name: km
  by: TRT01A
  time_unit: months
  y_type: survival
  median_line: false
  risk_table: true
  ci: none
  pvalue: false
  censor_marks: true
  legend: inside
layers:
  - {layer: geom_hline, yintercept: 0.5, linetype: dashed}
assumptions:
  - {output_id: F-14-2-1, where: template, item: km, assumption: the shell is the KM plot with the number at risk and no p-value (so pvalue is false; it prints otherwise), question: ~}
```
