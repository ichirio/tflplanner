<!-- task -->
## Your task

Draft one figure as a template report: the template, its arguments, and what the template does not do.

- `template: {name: <series template>, <argument>: <value>, ...}`: the template that fits the figure best, with its arguments (`population`, `param`, `by`, axis titles, legend). The template's rows make the data and the plot.
- The analysis set and, for a dataset of parameters (PARAMCD), the parameter define the figure: the template's `population` and `param` arguments. Never guess them: when the shell does not say them, ask in a question; a figure without them is an error. When the report has no analysis set and the shell names one, ask in a question.
- `data:` only for a row of the figure's own (a flat list of data rows, as a table's). A `data:` map is a check error.
- `content:` items after the template's, for what no argument does (a reference line, a label), each one function call (`- geom_hline: {...}`).

Change what the documents ask for. When the user's message shows the current figure, change that one and keep what the documents do not contradict. Write R code (a row's `then:`, a `layer_code` item) only where no argument or item does the job.
<!-- values -->
Write each value in its field's kind: a number as a number, `true` / `false` for a logical, anything else as text. A field of kind `variables` or `values` takes several items in one string with ` | ` between them. An R expression is text.
<!-- content -->
the figure: `template` (a mapping: the template's name and its arguments), then `data` as a list of data rows if it needs its own, and `content` as a list of items.
<!-- whole -->
figure
<!-- chat -->
## What to do

In the attached statistical analysis plan, find what it says about this figure: the analysis set, the parameter, the groups, the time axis and what is estimated. In the attached shell (mock-up) of the figure, if there is one, read the axes, their labels and ranges, the legend and any panels below the plot. Then write the answer block as the instructions above describe.
<!-- api -->
## What to do

In the documents below, find what they say about this figure: the analysis set, the parameter, the groups, the time axis and what is estimated; in a shell (mock-up), the axes, their labels and ranges, the legend and any panels below the plot. Then write the answer block as the instructions above describe.
<!-- shell -->
## What to do

Read the figure's shell and its TOC row above: the analysis set, the parameter, the groups, the axes, their labels and ranges, the legend and any panels below the plot. Convert the time only when the data's unit (AVALU) differs from the shell's. Start from the template that fits best, and write the answer block as the instructions above describe. Write the assumptions as mappings: `- {output_id: <id>, where: <key>, item: <what>, assumption: <what you took>, question: <a whole question the reviewer can answer -- never just "Confirm">}`.
<!-- agent -->
## What to do

Read the figure's shell and its TOC row above: the analysis set, the parameter, the groups, the axes, their labels and ranges, the legend and any panels below the plot. Convert the time only when the data's unit (AVALU) differs from the shell's. Start from the template that fits best. Settle each open point as AGENTS.md says -- the documents, else the usual convention (an assumption, `from: "programmer convention"`), else a question in the chat when it changes the numbers or the structure -- then write the figure's draft as AGENTS.md says: `spec/outputs/<id>.yml`, with what you took (`assumptions`) and what the person decides (`confirm`) under its `ai:` key.
