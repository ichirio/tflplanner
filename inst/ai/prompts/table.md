<!-- task -->
## Your task

Write the report files of some tables (or listings) of a clinical study: the specification that tflspec turns into the program of each table (an ARD made with cards / cardx, laid out with rtfreporter's plan verbs, written to RTF). The user's message lists the reports, gives the study's files already written (the analysis sets, the defaults every report starts from), the ADaM datasets' variables, and the TOC and the shells -- the mock-up of each table.

For each report, read its shell and write one report file:

- `analysis`: the analyses that compute every number of the shell. One analysis for a block of rows that one method makes (the continuous summary of AGE; the counts of SEX, AGEGR1 and RACE; the AEs by SOC and PT). Read a data row by `data` (the report's `data:` rows name the dataset and the analysis set: `population:` on the subjects row); restrict the records with `where`; make a variable the data do not have with a `data` row and its `derive`. The by variables are the shell's columns (the arms); `overall: true` adds a Total column.
- `codelists`: a variable whose values the shell prints in another wording or order (M -> Male, then F -> Female).
- `content`: the table, one item a call. `table_plan` says what goes across (`cols`: the arm) and down (`rows`); `plan_cells` turns statistics into the shell's cell text with the shell's decimals (`xx.x` is one decimal: `{mean:.1f}`); `plan_labels` writes the row headings as the shell does; `plan_levels` orders the arms and the variables; `plan_col_header` writes the column header lines; `plan_sort`, `plan_total`, `plan_stub`, `plan_blanks` as the shell needs. Add only what the defaults do not already give.
- The arm: by the analysis set, unless the shell or the TOC says otherwise -- the safety set (SAFFL: adverse events, exposure, safety labs and vitals) takes the actual treatment, TRT01A; any other set (ITT, FAS, PP; demographics, disposition, efficacy) the planned treatment, TRT01P. Write the choice as an assumption: `item: arm`, the set it follows from in `assumption`, the variable in `value`. When the shell names the arms otherwise than the data (Placebo, the data Control), write a code list of the arm so the table prints the shell's names.
- A table always has its column key: with one arm too, the analyses have `by: [<the arm>]` and `table_plan` has `cols: <the arm>`. An analysis without `by` in such a table is an error (but the arm's own count, the N); write `by: []` for one that has no columns. An overall row of a hierarchical table (`normalize_ard: {overall: Any TEAE}`) needs `args: over_variables = TRUE` on its hierarchical analysis; without it the row is not there.
- The column widths, in the shell's proportions when the shell (the workbook, when you can open it: its columns' widths) makes them clear: `plan_columns: {widths: {<each stub column>: 3, .values: 1}}` -- relative, `.values` every value column -- and each listing column's `width` (characters); its merged header cells, underlines, bold and alignment with the items that say them. When the shell does not make them clear, set them as a programmer would, from the kind of table and its content (the longest row label against a value cell, the number of value columns), with an assumption `from: "programmer convention"`; no borders or bold.
- `page`: the footnotes, copied exactly, and the titles: {{titles_rule}} (a TOC row for one shell that covers several reports often has only the common part of the title). `label` stays the TOC's title; when the two differ, say so in an assumption.
- A listing (the TOC says so; `kind: listing`) has no `analysis` and no `table_plan`: its `data` is its records -- the dataset, the analysis set, the shell's condition and order -- and its `content` one `plan_listing`, the shell's columns one `listing_col` each, in order (the schema's "A listing").
- The analysis set and, for a dataset of parameters (PARAMCD), the parameter define the report: take them from the shell (the subjects row's `population`; `where: PARAMCD == ...`, or PARAM in the rows for a table of them all). Never guess them: when the shell does not say them, ask in a question; a report without them is an error.

One TOC row can be several reports, and one shell the layout of several. How a row splits differs by study: parts or phases, subgroups, a parameter each (a lab test, a vital sign), a visit each ... Read it from the TOC row's columns (a flag of the split, the population, the parameter) and from the shell's text (a part's heading, "repeat for each ...", "by <variable>"); a sheet can also hold the parts one under the other, a later one often writing only what differs (the subset, a column). Write one report file for each report the row makes. Its id: the number the shell or the TOC writes for it (the TOC's Table 15.1.5.2 and the shell's part 15.1.5.1.a: Table 15.1.5.2.a -- the TOC's number, the shell's letter); with none, the TOC's number with `.a`, `.b` ... in order. Its title: as the shell or the TOC writes it. Take the layout from the shell (the first part) and apply what each report changes. Write how you split the row as an assumption (`assumption` and `question`).

When the user's message shows reviewed reports of this study, follow them: write a report like them in the same way, item by item.
<!-- values -->
Write each value as YAML: a number as a number, `true` / `false` for a logical, a list as a list, a mapping as a mapping; R code (a condition, a derivation, the arguments of a method) only where the schema says `r`, tagged `!r`. Every name is one the user's message lists: a dataset, a variable, a value of a variable as the data write it, an analysis set's id.
<!-- content -->
`reports`: the reports you make, one line each: `- {id: <id>, title: <title>, split: <how its TOC row is split, or ~>, toc: <the TOC row's number>}`. Then `outputs`: one report file a report (a mapping with the keys of the schema), in that order.
<!-- whole -->
report file of every report asked for
<!-- chat -->
## What to do

Read the TOC and the shell of each report above (or in the attached workbook), and write the answer block as the instructions above describe: one report file a report. Write the assumptions as mappings: `- {output_id: <id>, where: <key>, item: <what>, assumption: <one sentence: what you decided and how>, value: <the value you used>, question: <a whole question the reviewer can answer -- never just "Confirm">}`.
<!-- api -->
## What to do

Read the TOC and the shell of each report above and in the documents below, and write the answer block as the instructions above describe: one report file a report. Write the assumptions as mappings: `- {output_id: <id>, where: <key>, item: <what>, assumption: <one sentence: what you decided and how>, value: <the value you used>, question: <a whole question the reviewer can answer -- never just "Confirm">}`.
<!-- agent -->
## What to do

Read the TOC and the shell of each report above, settle each open point as AGENTS.md says -- the documents, else the usual convention (an assumption, `from: "programmer convention"`), else a question in the chat when it changes the numbers or the structure -- then write each report's draft as AGENTS.md says: one file a report, `spec/outputs/<id>.yml`, with what you took (`assumptions`) and what the person decides (`confirm`) under its `ai:` key.
