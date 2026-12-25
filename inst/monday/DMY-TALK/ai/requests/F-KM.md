<!-- tflspec: agent -->
> **For the agent** (AGENTS.md): read `decisions.md` and the decisions below, then settle each open point as AGENTS.md says -- the documents, else the usual convention (an assumption), else a question (only what you may not decide alone): in the chat when you run this one request, and wait for the answers; in a batch, take your default and note it in `questions-end.md`, as AGENTS.md says. Then write each report's skeleton as its file: `spec/outputs/14.2.1.yml`. Record the answers in `decisions.md`; mark what you could not settle under `ai: confirm`. Read only this request and the files it names; do not look for others, install nothing, run only `Rscript ../run.R F-KM`, as AGENTS.md's *Build and check* says. Write nothing of the look but the column widths.

---

<!-- templates: TRUE -->
Follow `instructions-figure.md`: the instructions and the schema, the same for every figure request (read it once).

Templates: `templates.md` (how to answer with one, and every template with its arguments). Likely, from the titles (another may fit better):

- 14.2.1: `tflspec_v1/f_km`

## The report

- Report: 14.2.1
- Titles: Kaplan-Meier Plot of Progression-Free Survival

## The datasets

`adam_summary.md`: name only its datasets and variables.

## The shell

The figure's mock-up (from the TOC / SHELL workbook): draw what it shows.

This request is the shell sheet 'F-KM' (its sheet name, not a report's number).
Numbers written in the sheet: Figure 14.2.1.

The TOC items that may be this sheet's (candidates; the TOC can hold mistakes):
- 14.2.1 (its number is written in the sheet; its title's words are in the sheet (100%)); title: Kaplan-Meier Plot of Progression-Free Survival; Type: Figure

Read the reports from the sheet first: the numbers, titles, populations, conditions, layout and variables written in it; then its sheet name; then the TOC candidates. The TOC and the sheet names can hold mistakes: choose the candidate that fits the sheet, or decide none does, and write why -- and any disagreement between the sheet, its name and the TOC -- as an assumption with its question.
The sheet can make several reports (parts, phases, subgroups, a parameter or a visit each), and one TOC item can be made by several sheets (a part a sheet): a report file for each report. Its id: the number the sheet writes for it; else the chosen TOC item's number; else that number with `.a`, `.b` ... in order (the last resort).

# Workbook toc.xlsx: 1 sheet(s), the parts of 14.2.1

Each line is one row of a sheet: `<row>: <column>=<text> | ...`, the non-empty cells left to right. A merged cell is written once with its range (`A1:E1=`). Leading spaces are the cell's indent; `\n` is a line break inside a cell.

## Sheet "TOC" (the TOC)
1: A=Output number | B=Type | C=Title | D=Population | E=Shell | F=Program name | G=Notes
4: A=14.2.1 | B=Figure | C=Kaplan-Meier Plot of Progression-Free Survival | E=F-KM | F=f_km_pfs.R


# Workbook shells.xlsx: 1 sheet(s), the parts of 14.2.1

Each line is one row of a sheet: `<row>: <column>=<text> | ...`, the non-empty cells left to right. A merged cell is written once with its range (`A1:E1=`). Leading spaces are the cell's indent; `\n` is a line break inside a cell.

## Sheet "F-KM"
1: A1:B1=Figure 14.2.1
2: A2:B2=Kaplan-Meier Plot of Progression-Free Survival
4: A=Element | B=Description | D=Programming notes
5: A=Figure area | B=Y axis: 'Progression-Free Survival Probability', 0 to 1.0, ticks every 0.2 | D=[ADTTE where PARAMCD = 'PFS']. Time = [ADTTE.AVAL] (months, AVALU). Event when CNSR = 0, censored when CNSR = 1.
6: B=X axis: 'Time', 0 to 24, ticks every 3
7: B=One step line per treatment arm: Placebo, Drug A 10 mg, Drug A 20 mg | D=Arms from ADTTE.TRT01P (planned treatment).
8: B=Censored observations marked with '+'
9: B=Legend box top right: <arm>  Median (95% CI): xx.x (xx.x, xx.x) | D=Median and 95% CI from the Kaplan-Meier estimate; CI by the Brookmeyer-Crowley method with log-log transformation.
10: A=Number at risk | B=Below the X axis, one row per arm, at 0, 3, 6, ..., 24 months: xx | D=Number of subjects still at risk at each time point.
12: A=CI = confidence interval. Median in months.
13: A=Progression-free survival is defined as the time from randomisation to disease progression or death from any cause.
14: A=Program: <program name>   Output: <file name>   Date: DDMMMYYYY HH:MM



## What to do

Read the figure's shell and its TOC row above: the analysis set, the parameter, the groups, the axes, their labels and ranges, the legend and any panels below the plot. Convert the time only when the data's unit (AVALU) differs from the shell's. Start from the template that fits best. Settle each open point as AGENTS.md says -- the documents, else the usual convention (an assumption, `from: "programmer convention"`), else a question in the chat when it changes the numbers or the structure -- then write the figure's draft as AGENTS.md says: `spec/outputs/<id>.yml`, with what you took (`assumptions`) and what the person decides (`confirm`) under its `ai:` key.
