<!-- tflspec: agent -->
> **For the agent** (AGENTS.md): read `decisions.md` and the decisions below, then settle each open point as AGENTS.md says -- the documents, else the usual convention (an assumption), else a question (only what you may not decide alone): in the chat when you run this one request, and wait for the answers; in a batch, take your default and note it in `questions-end.md`, as AGENTS.md says. Then write each report's skeleton as its file: `spec/outputs/14.1.1.yml`, `spec/outputs/14.1.2.yml`. Record the answers in `decisions.md`; mark what you could not settle under `ai: confirm`. Read only this request and the files it names; do not look for others, install nothing, run only `Rscript ../run.R T-DM`, as AGENTS.md's *Build and check* says. Write nothing of the look but the column widths.

---

<!-- templates: TRUE -->
Follow `instructions-table.md`: the instructions and the schema, the same for every table request (read it once).

Templates: `templates.md` (how to answer with one, and every template with its arguments). Likely, from the titles (another may fit better):

- 14.1.1: `tflspec_v1/t_dm_baseline`, `tflspec_v1/t_shift`
- 14.1.2: `tflspec_v1/t_dm_baseline`, `tflspec_v1/t_shift`

## The study

DMY-003: Example Pharma DMY-001 (fictional)

## The reports to write

The reports the shell sheet(s) below make: one report file a report, its id as the lines above the workbook's text say; write the ids you chose in the header's `outputs`.

## The study's files, already written: read them

`study_facts.md`: the datasets and the analysis sets. Name an analysis set by its `id` (ENRL, ITT, FAS, SAF, EFF, ALL) in `population`; write no other.

`study_facts.md`: the study's code lists and ADaM metadata; a report's `codelists:` may name a list of it.

A report written as its own items names its kind's styles of the study's series as its template when no template fits the report (the order: the template the TOC or the request names, else the series' template that fits its purpose, else this basic one, or the nearest template with the page differences as override cards after the report's own items): `template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}` (a listing `tflspec_v1/page_standard`). The page style gives the page and the look every table's first cards: do not repeat them; a card of the same function with the look's `id:` replaces the look's.

## The ADaM datasets

`adam_summary.md`: name only its datasets, variables and values (a value as the data write it).

## The TOC and the shells

This request is the shell sheet 'T-DM' (its sheet name, not a report's number).
Numbers written in the sheet: Table 14.1.x | 14.1.1 | 14.1.2.

The TOC items that may be this sheet's (candidates; the TOC can hold mistakes):
- 14.1.1 (its number is written in the sheet; its title's words are in the sheet (100%)); title: Demographic and Baseline Characteristics; population: Safety Analysis Set; Type: Table
- 14.1.2 (its number is written in the sheet; its title's words are in the sheet (100%)); title: Demographic and Baseline Characteristics; population: Full Analysis Set; Type: Table; Notes: Same layout as 14.1.1; columns by planned treatment (TRT01P).

Read the reports from the sheet first: the numbers, titles, populations, conditions, layout and variables written in it; then its sheet name; then the TOC candidates. The TOC and the sheet names can hold mistakes: choose the candidate that fits the sheet, or decide none does, and write why -- and any disagreement between the sheet, its name and the TOC -- as an assumption with its question.
The sheet can make several reports (parts, phases, subgroups, a parameter or a visit each), and one TOC item can be made by several sheets (a part a sheet): a report file for each report. Its id: the number the sheet writes for it; else the chosen TOC item's number; else that number with `.a`, `.b` ... in order (the last resort).

# Workbook toc.xlsx: 1 sheet(s), the parts of 14.1.1, 14.1.2

Each line is one row of a sheet: `<row>: <column>=<text> | ...`, the non-empty cells left to right. A merged cell is written once with its range (`A1:E1=`). Leading spaces are the cell's indent; `\n` is a line break inside a cell.

## Sheet "TOC" (the TOC)
1: A=Output number | B=Type | C=Title | D=Population | E=Shell | F=Program name | G=Notes
2: A=14.1.1 | B=Table | C=Demographic and Baseline Characteristics | D=Safety Analysis Set | E=T-DM | F=t_dm.R
3: A=14.1.2 | B=Table | C=Demographic and Baseline Characteristics | D=Full Analysis Set | E=T-DM | F=t_dm.R | G=Same layout as 14.1.1; columns by planned treatment (TRT01P).


# Workbook shells.xlsx: 1 sheet(s), the parts of 14.1.1, 14.1.2

Each line is one row of a sheet: `<row>: <column>=<text> | ...`, the non-empty cells left to right. A merged cell is written once with its range (`A1:E1=`). Leading spaces are the cell's indent; `\n` is a line break inside a cell.

## Sheet "T-DM"
1: A1:E1=Table 14.1.x
2: A2:E2=Demographic and Baseline Characteristics
3: A3:E3=(<Population>) | G=Population: from the TOC. 14.1.1 Safety Analysis Set [ADSL.SAFFL = 'Y'], columns by actual treatment [ADSL.TRT01A]; 14.1.2 Full Analysis Set [ADSL.FASFL = 'Y'], columns by planned treatment [ADSL.TRT01P].
4: G=N in the column header = number of subjects in the population in that column. Total column = all three arms combined.
7: B=Placebo\n(N=xx) | C=Drug A 10 mg\n(N=xx) | D=Drug A 20 mg\n(N=xx) | E=Total\n(N=xx) | G=Programming notes
8: A=Age (years) | G=[ADSL.AGE] Continuous summary
9: A=  n | B=xx | C=xx | D=xx | E=xx
10: A=  Mean (SD) | B=xx.x (xx.xx) | C=xx.x (xx.xx) | D=xx.x (xx.xx) | E=xx.x (xx.xx)
11: A=  Median | B=xx.x | C=xx.x | D=xx.x | E=xx.x
12: A=  Min, Max | B=xx, xx | C=xx, xx | D=xx, xx | E=xx, xx
14: A=Age group, n (%) | G=[ADSL.AGEGR1] Categories in order of ADSL.AGEGR1N
15: A=  <65 | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%)
16: A=  >=65 | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%)
18: A=Body mass index (kg/m2) | G=[ADSL.BMIBL] Continuous summary
19: A=  n | B=xx | C=xx | D=xx | E=xx
20: A=  Mean (SD) | B=xx.x (xx.xx) | C=xx.x (xx.xx) | D=xx.x (xx.xx) | E=xx.x (xx.xx)
21: A=  Median | B=xx.x | C=xx.x | D=xx.x | E=xx.x
22: A=  Min, Max | B=xx.x, xx.x | C=xx.x, xx.x | D=xx.x, xx.x | E=xx.x, xx.x
24: A=Sex, n (%) | G=[ADSL.SEX] 'M' = Male, 'F' = Female. Show both rows even if zero.
25: A=  Male | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%)
26: A=  Female | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%)
28: A=Race, n (%) | G=[ADSL.RACE] Display in this order; values in title case. Show all rows even if zero.
29: A=  Asian | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%)
30: A=  Black or African American | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%)
31: A=  White | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%)
32: A=  Other | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%)
34: A=Ethnicity, n (%) | G=[ADSL.ETHNIC] Display in this order. Show all rows even if zero.
35: A=  Hispanic or Latino | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%)
36: A=  Not Hispanic or Latino | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%)
37: A=  Not reported | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%)
39: A=Baseline ECOG performance status, n (%) | G=[ADSL.ECOGBL] Numeric order.
40: A=  0 | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%)
41: A=  1 | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%)
42: A=  2 | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%)
44: A=Percentages are based on the number of subjects in the population in each column (N).
45: A=SD = Standard deviation. ECOG = Eastern Cooperative Oncology Group.
46: A=Program: <program name>   Output: <file name>   Date: DDMMMYYYY HH:MM



## What to do

Read the TOC and the shell of each report above, settle each open point as AGENTS.md says -- the documents, else the usual convention (an assumption, `from: "programmer convention"`), else a question in the chat when it changes the numbers or the structure -- then write each report's draft as AGENTS.md says: one file a report, `spec/outputs/<id>.yml`, with what you took (`assumptions`) and what the person decides (`confirm`) under its `ai:` key.
