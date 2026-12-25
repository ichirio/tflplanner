<!-- tflspec: agent -->
> **For the agent** (AGENTS.md): read `decisions.md` and the decisions below, then settle each open point as AGENTS.md says -- the documents, else the usual convention (an assumption), else a question (only what you may not decide alone): in the chat when you run this one request, and wait for the answers; in a batch, take your default and note it in `questions-end.md`, as AGENTS.md says. Then write each report's skeleton as its file: `spec/outputs/14.3.4.2.yml`. Record the answers in `decisions.md`; mark what you could not settle under `ai: confirm`. Read only this request and the files it names; do not look for others, install nothing, run only `Rscript ../run.R T-LB-SHIFT`, as AGENTS.md's *Build and check* says. Write nothing of the look but the column widths.

---

<!-- templates: TRUE -->
Follow `instructions-table.md`: the instructions and the schema, the same for every table request (read it once).

Templates: `templates.md` (how to answer with one, and every template with its arguments). Likely, from the titles (another may fit better):

- 14.3.4.2: `tflspec_v1/t_shift`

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

This request is the shell sheet 'T-LB-SHIFT' (its sheet name, not a report's number).
Numbers written in the sheet: Table 14.3.4.2.

The TOC items that may be this sheet's (candidates; the TOC can hold mistakes):
- 14.3.4.2 (its number is written in the sheet; its title's words are in the sheet (82%)); title: Shift from Baseline to Worst Post-Baseline Normal Range Category for Laboratory Parameters; population: Safety Analysis Set; Type: Table
- 14.3.4.1 (a close number (75% of its levels); its title's words are in the sheet (50%)); sheet 'T-LB-SUM' fits it better: write it only if this sheet is its shell; title: Summary of Laboratory Parameters and Change from Baseline by Visit; population: Safety Analysis Set; Type: Table

Read the reports from the sheet first: the numbers, titles, populations, conditions, layout and variables written in it; then its sheet name; then the TOC candidates. The TOC and the sheet names can hold mistakes: choose the candidate that fits the sheet, or decide none does, and write why -- and any disagreement between the sheet, its name and the TOC -- as an assumption with its question.
The sheet can make several reports (parts, phases, subgroups, a parameter or a visit each), and one TOC item can be made by several sheets (a part a sheet): a report file for each report. Its id: the number the sheet writes for it; else the chosen TOC item's number; else that number with `.a`, `.b` ... in order (the last resort).

# Workbook toc.xlsx: 1 sheet(s), the parts of 14.3.4.2, 14.3.4.1

Each line is one row of a sheet: `<row>: <column>=<text> | ...`, the non-empty cells left to right. A merged cell is written once with its range (`A1:E1=`). Leading spaces are the cell's indent; `\n` is a line break inside a cell.

## Sheet "TOC" (the TOC)
1: A=Output number | B=Type | C=Title | D=Population | E=Shell | F=Program name | G=Notes
7: A=14.3.4.1 | B=Table | C=Summary of Laboratory Parameters and Change from Baseline by Visit | D=Safety Analysis Set | E=T-LB-SUM | F=t_lb_sum.R
8: A=14.3.4.2 | B=Table | C=Shift from Baseline to Worst Post-Baseline Normal Range Category for Laboratory Parameters | D=Safety Analysis Set | E=T-LB-SHIFT | F=t_lb_shift.R


# Workbook shells.xlsx: 1 sheet(s), the parts of 14.3.4.2, 14.3.4.1

Each line is one row of a sheet: `<row>: <column>=<text> | ...`, the non-empty cells left to right. A merged cell is written once with its range (`A1:E1=`). Leading spaces are the cell's indent; `\n` is a line break inside a cell.

## Sheet "T-LB-SHIFT"
1: A1:J1=Table 14.3.4.2
2: A2:J2=Shift Table of Laboratory Values: Baseline versus Worst Post-baseline Normal Range Category
3: A3:J3=Parameter: <PARAM>
4: A4:J4=(Safety Analysis Set) | L=Population: Safety Analysis Set [ADSL.SAFFL = 'Y'], columns by actual treatment [TRT01A]. N from ADSL.
5: L=One page per parameter [ADLB.PARAMCD], order ALT, AST, BILI, HGB, NEUT, PLAT.
8: A=Baseline category | B=Placebo\n(N=xx)\nWorst post-baseline [a]: Low | C=Placebo\n(N=xx)\nWorst post-baseline [a]: Normal | D=Placebo\n(N=xx)\nWorst post-baseline [a]: High | E=Drug A 10 mg\n(N=xx)\nWorst post-baseline [a]: Low | F=Drug A 10 mg\n(N=xx)\nWorst post-baseline [a]: Normal | G=Drug A 10 mg\n(N=xx)\nWorst post-baseline [a]: High | H=Drug A 20 mg\n(N=xx)\nWorst post-baseline [a]: Low | I=Drug A 20 mg\n(N=xx)\nWorst post-baseline [a]: Normal | J=Drug A 20 mg\n(N=xx)\nWorst post-baseline [a]: High | L=Programming notes
9: A=Low | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%) | F=xx (xx.x%) | G=xx (xx.x%) | H=xx (xx.x%) | I=xx (xx.x%) | J=xx (xx.x%) | L=Rows: baseline category [ADLB.BNRIND where ABLFL = 'Y']. 'Missing' = no baseline value.
10: A=Normal | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%) | F=xx (xx.x%) | G=xx (xx.x%) | H=xx (xx.x%) | I=xx (xx.x%) | J=xx (xx.x%) | L=Columns: worst post-baseline category [ADLB.ANRIND where ONTRTFL = 'Y' and ABLFL ne 'Y'].
11: A=High | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%) | F=xx (xx.x%) | G=xx (xx.x%) | H=xx (xx.x%) | I=xx (xx.x%) | J=xx (xx.x%) | L=Worst = the category furthest from Normal. If a subject has both Low and High post-baseline, count the subject as High.
12: A=Missing | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%) | F=xx (xx.x%) | G=xx (xx.x%) | H=xx (xx.x%) | I=xx (xx.x%) | J=xx (xx.x%) | L=Only subjects with at least one post-baseline value are counted.
13: A=Total [b] | B=xx (xx.x%) | C=xx (xx.x%) | D=xx (xx.x%) | E=xx (xx.x%) | F=xx (xx.x%) | G=xx (xx.x%) | H=xx (xx.x%) | I=xx (xx.x%) | J=xx (xx.x%) | L=Total row = subjects with at least one post-baseline value in that treatment (the denominator).
15: A=[a] Worst = the category furthest from Normal over all post-baseline on-treatment values.
16: A=Low / Normal / High = below / within / above the laboratory normal range (ADLB.ANRLO, ADLB.ANRHI).
17: A=Percentages are based on the number of subjects with at least one post-baseline value in each treatment (the Total row).
18: A=Baseline is the last non-missing value on or before the first dose of study drug (ADLB.ABLFL = 'Y').
19: A=Program: <program name>   Output: <file name>   Date: DDMMMYYYY HH:MM



## What to do

Read the TOC and the shell of each report above, settle each open point as AGENTS.md says -- the documents, else the usual convention (an assumption, `from: "programmer convention"`), else a question in the chat when it changes the numbers or the structure -- then write each report's draft as AGENTS.md says: one file a report, `spec/outputs/<id>.yml`, with what you took (`assumptions`) and what the person decides (`confirm`) under its `ai:` key.
