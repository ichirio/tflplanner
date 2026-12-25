<!-- tflspec: agent -->
> **For the agent** (AGENTS.md): read `decisions.md` and the decisions below, then settle each open point as AGENTS.md says -- the documents, else the usual convention (an assumption), else a question (only what you may not decide alone): in the chat when you run this one request, and wait for the answers; in a batch, take your default and note it in `questions-end.md`, as AGENTS.md says. Then write each report's skeleton as its file: `spec/outputs/16.2.7.1.yml`. Record the answers in `decisions.md`; mark what you could not settle under `ai: confirm`. Read only this request and the files it names; do not look for others, install nothing, run only `Rscript ../run.R L-SAE`, as AGENTS.md's *Build and check* says. Write nothing of the look but the column widths.

---

<!-- templates: TRUE -->
Follow `instructions-table.md`: the instructions and the schema, the same for every table request (read it once).

Templates: `templates.md` (how to answer with one, and every template with its arguments). Likely, from the titles (another may fit better):

- 16.2.7.1: `tflspec_v1/l_records`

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

This request is the shell sheet 'L-SAE' (its sheet name, not a report's number).
Numbers written in the sheet: Listing 16.2.7.1.

The TOC items that may be this sheet's (candidates; the TOC can hold mistakes):
- 16.2.7.1 (its number is written in the sheet; its title's words are in the sheet (100%)); title: Listing of Serious Adverse Events; population: Full Analysis Set; Type: Listing
- 14.3.1.2 (its title's words are in the sheet (91%)); sheet 'T-AE' fits it better: write it only if this sheet is its shell; title: Serious Treatment-Emergent Adverse Events by System Organ Class and Preferred Term; population: Safety Analysis Set; Type: Table; Notes: As 14.3.1.1, restricted to serious events (ADAE.AESER = 'Y').
- 14.3.1.1 (its title's words are in the sheet (90%)); sheet 'T-AE' fits it better: write it only if this sheet is its shell; title: Treatment-Emergent Adverse Events by System Organ Class and Preferred Term; population: Safety Analysis Set; Type: Table

Read the reports from the sheet first: the numbers, titles, populations, conditions, layout and variables written in it; then its sheet name; then the TOC candidates. The TOC and the sheet names can hold mistakes: choose the candidate that fits the sheet, or decide none does, and write why -- and any disagreement between the sheet, its name and the TOC -- as an assumption with its question.
The sheet can make several reports (parts, phases, subgroups, a parameter or a visit each), and one TOC item can be made by several sheets (a part a sheet): a report file for each report. Its id: the number the sheet writes for it; else the chosen TOC item's number; else that number with `.a`, `.b` ... in order (the last resort).

# Workbook toc.xlsx: 1 sheet(s), the parts of 16.2.7.1, 14.3.1.2, 14.3.1.1

Each line is one row of a sheet: `<row>: <column>=<text> | ...`, the non-empty cells left to right. A merged cell is written once with its range (`A1:E1=`). Leading spaces are the cell's indent; `\n` is a line break inside a cell.

## Sheet "TOC" (the TOC)
1: A=Output number | B=Type | C=Title | D=Population | E=Shell | F=Program name | G=Notes
5: A=14.3.1.1 | B=Table | C=Treatment-Emergent Adverse Events by System Organ Class and Preferred Term | D=Safety Analysis Set | E=T-AE | F=t_ae_socpt.R
6: A=14.3.1.2 | B=Table | C=Serious Treatment-Emergent Adverse Events by System Organ Class and Preferred Term | D=Safety Analysis Set | E=T-AE | F=t_ae_socpt.R | G=As 14.3.1.1, restricted to serious events (ADAE.AESER = 'Y').
9: A=16.2.7.1 | B=Listing | C=Listing of Serious Adverse Events | D=Full Analysis Set | E=L-SAE | F=l_sae.R


# Workbook shells.xlsx: 1 sheet(s), the parts of 16.2.7.1, 14.3.1.2, 14.3.1.1

Each line is one row of a sheet: `<row>: <column>=<text> | ...`, the non-empty cells left to right. A merged cell is written once with its range (`A1:E1=`). Leading spaces are the cell's indent; `\n` is a line break inside a cell.

## Sheet "L-SAE"
1: A1:J1=Listing 16.2.7.1
2: A2:J2=Listing of Serious Adverse Events
3: A3:J3=(Safety Analysis Set)
5: A=Treatment | B=Subject ID | C=Age/Sex | D=System Organ Class/\nPreferred Term/\nVerbatim Term | E=Start Date\n(Study Day) | F=End Date\n(Study Day) | G=Severity | H=Related | I=Action Taken | J=Outcome | L=Programming notes
6: A=Placebo | B=DMY-001-xxx-xxxx | C=xx/M | D=SOC/\nPT/\nverbatim | E=YYYY-MM-DD (xx) | F=YYYY-MM-DD (xx) | G=MILD | H=Yes | I=xxxxxxxx | J=xxxxxxxx | L=[ADAE where AESER = 'Y'] All serious AEs, treatment-emergent or not. Treatment [ADAE.TRT01A]; Subject ID [USUBJID]; Age/Sex [ADSL.AGE]/[ADSL.SEX] merged by USUBJID.
7: D=SOC/\nPT/\nverbatim | E=YYYY-MM-DD (xx) | F=YYYY-MM-DD (xx) | L=SOC/PT/Verbatim [AEBODSYS]/[AEDECOD]/[AETERM]; Start/End [ASTDT (ASTDY)]/[AENDT (AENDY)]; Severity [AESEV]; Related [AEREL: 'RELATED' = Yes]; Action [AEACN]; Outcome [AEOUT].
8: A=Drug A 10 mg | B=... | L=Sort by treatment (TRT01AN), USUBJID, ASTDT, AEDECOD. Events with TRTEMFL ne 'Y' marked with '#' after the PT.
10: A=# Not treatment-emergent.
11: A=Study day is relative to the first dose of study drug (Day 1).
12: A=Program: <program name>   Output: <file name>   Date: DDMMMYYYY HH:MM



## What to do

Read the TOC and the shell of each report above, settle each open point as AGENTS.md says -- the documents, else the usual convention (an assumption, `from: "programmer convention"`), else a question in the chat when it changes the numbers or the structure -- then write each report's draft as AGENTS.md says: one file a report, `spec/outputs/<id>.yml`, with what you took (`assumptions`) and what the person decides (`confirm`) under its `ai:` key.
