# This study's facts

Read-only: the person's study as it is now (its analysis sets, datasets and
defaults, outside this folder: do not open them); tflspec writes this file
again when they change.

## The analysis sets (a report's subjects row's `population:` is the id)

| id | label | the subjects |
|---|---|---|
| ENRL | Enrolled Population | `ENRLFL == "Y"` |
| ITT | Intent-To-Treat Population | `ITTFL == "Y"` |
| FAS | Full Analysis Set Population | `FASFL == "Y"` |
| SAF | Safety Population | `SAFFL == "Y"` |
| EFF | Efficacy Evaluable Population | `EFFFL == "Y"` |
| ALL | All subjects (every subject of ADSL) | every subject |

## The datasets

- ADAE
- ADLB
- ADSL
- ADTTE
- ADVS

## The study's header

It prints the report's label, title and population ({OUTPUT_LABEL}, {OUTPUT_TITLE}, {OUTPUT_POPULATION}): a draft writes no `page: titles`.

## The study's cells and column header

- A count's cell: `{n} ({p:.1f%})`, printed `xx (xx.x)`.
- The column header: the arm's name with its N.

A shell that shows another cell form (`xx (xx.x%)`) or an N under the arm (`(N=xx)`): the report writes its own (the instructions say how).

## The study's code lists

The study keeps these lists, by name (spec/defaults.yml codelists:). No layer gives a
report a list (a pattern holds none); a draft names one where it uses it
(`!r study$codelists$SEX`), or writes its own `codelists:` for a variable it lists:

- SEX
- AGEGR1
- RACE
- ETHNIC
