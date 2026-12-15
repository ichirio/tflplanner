# A summary by visit: analysis windows and unscheduled visits

Kind: table

## 場面 (situation)

The value and change from baseline by visit (`t_by_visit`) from a BDS
dataset (ADLB, ADVS ...) that holds scheduled, unscheduled and
early-termination records.

## 判断 (decision)

- The package windows nothing: it summarises the records it keeps by
  `visit_var` (AVISIT).  The windows and the one record a window are the
  ADaM's: AVISIT and an analysis flag (`ANL01FL`).
- The template has no `where` by default.  When ADaM has the flag, write
  `where: ANL01FL == "Y"`; without it a retest in a window counts twice.
- An AVISIT value such as "Unscheduled" is a row of its own unless the
  `where` leaves its records out.

## STAT に聞くべき所 (what to ask the statistician)

- Which record wins in a window when the ADaM has no flag.
- Whether unscheduled values feed a window, the baseline or End of
  Treatment.

## 例 (example)

SAMPLE-01, ADVS, SYSBP: a scheduled Week 4 record (`ANL01FL == "Y"`) and
an unscheduled retest on Day 30 mapped to Week 4 (`ANL01FL` blank).
`where: ANL01FL == "Y"` keeps one record for Week 4.
