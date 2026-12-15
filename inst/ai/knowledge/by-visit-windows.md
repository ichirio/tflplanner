# A summary by visit: analysis windows and unscheduled visits

Kind: table

## 場面 (situation)

The value and change from baseline by visit (`t_by_visit`, and the trend
figure that reads its ARD) from a BDS dataset (ADLB, ADVS ...) that holds
scheduled, unscheduled and early-termination records.

## 判断 (decision)

- The package windows nothing: it summarises the records it keeps by
  `visit_var` (AVISIT), in the order of the study's code list.  The
  windows and the one record a window are the ADaM's: AVISIT and an
  analysis flag (`ANL01FL`).
- When the summary lists the flag, write `where: ANL01FL == "Y"`; the
  template has no `where` by default, and without it a retest in a
  window counts twice.
- An AVISIT value such as "Unscheduled" is a row of its own unless the
  records are left out.
- The baseline is a visit like the others (the ABLFL record): its change
  cells are empty.  The change is CHG, of the records that have one.
- A derived timepoint the SAP defines (End of Treatment) follows the SAP.

## STAT に聞くべき所 (what to ask the statistician)

- The windows and which record wins in one (the nearest to the target
  day, the last, the mean) when the ADaM has no flag.
- Whether unscheduled values feed a window, the baseline or End of
  Treatment.
- Observed cases or an imputation (LOCF): both are usual.

## 例 (example)

SAMPLE-01, ADVS, SYSBP: a scheduled Week 4 record (`ANL01FL == "Y"`) and
an unscheduled retest on Day 30 mapped to Week 4 (`ANL01FL` blank).
`where: ANL01FL == "Y"` keeps one record for Week 4.
