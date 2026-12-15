# Kaplan-Meier: the censoring convention

Kind: figure

## 場面 (situation)

KM curves (`f_km`), their medians and the number at risk, from ADTTE: a
parameter (PARAMCD) a time to event.

## 判断 (decision)

- The package follows ADaM: CNSR 0 is the event, any other value (1, 2
  ... a censoring reason each) a censoring.  The program writes
  `Surv(AVAL, CNSR == 0)`, never `1 - CNSR`.  The series' defaults are
  `time: AVAL` and `censor: CNSR`.
- The censoring rules (the last assessment, a new therapy, missed
  assessments) are the ADaM's derivation: pick the parameter and the
  analysis set; do not derive them again in the SPEC.
- The time is converted from AVALU to `time_unit` (months by default);
  the axis label carries the unit.
- The CI is log-log by default (SAS PROC LIFETEST's), at 95%.
- An efficacy figure: the efficacy set, the planned treatment.

## STAT に聞くべき所 (what to ask the statistician)

- A SAP censoring rule that ADTTE does not hold, or a sensitivity
  analysis: another parameter, or not drawn.
- Which assessment of the event, when several parameters hold it
  (investigator or central review).
- The CI's transformation, when the SAP names another.

## 例 (example)

DMY-001, ADTTE, PARAMCD PFS: CNSR 0 is progression or death, 1 censored
at the last tumour assessment, 2 censored at a new anticancer therapy.
Both 1 and 2 are censorings.
