# The analysis set and the column headers' N (BIGN) from ADSL

Kind: any

## 場面 (situation)

Every report: which subjects it counts, and the N under each group in the
column headers (`Drug A (N=84)`).

## 判断 (decision)

- An analysis set is a population of `spec/data.yml`: ADSL and its flag
  (`SAFFL == "Y"`).  The report names it (`population: SAF`); the
  template keeps those subjects (`adsl_sub`) and only their records.
- The headers' N is BIGN: the subjects of `adsl_sub` in each group, one
  row a subject (`col_header_n_data`, by default `adsl_sub`).  It is
  never a count of the analysis dataset's records.  The percentages
  divide by it, unless `denominator` names another data row.
- The treatment follows the set: the safety set takes the actual
  treatment (TRT01A), an efficacy set (ITT, FAS, PP) the planned one
  (TRT01P).  The series' defaults are SAF for safety, FAS for efficacy.
- A subgroup of subjects is `subject_where` (on ADSL), not a record
  condition.

## STAT に聞くべき所 (what to ask the statistician)

- The set of a report that neither the TOC nor the shell names.
- A subject who took another treatment than randomized: which column.
- Whether subjects randomized but not treated, or screen failures, appear
  (disposition).

## 例 (example)

SAMPLE-01, an AE table, `population: SAF`: the header `Drug A (N=84)`
counts the 84 ADSL subjects with `SAFFL == "Y"` and TRT01A Drug A, though
ADAE holds 300 records in that arm.
