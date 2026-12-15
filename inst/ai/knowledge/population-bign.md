# The analysis set and the column headers' N (BIGN) from ADSL

Kind: any

## 場面 (situation)

Every report: which subjects it counts, and the N under each group in the
column headers (`Drug A (N=84)`).

## 判断 (decision)

- An analysis set is a population of `spec/data.yml` (ADSL and its flag,
  `SAFFL == "Y"`); the report names it (`population: SAF`), and the
  template keeps those subjects (`adsl_sub`) and only their records.
- The headers' N is `col_header_n_data`, by default `adsl_sub`: one row
  a subject.  Never point it at the analysis dataset's records.  The
  percentages divide by it unless `denominator` names another data row.
- The safety set takes the actual treatment (TRT01A), an efficacy set
  (ITT, FAS, PP) the planned one (TRT01P).
- A subgroup of subjects is `subject_where` (on ADSL); `where` filters
  records and leaves the N as it is.

## STAT に聞くべき所 (what to ask the statistician)

- The set of a report that neither the TOC nor the shell names.
- A subject who took another treatment than randomized: which column.

## 例 (example)

SAMPLE-01, an AE table, `population: SAF`: the header `Drug A (N=84)`
counts the 84 ADSL subjects with `SAFFL == "Y"` and TRT01A Drug A, though
ADAE holds 300 records in that arm.
