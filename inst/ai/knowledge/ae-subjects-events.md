# AE counts: subjects or events

Kind: table

## 場面 (situation)

An AE table by SOC and PT (`t_hierarchy`) or an overview of AEs
(`t_event`): the shell shows `n (%)`, and sometimes `E`, a number of
events.

## 判断 (decision)

- `n (%)` counts subjects: a subject once in a SOC and once in a PT,
  however many records.  Both templates count subjects; the first row is
  the subjects with at least one record.
- Treatment-emergent is `where: TRTEMFL == "Y"` when ADAE has it.
- By severity or grade, a subject counts once, at the worst: keep one
  record a subject and term with the records row's `then:`.
- The templates count no events (`t_event` says so).  When the shell
  shows `E`, the ARD method `hierarchical_count` counts records; write the
  subjects with the template and mark the event counts to confirm.

## STAT に聞くべき所 (what to ask the statistician)

- What one event is: a record, or records of one term and subject that
  overlap or continue.
- At the worst grade: a missing severity, and an event that worsens.
- The treatment-emergent rule when ADAE has no TRTEMFL.

## 例 (example)

SAMPLE-01: subject 1001 has three Headache records.  `n` counts the
subject once in Nervous system disorders and once in Headache; `E`
counts 3.
