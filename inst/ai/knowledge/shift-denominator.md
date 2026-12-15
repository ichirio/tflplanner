# A shift table's percentages: the denominator

Kind: table

## 場面 (situation)

A shift table (`t_shift`: the baseline category down, the post-baseline
category across, a page a parameter) with percentages.  Its shell often
names the subjects they are of: "the subjects with at least one
post-baseline value" (the Total row).

## 判断 (decision)

- The N under the arm stays the analysis set's (BIGN, the default
  `col_header_n_data`); the percentages' subjects are a data row of their
  own, named by `denominator`.
- When the shell names those subjects, write that row, one record a
  subject and parameter (`distinct: [USUBJID, PARAMCD]`, from the records
  row).  Do not ask.
- The template picks no worst record.  A subject counts once a parameter
  only when the records row's `then:` keeps one record (the worst
  post-baseline one, in the study's order); without it the cells count
  records.
- Check: in each arm the Total row's percentages add up to 100%.

## STAT に聞くべき所 (what to ask the statistician)

- Which record counts when a subject has several (the worst, the last, one
  visit), and the worst of Low and High together.
- Whether unscheduled or post-treatment records count.
- The denominator when the shell does not say it.

## 例 (example)

DMY-001, `T-LB-SHIFT`, ALT, Placebo (N=78).  Without the once-a-subject
step a cell reads `385 (494%)`; with `then:` keeping the worst record and
`denominator: lb_post`, a row `{id: lb_post, from: rec_sub, distinct:
[USUBJID, PARAMCD]}`, it reads `60 (80.0%)` and the Total row adds up to
100%.
