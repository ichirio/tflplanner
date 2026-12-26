# The sample study

A finished study to look at and to try things on: the fictional study
DMY-001 of Example Pharma (Placebo, Drug A 10 mg, Drug A 20 mg;
simulated data, no real patients).  `create_sample_study()` makes it, and so
does the app's *New study* dialog.  Its folder and study ID are
DMY-001-SAMPLE; the subject IDs carry the protocol number DMY-001, as the
data have it.

What is in it:

- `spec/`: the SPEC of every report, one file a report in `spec/outputs/`,
  and the table of contents (`spec/toc.yml`).  Nearly every report uses a
  template of the series tflspec_v1, so each file shows how that template is
  used; 14.1.1 is written by hand, without a report template.
- `spec/series/`: the study's copy of the series, taken from the installed
  tflspec when the study was made.
- `data/adam/`: ADSL, ADAE, ADLB, ADVS, ADTTE, ADRS and ADPC.  ADPC holds
  fictional plasma concentrations of Drug A for the subjects of the safety
  set who received it (the Pharmacokinetic Analysis Set, PK): seven samples
  on Cycle 1 Day 1, from before the dose to 24 hours after it.  A value below
  the limit of quantification (1.00 ng/mL) has no number: `AVALC` is BLQ and
  `BLQFL` is Y.
- `runs/`: the results of one run of every report, so the study opens with
  its reports made.  Their footers show a fixed time, 24Dec2026 09:00.
  Changing a report's SPEC marks that report, and no other, to be made again.

## The reports of the AI sample

The AI sample (`create_ai_sample_study()`) is the same study before any
report is written: its documents ask for eight reports.  This study has all
of them, under these numbers:

| Number in the AI sample | Number in the sample study | Report |
|---|---|---|
| 14.1.1 | 14.1.3 | Demographic characteristics, safety analysis set |
| 14.1.2 | 14.1.6 | Demographic characteristics, full analysis set, by planned treatment |
| 14.2.1 | 14.2.2.2 | Kaplan-Meier plot of progression-free survival |
| 14.3.1.1 | 14.3.1.2 | Treatment-emergent adverse events by system organ class and preferred term |
| 14.3.1.2 | 14.3.1.5 | Serious treatment-emergent adverse events by system organ class and preferred term |
| 14.3.4.1 | 14.3.3.1, 14.3.3.2 | Laboratory values and change from baseline by visit (hematology, clinical chemistry) |
| 14.3.4.2 | 14.3.4.3 | Shift in laboratory reference range category from baseline to the worst post-baseline value |
| 16.2.7.1 | 16.2.7 | Listing of serious adverse events |

The AI sample's table of contents asks for the listing of serious adverse
events on the full analysis set (FAS); 16.2.7 here is made on the safety set.
