# Add, change or remove an analysis data of the ARD definition

The analysis data are named data the analyses read (tflspec's sheet
`analysis_data`): made `from` a dataset or an analysis data above, kept
to a population's subjects and the records `where` keeps, with columns
of the population's data added (`add`), columns derived (`derive`) and
one row per set of values (`distinct`) – or, when the columns cannot say
it, made by R of its own (`code`, the other columns but `from` blank).
An analysis names one in `data` (instead of `dataset` /
`population_id`), or as its `denominator`.

## Usage

``` r
set_analysis_data(
  x,
  output_id,
  data_id,
  from,
  population_id = NA,
  where = NA,
  add = NA,
  derive = NA,
  distinct = NA,
  old = NULL,
  subjects_in = NA,
  keep = NA,
  code = NA
)

remove_analysis_data(x, output_id, data_id)

import_analysis_data(x, from_output, output_id, data_ids = NULL)
```

## Arguments

- x:

  A `tflplanner`.

- output_id:

  The report.

- data_id:

  The name (lower case; also the object's name in the ARD program).

- from:

  A dataset, or an analysis data above.

- population_id, subjects_in, where, add, derive, keep, distinct:

  The other columns (`subjects_in`: an analysis data above whose
  subjects it keeps, instead of `population_id`, `"none"`: every
  subject; not given, records keep to those of `adsl_sub` when the
  report has it above; `add`, `keep`, `distinct`: several columns with
  `" | "` between them).

- old:

  The name of the one to replace; `NULL`: a new one. Its other columns
  (`arrange`, `then`, `join`, `levels`) stay as they are.

- code:

  R that makes the data itself (its value is the data); with it the
  other columns but `from` stay blank.

- from_output:

  The report whose analysis data are copied.

- data_ids:

  Which of them (`NULL`: all), with what they are made from and kept to,
  when those are analysis data as well.

## Value

The `tflplanner`.

## Details

`set_analysis_data()` adds one, or replaces the one named `old` (a new
name is followed in the analyses and the analysis data made from it).
`remove_analysis_data()` takes one out, refused while it is used.

`import_analysis_data()` copies a report's analysis data into another
report, under the same names (a name the report has already gets `_1`,
`_2` ...); attribute `copied` names the rows added.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b70c51c225 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b70c51c225
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b70c51c225/studies
# \donttest{
# (a few seconds: it writes the study's spec files)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b70c51c225/studies/DMY-001-SAMPLE
# the subjects aged 50 or more: a new analysis data made from ADSL
x <- set_analysis_data(s$planner, "14.1.1", "adsl_old", from = "adsl", where = "AGE >= 50")
ard_rows(x, "analysis_data", "14.1.1")[, c("data_id", "from", "where")]
#>      data_id      from
#> 1  adsl_enrl      ADSL
#> 2   adsl_old      adsl
#> 3   adsl_sub      ADSL
#> 4   adsl_sub      ADSL
#> 5   adsl_sub      ADSL
#> 6   adsl_sub      ADSL
#> 7   adsl_sub      ADSL
#> 8   adsl_sub      ADSL
#> 9  adtte_sub     ADTTE
#> 10 adtte_cmp adtte_sub
#> 11  adsl_sub      ADSL
#> 12 adtte_sub     ADTTE
#> 13 adtte_cmp adtte_sub
#> 14  adsl_sub      ADSL
#> 15 adtte_sub     ADTTE
#> 16 adtte_cmp adtte_sub
#> 17  adsl_sub      ADSL
#> 18 adtte_sub     ADTTE
#> 19 adtte_cmp adtte_sub
#> 20  adsl_sub      ADSL
#> 21 adtte_sub     ADTTE
#> 22  adsl_sub      ADSL
#> 23 adtte_sub     ADTTE
#> 24  adsl_sub      ADSL
#> 25  adrs_sub      ADRS
#> 26  resp_sub  adsl_sub
#> 27  adsl_sub      ADSL
#> 28   rec_sub      ADAE
#> 29  adsl_sub      ADSL
#> 30   rec_sub      ADAE
#> 31  adsl_sub      ADSL
#> 32   rec_sub      ADAE
#> 33  adsl_sub      ADSL
#> 34   rec_sub      ADAE
#> 35  adsl_sub      ADSL
#> 36   rec_sub      ADAE
#> 37  adsl_sub      ADSL
#> 38   rec_sub      ADAE
#> 39  adsl_sub      ADSL
#> 40   rec_sub      ADAE
#> 41  adsl_sub      ADSL
#> 42   rec_sub      ADAE
#> 43  adsl_sub      ADSL
#> 44  adsl_sub      ADSL
#> 45   rec_sub      ADLB
#> 46  adsl_sub      ADSL
#> 47   rec_sub      ADLB
#> 48  adsl_sub      ADSL
#> 49   rec_sub      ADLB
#> 50    lb_den   rec_sub
#> 51  adsl_sub      ADSL
#> 52   rec_sub      ADLB
#> 53    lb_den   rec_sub
#> 54  adsl_sub      ADSL
#> 55   rec_sub      ADLB
#> 56    lb_den   rec_sub
#> 57  adsl_sub      ADSL
#> 58   rec_sub      ADLB
#> 59  adsl_sub      ADSL
#> 60   rec_sub      ADVS
#> 61  adsl_sub      ADSL
#> 62   rec_sub      ADVS
#> 63  adsl_sub      ADSL
#> 64   rec_sub      ADLB
#> 65  adsl_sub      ADSL
#> 66   rec_sub      ADLB
#> 67  adsl_sub      ADSL
#> 68   rec_sub      ADVS
#> 69  adsl_sub      ADSL
#> 70    pc_sub      ADPC
#> 71   pc_list    pc_sub
#> 72  adsl_sub      ADSL
#> 73   lst_sub      ADSL
#> 74  adsl_sub      ADSL
#> 75   lst_sub      ADSL
#> 76  adsl_sub      ADSL
#> 77   lst_sub      ADAE
#>                                                                                                                                                                                                                                                                             where
#> 1                                                                                                                                                                                                                                                                            <NA>
#> 2                                                                                                                                                                                                                                                                       AGE >= 50
#> 3                                                                                                                                                                                                                                                                            <NA>
#> 4                                                                                                                                                                                                                                                                            <NA>
#> 5                                                                                                                                                                                                                                                                            <NA>
#> 6                                                                                                                                                                                                                                                                            <NA>
#> 7                                                                                                                                                                                                                                                                            <NA>
#> 8                                                                                                                                                                                                                                                                            <NA>
#> 9                                                                                                                                                                                                                                                                 PARAMCD == "OS"
#> 10                                                                                                                                                                                                                                                                           <NA>
#> 11                                                                                                                                                                                                                                                                           <NA>
#> 12                                                                                                                                                                                                                                                               PARAMCD == "PFS"
#> 13                                                                                                                                                                                                                                                                           <NA>
#> 14                                                                                                                                                                                                                                                                           <NA>
#> 15                                                                                                                                                                                                                                                                PARAMCD == "OS"
#> 16                                                                                                                                                                                                                                                                           <NA>
#> 17                                                                                                                                                                                                                                                                           <NA>
#> 18                                                                                                                                                                                                                                                               PARAMCD == "PFS"
#> 19                                                                                                                                                                                                                                                                           <NA>
#> 20                                                                                                                                                                                                                                                                           <NA>
#> 21                                                                                                                                                                                                                ['PARAMCD == "OS"', 'TRT01P %in% c("Placebo", "Drug A 10 mg")']
#> 22                                                                                                                                                                                                                                                                           <NA>
#> 23                                                                                                                                                                                                                ['PARAMCD == "OS"', 'TRT01P %in% c("Placebo", "Drug A 20 mg")']
#> 24                                                                                                                                                                                                                                                                           <NA>
#> 25                                                                                                                                                                                                                                                               PARAMCD == "BOR"
#> 26                                                                                                                                                                                                                                                                           <NA>
#> 27                                                                                                                                                                                                                                                                           <NA>
#> 28                                                                                                                                                                                                                                                                 TRTEMFL == "Y"
#> 29                                                                                                                                                                                                                                                                           <NA>
#> 30                                                                                                                                                                                                                                                                 TRTEMFL == "Y"
#> 31                                                                                                                                                                                                                                                                           <NA>
#> 32                                                                                                                                                                                                                                                                 TRTEMFL == "Y"
#> 33                                                                                                                                                                                                                                                                           <NA>
#> 34                                                                                                                                                                                                                                            TRTEMFL == "Y" & AEREL == "RELATED"
#> 35                                                                                                                                                                                                                                                                           <NA>
#> 36                                                                                                                                                                                                                                                  TRTEMFL == "Y" & AESER == "Y"
#> 37                                                                                                                                                                                                                                                                           <NA>
#> 38                                                                                                                                                                                                                                     TRTEMFL == "Y" & AEACN == "DRUG WITHDRAWN"
#> 39                                                                                                                                                                                                                                                                           <NA>
#> 40                                                                                                                                                                                                                                      TRTEMFL == "Y" & as.numeric(AETOXGR) >= 3
#> 41                                                                                                                                                                                                                                                                           <NA>
#> 42                                                                                                                                                                                                                                                                 TRTEMFL == "Y"
#> 43                                                                                                                                                                                                                                                                           <NA>
#> 44                                                                                                                                                                                                                                                                           <NA>
#> 45                                                                                            ['PARAM %in% c("Hemoglobin (g/L)", "Neutrophils (10^9/L)", "Platelets (10^9/L)")', 'AVISIT %in% c("BASELINE", "CYCLE 2 DAY 1", "CYCLE 4 DAY 1", "CYCLE 6 DAY 1", "CYCLE 9 DAY 1")']
#> 46                                                                                                                                                                                                                                                                           <NA>
#> 47                                                                  ['PARAM %in% c("Alanine Aminotransferase (U/L)", "Aspartate Aminotransferase (U/L)", "Bilirubin (umol/L)")', 'AVISIT %in% c("BASELINE", "CYCLE 2 DAY 1", "CYCLE 4 DAY 1", "CYCLE 6 DAY 1", "CYCLE 9 DAY 1")']
#> 48                                                                                                                                                                                                                                                                           <NA>
#> 49                                                                                                                                                                                                                                                                           <NA>
#> 50                                                                                                                                                                                                                                                                           <NA>
#> 51                                                                                                                                                                                                                                                                           <NA>
#> 52                                                                                                                                                                                                                                                                           <NA>
#> 53                                                                                                                                                                                                                                                                           <NA>
#> 54                                                                                                                                                                                                                                                                           <NA>
#> 55 ['# condition of the template t_shift', 'AVISIT == "WORST POST-BASELINE"', '# condition of the template t_lab_shift', 'PARAMCD %in% c(r"---(HGB)---", r"---(NEUT)---", r"---(PLAT)---", r"---(ALT)---", r"---(AST)---", r"---(BILI)---") & (AVISIT == "WORST POST-BASELINE")']
#> 56                                                                                                                                                                                                                                                                           <NA>
#> 57                                                                                                                                                                                                                                                                           <NA>
#> 58                                                                                                                                                                PARAMCD %in% c("HGB", "NEUT", "PLAT", "ALT", "AST", "BILI") & !ABLFL %in% "Y" & AVISIT != "WORST POST-BASELINE"
#> 59                                                                                                                                                                                                                                                                           <NA>
#> 60                                                ['PARAM %in% c("Systolic Blood Pressure (mmHg)", "Diastolic Blood Pressure (mmHg)", "Pulse Rate (beats/min)", "Weight (kg)")', 'AVISIT %in% c("BASELINE", "CYCLE 2 DAY 1", "CYCLE 4 DAY 1", "CYCLE 6 DAY 1", "CYCLE 9 DAY 1")']
#> 61                                                                                                                                                                                                                                                                           <NA>
#> 62                                                                                                                                                        ['PARAMCD == "SYSBP"', 'AVISIT %in% c("BASELINE", "CYCLE 2 DAY 1", "CYCLE 4 DAY 1", "CYCLE 6 DAY 1", "CYCLE 9 DAY 1")']
#> 63                                                                                                                                                                                                                                                                           <NA>
#> 64                                                                                                                                                          ['PARAMCD == "HGB"', 'AVISIT %in% c("BASELINE", "CYCLE 2 DAY 1", "CYCLE 4 DAY 1", "CYCLE 6 DAY 1", "CYCLE 9 DAY 1")']
#> 65                                                                                                                                                                                                                                                                           <NA>
#> 66                                                                                                                                                                                                           PARAMCD == "ALT" & !ABLFL %in% "Y" & AVISIT != "WORST POST-BASELINE"
#> 67                                                                                                                                                                                                                                                                           <NA>
#> 68                                                                                                                                                             PARAMCD == "SYSBP" & AVISIT %in% c("BASELINE", "CYCLE 2 DAY 1", "CYCLE 4 DAY 1", "CYCLE 6 DAY 1", "CYCLE 9 DAY 1")
#> 69                                                                                                                                                                                                                                                                           <NA>
#> 70                                                                                                                                                                                                                                                                           <NA>
#> 71                                                                                                                                                                                                                                                                           <NA>
#> 72                                                                                                                                                                                                                                                                           <NA>
#> 73                                                                                                                                                                                                                                                     DCTREAS == "ADVERSE EVENT"
#> 74                                                                                                                                                                                                                                                                           <NA>
#> 75                                                                                                                                                                                                                                                                   DTHFL == "Y"
#> 76                                                                                                                                                                                                                                                                           <NA>
#> 77                                                                                                                                                                                                                                                                   AESER == "Y"
# }
options(old)
```
