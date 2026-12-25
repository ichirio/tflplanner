# The study's templates

Read when a request has `<!-- templates: TRUE -->` at its head. The templates are the study's series' (its copy), when the requests were written; name no other.

Take a template only from the study's series (with the series it extends): there are no others. When none fits, write the report as its own items (the series' most basic template), or ask. A default that differs from the shell is no reason that a template does not fit: write the argument. Write the template you took and why as one `ai: confirm` item, `{where: template, item: <template>, why: <one sentence>}`.

## Tables and listings: Templates first

These templates are available: a report kind written from a few arguments (the templates are listed below). When one fits a report, write that report as the template, not as its analyses and items:

- `template: {name: <template>, <argument>: <value>, ...}` (the arguments beside `name`) in place of `analysis`, `data` and the template's `content`. Always give the required arguments (marked * below: the `population` of a template that has no default for it, `param`) and the source datasets (`from`, and `subject_from` where the template has it, also when they are the default); give any other argument only when it differs from the default. The analysis set is the template's `population` argument. `tflspec_v1/t_summary` needs `population`, `by` and `continuous` and/or `categorical` (no default variables).
- Keep `id`, `kind`, `label`, `codelists` and `page` as for any report.
- `content`: only the report's own items, for what the template does not do (an item of the same function changes the template's: `plan_labels`, `plan_cells` ... merged by key).
- When no template fits, or the shell needs analyses no template has, write the report as the schema of `instructions-table.md` says (a report SPEC) on the series' most basic template, written as its own items (or the nearest template, the page differences as override cards after the report's own items). Never mix: a report has `template` or `analysis`, not both.
- An argument a template does not list is an error. Name only the templates and arguments below.

An example: a demographics table as its template (`spec/outputs/T-14-1-1.yml`), and the adverse events by SOC / PT with one argument that differs (`spec/outputs/T-14-3-1.yml`) -- one file a report.

```yaml
id: T-14-1-1
kind: table
label: "Demographic and Baseline Characteristics"
template:
  name: tflspec_v1/t_summary
  from: ADSL
  population: SAF
  by: TRT01A
  continuous: [AGE]
  categorical: [AGEGR1, SEX, RACE]
```

```yaml
id: T-14-3-1
kind: table
label: "Treatment-Emergent Adverse Events by System Organ Class and Preferred Term"
template:
  name: tflspec_v1/t_hierarchy
  population: SAF
  from: ADAE
  subject_from: ADSL
  by: TRT01A
  hierarchy: [AEBODSYS, AEDECOD]
  any_row: true
  any_row_label: "Subjects with at least one TEAE"
data:
  - {id: rec_sub, where: !r TRTEMFL == "Y"}
ai:
  assumptions:
    - {where: template, item: t_hierarchy, assumption: "the standard SOC / PT table: the shell has the same rows and columns", value: tflspec_v1/t_hierarchy}
```

### The templates

Each: its name, what it is, its kind and layout; then its parameters -- `name` [target] (the report's analysis set, subjects and records), * required, (its type), = its default, and what it is. A parameter left out takes its default, or the study standard's value where it says `study: <key>, else <fallback>` (`no fallback`: left unset): it is not written again. `!unset` (a default, or a value you write): leave the argument out of the call; for a flag (TRUE / FALSE) it is FALSE, the step off.

- Every template shows a value the data does not have as a 0 row when the report's `codelists:` lists it (value and label, in the shell's order).
- A default (`= ...`) is what a report gets when it does not write the argument: write the argument for the shell's value (`total_label: Total`).

- `tflspec_v1/l_records`: Listing of records (listing, series tflspec_v1)
  - `population` [target] (text) = ~: The analysis set adsl_sub keeps (data.yml's populations); none (the default) - not filtered, every subject of the source.
  - `where` [target] (r) = ~: A condition on the records lst_sub keeps, as R (AESER == "Y"); none - every record of the analysis set's subjects.
  - `subject_where` (r) = ~: A condition on the subjects adsl_sub keeps besides the analysis set, as R (AGE >= 65); none - every subject of the set.
  - `from`* (text) = ~: The dataset of the records (the data row lst_sub's from), e.g. ADAE.
  - `subject_from` (text) = ADSL: The dataset of the subjects (the data row adsl_sub's from), one row a subject. Default ADSL.
  - `subject_vars` (text, several) = []: ADSL variables added to each record (the data row lst_sub's add); empty for none.
  - `sort` (text, several) = ~: The records' order, a minus for descending (the data row lst_sub's arrange, after the by variables); empty for the data's order.
  - `columns`* (rows<vars,label,width,collapse_repeats>) = ~: The printed columns, left to right, one row a column (listing_col).
  - `by` (text, several) = ~: The variables that divide the listing (by_break); the records are ordered by them first. Empty for one listing.
  - `by_break` (choice: page | block) = page: How by divides it - page, a page each value (named by by_heading); block, a value's records kept together on a page where they fit.
  - `by_heading` (text) = ~: With by_break page, the page's name, the last title line ({value} the page's value); empty for <the by variables>: {value}.
  - `empty_text` (text) = (the default, whole, on the next line): The sentence shown when no record is left (plan_empty); empty for none.
    No observations meet the reporting criteria. (the series' `empty_text`)
  - `max_rows` (number) = 36 (the series' `max_rows_l_records`): The most rows a page holds.
  - `formats` (map<string,number|string>) = (the default, whole, on the next line): The decimals (or the format) of each statistic (a listing counts nothing; kept as every template has it). A report's names go over the series' formats; `!unset` removes one.
    {N: 0, mean: 2, sd: 3, median: 1, min: 0, max: 0, p: "xx.x%", AGE:mean: 1, AGE:sd: 2} (the series' `formats`)
- `tflspec_v1/t_by_visit`: Value and change from baseline by visit (table, series tflspec_v1)
  - `population` [target]* (text) = ~: The analysis set adsl_sub keeps (data.yml's populations); no default -- labs and vital signs are the safety set's, an efficacy summary the efficacy set's.
  - `where` [target] (r) = ~: A condition on the records rec_sub keeps besides the parameters, as R (ANL01FL == "Y"); none - every record of the parameters.
  - `subject_where` (r) = ~: A condition on the subjects adsl_sub keeps besides the analysis set, as R (AGE >= 65); none - every subject of the set.
  - `from`* (text) = ~: The BDS dataset of the records (the data row rec_sub's from), e.g. ADLB, ADVS or ADEG; no default.
  - `subject_from` (text) = ADSL: The dataset of the subjects (the data row adsl_sub's from), one row a subject. Default ADSL.
  - `param`* (text, several) = ~: The parameters summarised (their codes, the values of param_var), a page each; no default (the study's, tflplanner proposes them from the data).
  - `by`* (text, several) = ~: The column variable(s); the groups across.
  - `value` (text) = AVAL: The value variable, summarised for every record.
  - `change` (text) = CHG: The change from baseline variable (PCHG for the percent change), summarised for the records that have one.
  - `param_var` (text) = PARAMCD: The parameter variable; an analysis and a page a parameter.
  - `visit_var` (text) = AVISIT: The visit, a block of rows each, in the order of its code list.
  - `statistics` (text, several) = ["N", mean, sd, median, min, max, se, mean_lcl, mean_ucl]: The statistics the ARD holds for the value and the change; the cells print some of them.  The default adds the SE and the mean's 95% confidence limits, which f_trend draws.
  - `total` (flag) = false (the series' `total`): A Total column from the overall rows (the records of all the groups), its value and change.
  - `col_header_n_data` (text) = adsl_sub: The data row whose subjects are the column headers' N (the BIGN item counts it; one row a subject in each group).
  - `analysis_ids` (map<string,string>) = ~: An analysis id for a parameter, keyed by its value (ALT); empty for the parameter's value.
  - `formats` (map<string,number|string>) = (the default, whole, on the next line): The decimals (or the format) of each statistic; a parameter's own under its code ({ALT: {mean: 2}}). A report's names go over the series' formats; `!unset` removes one.
    {N: 0, mean: 2, sd: 3, median: 1, min: 0, max: 0, p: "xx.x%", AGE:mean: 1, AGE:sd: 2} (the series' `formats`)
  - `value_labels` (map<column,map<string,string>>) = {PARAMCD: {value: study$codelists$PARAMCD}}: The printed text of the values, a variable's codes to their text (PARAMCD, the visits).  By default PARAMCD takes the study's code list of that name; a list the study has not got is left out, the codes printed.
  - `value_label` (text) = Value: The heading of each group's value column.
  - `change_label` (text) = Change from Baseline: The heading of each group's change column.
  - `heading` (text) = Visit: The heading of the row-label column.
  - `group_header` (text) = "{col1} (N={n})": The heading over each group's value and change ({col1} the group, {n} its N); not with col_header.
  - `col_header` (rows<line, cols, span, text>) = ~: The whole column header, one row a cell (line, cols, span, text), as the tables sheet's col_header; empty for the header heading, group_header, value_label and change_label make.  Given, it replaces that header whole: not with heading, group_header, value_label or change_label.
  - `col_header_values` (map<string,logical|string|r>) = ~: What the header's tokens take, plan_col_header(values = ): {n: page} each page's N, {n: table} the analysis set's; empty for the BIGN item's N for {n}.
  - `total_label` (text) = Total (the series' `total_label`): The heading of the Total column.
  - `cells` (map<string,string>) = (the default, whole, on the next line): The rows of a visit, label to cell template, in order (the statistics in braces, among `statistics`).
    {n: "{N}", Mean (SD): "{mean} ({sd})", Median: "{median}", Min, Max: "{min}, {max}"}
  - `page_heading` (text) = "Parameter: {value}": The heading of a parameter's page ({value} the parameter).
  - `empty_text` (text) = (the default, whole, on the next line): The sentence shown when no record is left (plan_empty); empty for none.
    No observations meet the reporting criteria. (the series' `empty_text`)
- `tflspec_v1/t_dm_baseline`: Demographics (table, series tflspec_v1)
  - `from` (text) = ADSL: The dataset of the subjects (the data row adsl_sub's from), one row a subject. Default ADSL.
  - `population` [target] (text) = SAF (the series' `population_safety`): The analysis set adsl_sub keeps (data.yml's populations); the safety set by default.
  - `where` [target] (r) = ~: A condition on the subjects adsl_sub keeps besides the analysis set, as R (AGE >= 65); none - every subject of the set.
  - `by` (text, several) = TRT01A: The column variable(s); the groups across.
  - `continuous` (text, several) = ~: The continuous variables, in the order of the rows (this or categorical).
  - `categorical` (text, several) = ~: The categorical variables, in the order of the rows (this or continuous).
  - `total` (flag) = false (the series' `total`): A Total column from the overall rows.
  - `total_label` (text) = Total (the series' `total_label`): The heading of the Total column.
  - `missing_row` (flag) = true: A row for the missing values of a categorical variable.
  - `missing_label` (text) = Missing (the series' `missing_label`): The label of the missing row.
  - `col_header_n_data` (text) = adsl_sub: The data row whose subjects are the column headers' N (the BIGN item counts it; one row a subject in each group).
  - `denominator` (text) = ~: The data row the percentages divide by; empty for col_header_n_data's row.  For the subjects tested, a row of one record a subject and parameter (from the records row, distinct: [USUBJID, PARAMCD]): each parameter's count comes from the analysis's by.
  - `analysis_ids` (map<column,string>) = ~: An analysis id for each variable; empty for the variable's name.
  - `statistics` (text, several) = ~: More statistics of the continuous variables for the ARD, by their names in the statistics catalog (tfl_ard_statistics(), or the standard's ard_statistics.yml); the ARD has the statistics the cells name, then these.
  - `formats` (map<string,number|string>) = (the default, whole, on the next line): The decimals (or the format) of each statistic; VAR:stat for one variable. A report's names go over the series' formats; `!unset` removes one.
    {N: 0, mean: 2, sd: 3, median: 1, min: 0, max: 0, p: "xx.x%", AGE:mean: 1, AGE:sd: 2} (the series' `formats`)
  - `labels` (map<column,string>) = ~: The row label of each variable; empty for the variable's label.
  - `value_labels` (map<column,r>) = (the default, whole, on the next line): The label of each value of a variable, code to text ({SEX: {F: Female}}) or a study list (!r study$codelists$SEX); empty for the code list's labels.  It goes with labels in one plan_labels, a variable's heading kept.
    {SEX: {value: study$codelists$SEX}, AGEGR1: {value: study$codelists$AGEGR1}, RACE: {value: study$codelists$RACE}, ETHNIC: {value: study$codelists$ETHNIC}}
  - `nest` (map<column,map<column,string>>) = ~: A variable's rows under one level of another, {nested variable: {parent variable: level}}.  Write the level as the table shows it (the code list's label, not the code).  Empty for no nesting.
  - `cells` (map<string,string>) = (the default, whole, on the next line): The rows of a continuous variable, label to cell template, in order.
    {n: "{N}", Mean (SD): "{mean} ({sd})", Median: "{median}", Min, Max: "{min}, {max}"}
  - `count_cell` (text) = ~: The cell template of a categorical count; empty for the series' style_table cells card (n (%), 0 for no count; an n (%) template has no default of its own).
  - `col_header` (rows<line, cols, span, text>) = (the default, whole, on the next line): The whole column header, one row a cell (line, cols, span, text), as the tables sheet's col_header.  The default is the arm name line over Characteristic and the (N={n}) line under it.  Given, it replaces that header whole, and so does a child template's default.
    [{line: "1", cols: row_label}, {line: "1", cols: .values, span: each, text: "{col}"}, {line: "2", cols: row_label, text: Characteristic}, {line: "2", cols: .values, span: each, text: "(N={n})"}]
  - `col_header_values` (map<string,logical|string|r>) = ~: What the header's tokens take, plan_col_header(values = ): {n: page} each page's N, {n: table} the analysis set's; empty for the BIGN item's N for {n}.
  - `max_rows` (number) = 26 (the series' `max_rows_t_summary`): The most rows a page holds.
  - `empty_text` (text) = (the default, whole, on the next line): The sentence shown in place of the rows when the table has no record at all (no subject has one); empty for the 0 rows as they are.
    No observations meet the reporting criteria. (the series' `empty_text`)
- `tflspec_v1/t_event`: Subjects by condition (table, series tflspec_v1)
  - `population` [target] (text) = SAF (the series' `population_safety`): The analysis set adsl_sub keeps (data.yml's populations); !unset keeps every subject.
  - `subject_where` (r) = ~: A condition on the subjects adsl_sub keeps besides the analysis set, as R (AGE >= 65); none - every subject of the set.
  - `from` (text) = ~: The dataset of the records (the data row rec_sub's from); needed when a row reads rec_sub.
  - `subject_from` (text) = ADSL: The dataset of the subjects (the data row adsl_sub's from), one row a subject. Default ADSL.
  - `where` [target] (r) = ~: A condition on the records rec_sub keeps, as R (TRTEMFL == "Y"); none - every record of the analysis set's subjects.
  - `by`* (text, several) = ~: The column variable(s); the groups across.
  - `events`* (rows<id, label, where, data>) = ~: The rows, one a condition, in order: id, label, where (R) and data (rec_sub, the records, by default; adsl_sub, the subjects).
  - `total` (flag) = false (the series' `total`): A Total column, all the groups' subjects together.
  - `total_label` (text) = Total (the series' `total_label`): The heading of the Total column.
  - `col_header_n_data` (text) = adsl_sub: The data row whose subjects are the column headers' N and the percentages' denominator (the BIGN item counts it; one row a subject in each group).
  - `formats` (map<string,number|string>) = (the default, whole, on the next line): The decimals (or the format) of each statistic. A report's names go over the series' formats; `!unset` removes one.
    {N: 0, mean: 2, sd: 3, median: 1, min: 0, max: 0, p: "xx.x%", AGE:mean: 1, AGE:sd: 2} (the series' `formats`)
  - `heading` (text) = ~: The heading of the row-label column; empty for none.
  - `value_header` (text) = "{col}\n(N={n})\nn (%)": The heading over each value column ({col} the column, {n} its N, \n a line break).
  - `count_cell` (text) = ~: The cell template of a count; empty for the series' style_table cells card (n (%), 0 for no count).
  - `max_rows` (number) = 24 (the series' `max_rows_t_event`): The most rows a page holds.
- `tflspec_v1/t_hierarchy`: Records by hierarchy (table, series tflspec_v1)
  - `population` [target] (text) = SAF (the series' `population_safety`): The analysis set adsl_sub keeps (data.yml's populations).
  - `where` [target] (r) = ~: A condition on the records rec_sub keeps, as R (AESER == "Y"); none - every record of the analysis set's subjects.
  - `subject_where` (r) = ~: A condition on the subjects adsl_sub keeps besides the analysis set, as R (AGE >= 65); none - every subject of the set.
  - `from` (text) = ADAE: The dataset of the records (the data row rec_sub's from). Default ADAE.
  - `subject_from` (text) = ADSL: The dataset of the subjects (the data row adsl_sub's from), one row a subject. Default ADSL.
  - `by`* (text, several) = ~: The column variable(s); the groups across.
  - `hierarchy` (text, several) = [AEBODSYS, AEDECOD]: The levels of the rows, outer first. Default SOC then PT (AEBODSYS, AEDECOD).
  - `any_row` (flag) = true: A first row of the subjects with at least one record.
  - `total` (flag) = false (the series' `total`): A Total column from the overall rows.
  - `col_header_n_data` (text) = adsl_sub: The data row whose subjects are the column headers' N (the BIGN item counts it; one row a subject in each group).
  - `denominator` (text) = ~: The data row the percentages divide by; empty for col_header_n_data's row.  For the subjects tested, a row of one record a subject and parameter (from the records row, distinct: [USUBJID, PARAMCD]): each parameter's count comes from the analysis's by.
  - `min_pct` (number) = 0: Keep only the rows with at least this percentage; 0 keeps every row.
  - `min_pct_in` (choice: any | all | total) = any: Where min_pct must be reached; any group, all groups or the Total column.
  - `analysis_ids` (map<string,string>) = ~: An analysis id for a depth, keyed by its own - ANY (the any row), L1, L2, ... one for each level; empty for ANY, L1, L2, ...
  - `formats` (map<string,number|string>) = (the default, whole, on the next line): The decimals (or the format) of each statistic. A report's names go over the series' formats; `!unset` removes one.
    {N: 0, mean: 2, sd: 3, median: 1, min: 0, max: 0, p: "xx.x%", AGE:mean: 1, AGE:sd: 2} (the series' `formats`)
  - `risk_diff` (flag) = false: A column of the difference in the percentage of subjects between two groups (risk_diff_arms), with its confidence interval, in each row; the generated program needs the package ratesci.  Not with worst_var.
  - `risk_diff_arms` (text, several) = ~: The two groups of the risk difference, the first minus the second (Drug X, Placebo); needed with risk_diff.
  - `risk_diff_method` (choice: newcombe) = newcombe: The method of the risk difference's interval; newcombe, Newcombe's hybrid score interval (MOVER-Wilson).
  - `conf_level` (number) = 0.95 (the series' `conf_level`): The level of the risk difference's confidence interval (0.95 is 95%).
  - `worst_var` (text) = ~: A graded column (AESEV, AETOXGR); each row's subjects split by their worst level of it, a column for each group and level.  Empty for none.  Not with risk_diff.
  - `worst_levels` (text, several) = ~: The levels of worst_var, the mildest first; empty for its code list's order.  With neither a code list nor worst_levels it is an error (the order is not read from the letters).  A record with no level is a Missing column, last, only when the data have one.
  - `any_row_label` (text) = Subjects with at least one event (the series' `any_row_label`): The label of the first row, the subjects with at least one record (any_row).
  - `heading` (text, several) = ~: The heading of the row-label column, one text a level (a line each); empty for none.
  - `value_header` (text) = "{col}\n(N={n})\nn (%)": The heading over each value column ({col} the column, {n} its N, \n a line break); not with col_header.
  - `col_header` (rows<line, cols, span, text>) = (the default, whole, on the next line): The whole column header, one row a cell (line, cols, span, text), as the tables sheet's col_header; the default is the header heading and value_header make.  Given, it replaces that header whole: not with heading or value_header.
    [{line: "1", cols: row_label}, {line: "1", cols: .values, span: each, text: "{col}\n(N={n})\nn (%)"}, {line: "2", cols: row_label}, {line: "2", cols: .values}]
  - `col_header_values` (map<string,logical|string|r>) = ~: What the header's tokens take, plan_col_header(values = ): {n: page} each page's N, {n: table} the analysis set's; empty for the BIGN item's N for {n}.
  - `sort_column` (text) = ~: The group (column) whose count orders the rows, the most frequent first; empty for the total of all columns.  A finer order is a plan_sort card after this one.
  - `count_cell` (text) = ~: The cell template of a count; empty for the series' style_table cells card (n (%), 0 for no count; an n (%) template has no default of its own).
  - `risk_diff_cell` (text) = "{estimate:.1f%} ({conf.low:.1f%}, {conf.high:.1f%})": The cell template of the risk difference ({estimate}, {conf.low}, {conf.high}; .1f% a percentage with one decimal).
  - `risk_diff_header` (text) = "Risk difference (%)\n(95% CI)": The heading over the risk difference's column (\n a line break); write the confidence level in it when conf_level is not 0.95.
  - `empty_text` (text) = (the default, whole, on the next line): The sentence shown when no record is left (plan_empty); empty for none.
    No observations meet the reporting criteria. (the series' `empty_text`)
  - `max_rows` (number) = 24 (the series' `max_rows_t_hierarchy`): The most rows a page holds.
- `tflspec_v1/t_listing_summary`: Listing of values by subject with their summary (table, series tflspec_v1)
  - `population` [target]* (text) = ~: The analysis set adsl_sub keeps (data.yml's populations); no default -- PK parameters are the PK set's, vital signs the safety set's.
  - `where` [target] (r) = ~: A condition on the records rec_sub keeps, as R (ANL01FL == "Y"); none - every record of the analysis set's subjects.
  - `subject_where` (r) = ~: A condition on the subjects adsl_sub keeps besides the analysis set, as R (AGE >= 65); none - every subject of the set.
  - `from`* (text) = ~: The dataset of the records (the data row rec_sub's from), e.g. ADPC, ADPP, ADVS.
  - `subject_from` (text) = ADSL: The dataset of the subjects (the data row adsl_sub's from), one row a subject. Default ADSL.
  - `subject_vars` (text, several) = []: ADSL variables added to each record (the data row rec_sub's add), for the subject's row label (AGE, SEX); empty for none.
  - `by`* (text, several) = ~: The groups (an arm), a page each; the summary is by them too.  For one page, a variable with one value.
  - `param_var` (text) = ~: A variable of the records that divides the pages and the analyses too (the analyte, the parameter); empty for none.
  - `across`* (text) = ~: The variable whose values are the columns (the time point, the PK parameter, the visit), in the order of the study's code list; with none, in the order they first come in the data, so give one when the order matters. A value with no record has no column.
  - `value` (text) = AVAL: The value in a cell, and the one the summary is of.
  - `statistics` (text, several) = ~: More statistics for the ARD, by their names in tfl_ard_statistics(); the ARD has the statistics the cells name, then these.
  - `analysis_ids` (map<string,string>) = ~: An analysis id for a value of param_var, keyed by the value; empty for the value itself (SUMM with no param_var).
  - `formats` (map<string,number|string>) = (the default, whole, on the next line): The format of each summary statistic, decimals (1) or significant digits (4s), the same in every column; a parameter's own in a nested map keyed by its PARAMCD ({AUCLST: {mean: 2}}, when PARAMCD is across or param_var).  A flat VAR:stat key is a variable's own.
    {N: 0, mean: 2, sd: 3, median: 1, min: 0, max: 0, p: "xx.x%", AGE:mean: 1, AGE:sd: 2} (the series' `formats`)
  - `value_cell` (text) = "{value}": A subject's value in the listing ({value} the value).
  - `na` (text) = "": What the listing prints for no value (plan_cells' na).
  - `subject` (text) = "{USUBJID}": A subject's row label ({<variable>}, e.g. {USUBJID}/{AGE}/{SEX} with subject_vars AGE and SEX).
  - `heading` (text) = Subject ID: The heading of the row-label column (the subjects').
  - `across_heading` (text) = ~: The heading over the columns (e.g. Time Relative to Dose); empty for one heading line.
  - `summary_label` (text) = Summary Statistics: The summary's heading row.
  - `cells` (map<string,string>) = (the default, whole, on the next line): The summary's rows, label to cell template, in order (tokens without digits; the digits are formats').
    {n: "{N}", Mean (SD): "{mean} ({sd})", Median: "{median}", Min, Max: "{min}, {max}"}
  - `page_heading` (text) = ~: A page's name, the last title line ({<variable>} the values of param_var and the groups); empty for their values, a line each.
  - `decimal_align` (flag) = true: The values aligned on the decimal point.
  - `split_at` (text) = ~: The value of `across` that starts a second block of columns; empty for one block.
  - `max_rows` (number) = 36 (the series' `max_rows_t_listing_summary`): The most rows a page holds.
  - `empty_text` (text) = (the default, whole, on the next line): The sentence shown when no record is left (plan_empty); empty for none.
    No observations meet the reporting criteria. (the series' `empty_text`)
- `tflspec_v1/t_pk_conc`: PK concentrations by subject with their summary (table, series tflspec_v1)
  - `population` [target] (text) = PK (the series' `population_pk`): The analysis set adsl_sub keeps (data.yml's populations).
  - `where` [target] (r) = ~: A condition on the records pc_sub keeps, as R (ANL01FL == "Y"); none - every record of the analysis set's subjects.
  - `subject_where` (r) = ~: A condition on the subjects adsl_sub keeps besides the analysis set, as R (AGE >= 65); none - every subject of the set.
  - `from` (text) = ADPC: The dataset of the concentrations (the data row pc_sub's from).
  - `subject_from` (text) = ADSL: The dataset of the subjects (the data row adsl_sub's from), one row a subject. Default ADSL.
  - `subject_vars` (text, several) = []: ADSL variables added to each record (the data row pc_sub's add), for the subject's row label (AGE, SEX); empty for none.
  - `blq` (r) = ~: The records below the limit of quantification (R, e.g. BLQFL == "Y"); the listing prints blq_label for them. Empty for none. The summary reads the values as they are.
  - `by`* (text, several) = ~: The groups, a page each (an arm); the summary is by them too.
  - `param_var` (text) = PARAMCD: The analyte, a page and an analysis each.
  - `across` (text) = ATPT: The time point, the columns, in the order of the study's code list; with none, in the order they first come in the data, so give one when the order matters. A time point with no record has no column.
  - `value` (text) = AVAL: The concentration.
  - `statistics` (text, several) = ~: More statistics for the ARD, by their names in tfl_ard_statistics(); the ARD has the statistics the cells name, then these.
  - `analysis_ids` (map<string,string>) = ~: An analysis id for an analyte, keyed by its value (DRUGX); empty for the analyte's value.
  - `formats` (map<string,number|string>) = (the default, whole, on the next line): The digits of each summary statistic, decimals (1) or significant digits (4s); the summary's plan_digits.
    {N: 0, mean: 4s, sd: 5s, se: 5s, cv: 1, median: 4s, min: 3s, max: 3s} (the series' `formats_pk`)
  - `value_cell` (text) = "{value:.3s}": A subject's concentration in the listing ({value} the value; 3 significant digits).
  - `blq_label` (text) = BLQ: What the listing prints for a BLQ record (with blq).
  - `na` (text) = "": What the listing prints for no value (a missing value, no sample; plan_cells' na).
  - `subject` (text) = "{USUBJID}": A subject's row label ({<variable>}, e.g. {USUBJID}/{AGE}/{SEX} with subject_vars AGE and SEX).
  - `heading` (text) = Subject ID: The heading of the row-label column (the subjects').
  - `across_heading` (text) = Time Relative to Dose: The heading over the time points; empty for one heading line.
  - `summary_label` (text) = Summary Statistics: The summary's heading row.
  - `cells` (map<string,string>) = (the default, whole, on the next line): The summary's rows, label to cell template, in order (tokens without digits; the digits are formats').
    {N: "{N}", Mean: "{mean}", SD: "{sd}", SE: "{se}", CV(%): "{cv}", Median: "{median}", Min: "{min}", Max: "{max}"}
  - `page_heading` (text) = ~: A page's name, the last title line ({<variable>} the analyte's and the groups' values); empty for their values, a line each.
  - `decimal_align` (flag) = true: The values aligned on the decimal point.
  - `split_at` (text) = ~: The time point that starts a second block of columns; empty for one block.
  - `max_rows` (number) = 36 (the series' `max_rows_t_pk_conc`): The most rows a page holds.
  - `empty_text` (text) = (the default, whole, on the next line): The sentence shown when no record is left (plan_empty); empty for none.
    No observations meet the reporting criteria. (the series' `empty_text`)
- `tflspec_v1/t_shift`: Shift from baseline (table, series tflspec_v1)
  - `population` [target] (text) = SAF (the series' `population_safety`): The analysis set adsl_sub keeps (data.yml's populations).
  - `where` [target] (r) = ~: A condition on the records rec_sub keeps, as R (AESER == "Y"); none - every record of the analysis set's subjects.
  - `subject_where` (r) = ~: A condition on the subjects adsl_sub keeps besides the analysis set, as R (AGE >= 65); none - every subject of the set.
  - `from` (text) = ADLB: The dataset of the records (the data row rec_sub's from).
  - `subject_from` (text) = ADSL: The dataset of the subjects (the data row adsl_sub's from), one row a subject. Default ADSL.
  - `by`* (text, several) = ~: The column variable(s); the groups across.
  - `baseline` (text) = BNRIND: The category at baseline, the rows.
  - `post` (text) = ANRIND: The category after baseline, the columns under each group.
  - `param_var` (text) = PARAMCD: The parameter, a page and an analysis each.
  - `missing_row` (flag) = true: A row for the subjects with no category at baseline.
  - `missing_label` (text) = Missing (the series' `missing_label`): The label of the missing row.
  - `baseline_total` (flag) = true: A Total row, the subjects of all the categories at baseline.
  - `post_total` (flag) = false: A Total column under each group, the subjects of all the categories after baseline.
  - `total` (flag) = false (the series' `total`): A Total column from the overall rows.
  - `col_header_n_data` (text) = adsl_sub: The data row whose subjects are the column headers' N (the BIGN item counts it; one row a subject in each group).
  - `denominator` (text) = ~: The data row the percentages divide by; empty for col_header_n_data's row.  For the subjects tested, a row of one record a subject and parameter (from the records row, distinct: [USUBJID, PARAMCD]): each parameter's count comes from the analysis's by.
  - `analysis_ids` (map<string,string>) = ~: An analysis id for a parameter, keyed by its value (ALT); empty for the parameter's value.
  - `formats` (map<string,number|string>) = (the default, whole, on the next line): The decimals (or the format) of each statistic. A report's names go over the series' formats; `!unset` removes one.
    {N: 0, mean: 2, sd: 3, median: 1, min: 0, max: 0, p: "xx.x%", AGE:mean: 1, AGE:sd: 2} (the series' `formats`)
  - `value_labels` (map<column,map<string,string>>) = ~: The printed text of the values, a variable's codes to their text (PARAMCD, the categories); empty for the codes.
  - `heading` (text) = Baseline: The heading of the row-label column.
  - `post_header` (text) = "{col}": The heading over each category after baseline ({col} the category).
  - `group_header` (text) = "{col1} (N={n})": The heading over each group's columns ({col1} the group, {n} its N); not with col_header.
  - `col_header` (rows<line, cols, span, text>) = (the default, whole, on the next line): The whole column header, one row a cell (line, cols, span, text), as the tables sheet's col_header; the default is the header heading, group_header and post_header make (span {by}: the group variable's name; with several by columns, a spanner line each).  Given, it replaces that header whole: not with heading, post_header or group_header.
    [{line: "1", cols: row_label}, {line: "1", cols: .values, span: "{by}", text: "{col1} (N={n})"}, {line: "2", cols: row_label, text: Baseline}, {line: "2", cols: .values, span: each, text: "{col}"}]
  - `col_header_values` (map<string,logical|string|r>) = ~: What the header's tokens take, plan_col_header(values = ): {n: page} each page's N, {n: table} the analysis set's; empty for the BIGN item's N for {n}.
  - `baseline_total_label` (text) = Total (the series' `total_label`): The label of the Total row (and of the Total column).
  - `total_label` (text) = Total (the series' `total_label`): The heading of the Total column.
  - `count_cell` (text) = "{n} ({p:.1f%})" (the series' `count_cell`): The cell template of a count; the series' count_cell by default.
  - `page_heading` (text) = "Parameter: {value}": The heading of a parameter's page ({value} the parameter).
  - `empty_text` (text) = (the default, whole, on the next line): The sentence shown when no record is left (plan_empty); empty for none.
    No observations meet the reporting criteria. (the series' `empty_text`)
- `tflspec_v1/t_summary`: Summary (table, series tflspec_v1)
  - `from` (text) = ADSL: The dataset of the subjects (the data row adsl_sub's from), one row a subject. Default ADSL.
  - `population` [target]* (text) = ~: The analysis set adsl_sub keeps (data.yml's populations); no default, give the one the table or figure is of.
  - `where` [target] (r) = ~: A condition on the subjects adsl_sub keeps besides the analysis set, as R (AGE >= 65); none - every subject of the set.
  - `by`* (text, several) = ~: The column variable(s); the groups across.
  - `continuous` (text, several) = ~: The continuous variables, in the order of the rows (this or categorical).
  - `categorical` (text, several) = ~: The categorical variables, in the order of the rows (this or continuous).
  - `total` (flag) = false (the series' `total`): A Total column from the overall rows.
  - `total_label` (text) = Total (the series' `total_label`): The heading of the Total column.
  - `missing_row` (flag) = true: A row for the missing values of a categorical variable.
  - `missing_label` (text) = Missing (the series' `missing_label`): The label of the missing row.
  - `col_header_n_data` (text) = adsl_sub: The data row whose subjects are the column headers' N (the BIGN item counts it; one row a subject in each group).
  - `denominator` (text) = ~: The data row the percentages divide by; empty for col_header_n_data's row.  For the subjects tested, a row of one record a subject and parameter (from the records row, distinct: [USUBJID, PARAMCD]): each parameter's count comes from the analysis's by.
  - `analysis_ids` (map<column,string>) = ~: An analysis id for each variable; empty for the variable's name.
  - `statistics` (text, several) = ~: More statistics of the continuous variables for the ARD, by their names in the statistics catalog (tfl_ard_statistics(), or the standard's ard_statistics.yml); the ARD has the statistics the cells name, then these.
  - `formats` (map<string,number|string>) = (the default, whole, on the next line): The decimals (or the format) of each statistic; VAR:stat for one variable. A report's names go over the series' formats; `!unset` removes one.
    {N: 0, mean: 2, sd: 3, median: 1, min: 0, max: 0, p: "xx.x%", AGE:mean: 1, AGE:sd: 2} (the series' `formats`)
  - `labels` (map<column,string>) = ~: The row label of each variable; empty for the variable's label.
  - `value_labels` (map<column,r>) = ~: The label of each value of a variable, code to text ({SEX: {F: Female}}) or a study list (!r study$codelists$SEX); empty for the code list's labels.  It goes with labels in one plan_labels, a variable's heading kept.
  - `nest` (map<column,map<column,string>>) = ~: A variable's rows under one level of another, {nested variable: {parent variable: level}}.  Write the level as the table shows it (the code list's label, not the code).  Empty for no nesting.
  - `cells` (map<string,string>) = (the default, whole, on the next line): The rows of a continuous variable, label to cell template, in order.
    {n: "{N}", Mean (SD): "{mean} ({sd})", Median: "{median}", Min, Max: "{min}, {max}"}
  - `count_cell` (text) = ~: The cell template of a categorical count; empty for the series' style_table cells card (n (%), 0 for no count; an n (%) template has no default of its own).
  - `col_header` (rows<line, cols, span, text>) = (the default, whole, on the next line): The whole column header, one row a cell (line, cols, span, text), as the tables sheet's col_header.  The default is the arm name line over Characteristic and the (N={n}) line under it.  Given, it replaces that header whole, and so does a child template's default.
    [{line: "1", cols: row_label}, {line: "1", cols: .values, span: each, text: "{col}"}, {line: "2", cols: row_label, text: Characteristic}, {line: "2", cols: .values, span: each, text: "(N={n})"}]
  - `col_header_values` (map<string,logical|string|r>) = ~: What the header's tokens take, plan_col_header(values = ): {n: page} each page's N, {n: table} the analysis set's; empty for the BIGN item's N for {n}.
  - `max_rows` (number) = 26 (the series' `max_rows_t_summary`): The most rows a page holds.
  - `empty_text` (text) = (the default, whole, on the next line): The sentence shown in place of the rows when the table has no record at all (no subject has one); empty for the 0 rows as they are.
    No observations meet the reporting criteria. (the series' `empty_text`)

## Figures: Templates first

These figure templates are available: a figure kind written from a few arguments (listed below). When one fits the figure, answer with it:

- `template: {name: <template>, <argument>: <value>, ...}` -- a mapping with the arguments beside `name`. Always give the required arguments (marked * below: `population`, `param`) and the source datasets (`from`, and `subject_from` where the template has it, also when they are the default); give any other argument only when it differs from the default.
- No `data:` map and no `plot`: the template's rows make its data from its arguments (`from`, `subject_from`, `param`; the analysis set is its `population`), and its axes and legend are its arguments too (`x_label`, `y_label`, `x_max`, `y_max`, `legend_position`). The check refuses an answer with a template and a `data:` map or `plot`. A row of the figure's own is a data row in a flat `data:` list.
- `content`: only the figure's own items, for what the template does not draw (a reference line, a label), each one function call (`- geom_hline: {...}`).
- Then `ai:`, as AGENTS.md says.
- When no template fits, ask in a question; do not write the figure's plot as a design.
- An argument a template does not list is an error. Name only the templates and arguments below.
- Kaplan-Meier figures: `tflspec_v1/f_km`, with `by` (the curves' variable, required), `population` (required: the analysis set, no default), `param` (required: the PARAMCD of the endpoint, no default), `time_unit`, `x_label`, `y_label` and `legend_position` as arguments. The look (censor marks' shape, line widths, palette, theme) is the study's figure style, not an argument.

An example: Kaplan-Meier curves of progression-free survival by arm, with a dashed line at the median (`spec/outputs/F-14-2-1.yml`).  The template reads its own data: the endpoint is its `param` argument and the analysis set its `population` argument -- no `data:` map (a check error) and no `plot:` (a figure of cards does not read it); the axis titles, limits and the legend are its arguments (`x_label`, `y_label`, `x_max`, `legend_position`).  A row of its own would be a data row in a flat `data:` list.  A `content:` item adds a layer after the template's (`- geom_hline: {...}`).

```yaml
id: F-14-2-1
kind: figure
label: "Kaplan-Meier Plot of Progression-Free Survival"
template:
  name: tflspec_v1/f_km
  from: ADTTE
  subject_from: ADSL
  population: FAS
  param: PFS
  by: TRT01A
  time_unit: months
content:
  - geom_hline: {yintercept: 0.5, linetype: dashed}
ai:
  assumptions:
    - {where: template, item: km_simple, assumption: "the KM plot by arm in months, the legend at the bottom", value: tflspec_v1/f_km}
```

### The templates

Each: its name, what it is, its kind and layout; then its parameters -- `name` [target] (the report's analysis set, subjects and records), * required, (its type), = its default, and what it is. A parameter left out takes its default, or the study standard's value where it says `study: <key>, else <fallback>` (`no fallback`: left unset): it is not written again. `!unset` (a default, or a value you write): leave the argument out of the call; for a flag (TRUE / FALSE) it is FALSE, the step off.

- Every template shows a value the data does not have as a 0 row when the report's `codelists:` lists it (value and label, in the shell's order).
- A default (`= ...`) is what a report gets when it does not write the argument: write the argument for the shell's value (`total_label: Total`).

- `tflspec_v1/f_box`: Box plot over x (figure, series tflspec_v1)
  - `population` [target]* (text) = ~: The analysis set adsl_sub keeps (data.yml's populations); no default -- labs and vital signs are the safety set's, an efficacy value the efficacy set's.
  - `where` [target] (r) = ~: A condition on the records rec_sub keeps besides the parameter, as R (ANL01FL == "Y"); none - every record of the parameter.
  - `subject_where` (r) = ~: A condition on the subjects adsl_sub keeps besides the analysis set, as R (AGE >= 65); none - every subject of the set.
  - `from`* (text) = ~: The BDS dataset of the records (the data row rec_sub's from), e.g. ADLB, ADVS, ADEG or ADPC; no default.
  - `subject_from` (text) = ADSL: The dataset of the subjects (the data row adsl_sub's from), one row a subject. Default ADSL.
  - `param`* (text) = ~: The parameter drawn (its code, a value of param_var); no default (the study's, tflplanner proposes it from the data).
  - `by`* (text) = ~: The group variable; a box a group at each x (ADSL's, added to rec_sub).
  - `value`* (text) = ~: The variable whose distribution is drawn (AVAL, CHG, PCHG ...); the records with a value are summarised.
  - `x` (text) = AVISIT: The x axis variable (the visit, a time ...), in the order of its code list.
  - `param_var` (text) = PARAMCD: The parameter variable; the analysis's id is the parameter.
  - `formats` (map<string,number|string>) = (the default, whole, on the next line): The decimals (or the format) of each statistic of the ARD (the figure draws the values, not their text). A report's names go over the series' formats; `!unset` removes one.
    {N: 0, mean: 2, sd: 3, median: 1, min: 0, max: 0, p: "xx.x%", AGE:mean: 1, AGE:sd: 2} (the series' `formats`)
  - `x_type` (choice: discrete | continuous) = discrete: discrete: x's values evenly spaced, in their order (visits); continuous: x as numbers on a scale (a time).
  - `log_y` (flag) = false: The y axis on a log scale (a PK concentration).
  - `y_min` (number) = ~: Where the y axis starts; none - ggplot2's. Only what is shown: the ARD's values do not change.
  - `y_max` (number) = ~: Where the y axis ends; none - ggplot2's. Only what is shown: the ARD's values do not change.
  - `y_breaks` (number, several) = ~: The breaks of the y axis; none - ggplot2's.
  - `x_breaks` (number, several) = ~: The breaks of the x axis (the sampling times), for x_type continuous; none - ggplot2's. A discrete x has a break at each value.
  - `x_angle` (choice: 0 | 45 | 90) = 0: The angle of the x axis's texts in degrees, for long visit names: 0 (level), 45 or 90.
  - `ref_y` (number, several) = ~: The y values of the horizontal reference lines (0 for a change, the limits of normal); none - no line. Their look is the figure style's (ref_line_colour, ref_linetype, ref_line_width).
  - `whiskers` (choice: tukey | range | p5_p95) = tukey: tukey: the whiskers end at the lowest and the highest record within 1.5 times the box's height of it, the records beyond are outliers; range: at the lowest and the highest record, no outliers; p5_p95: at the 5th and the 95th percentile (the ARD's p5 and p95), the records beyond are outliers.
  - `outliers` (flag) = true: The outliers drawn as points (whiskers tukey or p5_p95).
  - `points` (flag) = false: Every record drawn as a point over its box (a small study); the outliers are among them, not drawn again. The points are spread sideways only, so that equal values are seen.
  - `mean_point` (flag) = true: The mean drawn as a point in each box.
  - `box_width` (number) = 0.6: The width of a box, in x's units.
  - `dodge` (number) = 0.75: How far apart the groups' boxes at an x are drawn (0 for none), in x's units.
  - `colours` (map<string,colour>) = ~: The colour of each group, by its name. None - the study's palette (scale_colour_tfl) in the group order.
  - `shapes` (map<string,string>) = ~: The shape of each group's points (the outliers, and all the records when points), by its name (triangle, square; ggplot2's shape names). None - one shape.
  - `x_label` (text) = ~: The x axis title. None - x's label in the study's code lists (the list variable), else its name.
  - `y_label` (text) = ~: The y axis title. None - the value's label in the study's code lists (the list variable), else its name.
  - `axis_title_width` (number) = study: figure_style.axis_title_width, else 50: The number of characters after which an axis title wraps onto a new line (the study's figure style, else 50); `!unset` for no wrap.
  - `legend_position` (choice: bottom | right | top | none) = bottom: Where the legend goes; none for no legend.
  - `legend_title` (text) = "": The legend title; empty for none.
  - `legend_n` (flag) = false: Whether each group's name in the legend has its number of subjects, Drug X (N=20): the analysis set's, from the report's ARD.
  - `n_table` (flag) = true: A table of the N (the records with a value) of each group at each x, under the x axis.
  - `n_title` (text) = "n": The title of the N table.
  - `n_height` (number) = 0.2: The height of the N table, as a share of the figure's.
- `tflspec_v1/f_forest_hr`: Forest plot, hazard ratio by subgroup (figure, series tflspec_v1)
  - `from` (text) = ADTTE: The dataset of the times to event (the data row adtte_sub's from). Default ADTTE.
  - `subject_from` (text) = ADSL: The dataset of the subjects (the data row adsl_sub's from), one row a subject. Default ADSL.
  - `param`* (text) = ~: The parameter (PARAMCD) whose time to event is compared; no default, give the endpoint (OS, PFS ...). A where on the report's own adtte_sub row replaces it.
  - `population` [target] (text) = FAS (the series' `population_efficacy`): The analysis set adsl_sub keeps (data.yml's populations).
  - `where` [target] (r) = ~: A condition on the records adtte_sub keeps besides the parameter (an evaluator, a flag ...), as R; none - every record of the parameter.
  - `subject_where` (r) = ~: A condition on the subjects adsl_sub keeps besides the analysis set, as R (AGE >= 65); none - every subject of the set.
  - `by`* (text) = ~: The treatment variable compared.
  - `ref` (text) = ~: The reference arm of the hazard ratios, whatever the code list's order; empty for the first arm with subjects in the code list's order.
  - `comparison` (text) = ~: The arm compared against the reference
  - `conditions` (rows<subgroup,subgroup_lvl,where>) = []: The subgroup rows, one a subgroup level, after the ALL row.
  - `subgroup_vars` (text, several) = []: The subject-level variables the subgroup conditions read, joined from adsl_sub.
  - `strata` (text, several) = ~: The variables of adtte_sub that stratify the overall row's Cox model (the primary analysis's); none - not stratified. The subgroups' rows are never stratified.
  - `time` (text) = AVAL (the series' `time`): The column of the time to event.
  - `censor` (text) = CNSR (the series' `censor`): The censoring column (0 is the event, any other value a censoring).
  - `conf_level` (number) = 0.95 (the series' `conf_level`): The level of the hazard ratios' confidence intervals (0.95 is 95%); the column's heading and the axis title say it.
  - `formats` (map<string,number|string>) = (the default, whole, on the next line): The decimals (or the format) of each statistic. A report's names go over the series' formats; `!unset` removes one.
    {N: 0, mean: 2, sd: 3, median: 1, min: 0, max: 0, p: "xx.x%", AGE:mean: 1, AGE:sd: 2} (the series' `formats`)
  - `subgroup_labels` (map<column,string>) = ~: The heading of each subgroup, by its variable (one of subgroup_vars); empty for the common ADaM variables' labels (SEX, AGEGR1, RACE ...), else the variable's name.
  - `overall_label` (text) = All subjects: The name of the overall row (Overall, All patients ...).
  - `heading` (text) = ~: The heading of the column of the rows' names (Subgroup); none - no heading.
  - `favours` (text, several) = ~: Two labels under the axis, left and right of 1 (exactly two); empty for none.
  - `x_label` (text) = ~: The title of the hazard ratio axis; none - Hazard Ratio (95% CI), the level of conf_level.
  - `x_breaks` (number, several) = ~: The ticks of the hazard ratio axis; empty for ggplot2's.
  - `x_min` (number) = ~: Where the hazard ratio axis starts (0.1). None - the mirror of x_max about 1, or the data's range when neither is given. Only what is shown: an interval beyond the axis has an arrow at its end, and its text does not change.
  - `x_max` (number) = ~: Where the hazard ratio axis ends (10). None - the mirror of x_min about 1, or the data's range when neither is given. Only what is shown: an interval beyond the axis has an arrow at its end, and its text does not change.
  - `size_by_n` (flag) = false: A point's size by its subjects (N).
  - `bold_headings` (flag) = false: The subgroups' headings in bold.
  - `n_text` (flag) = true: Whether the column of the rows' subjects (N) is shown (false, for one, when n_by_arm has each arm's).
  - `n_by_arm` (text, several) = ~: The arms whose events / subjects are shown, a column each after N; empty for none.
  - `hr_header` (text) = ~: The heading of the hazard ratio column; none - HR (95% CI), the level of conf_level.
  - `hr_cell` (text) = "{estimate:.2f} ({conf.low:.2f}, {conf.high:.2f})": How a hazard ratio and its interval are written, of estimate, conf.low and conf.high with their decimals, as a table's cell.
  - `min_events` (integer) = ~: The smallest number of events, of the two arms together, for which a row's hazard ratio is shown; a row with fewer is NC, with its N. None - every row that can be estimated (NE for one that cannot).
  - `axis_title_width` (number) = study: figure_style.axis_title_width, else 50: The number of characters after which an axis title wraps onto a new line (the study's figure style, else 50); `!unset` for no wrap.
- `tflspec_v1/f_km`: KM curves (figure, series tflspec_v1)
  - `from` (text) = ADTTE: The dataset of the times to event (the data row adtte_sub's from). Default ADTTE.
  - `subject_from` (text) = ADSL: The dataset of the subjects (the data row adsl_sub's from), one row a subject. Default ADSL.
  - `param`* (text) = ~: The parameter (PARAMCD) whose time to event is drawn; no default, give the endpoint (OS, PFS ...). A where on the report's own adtte_sub row replaces it.
  - `by`* (text) = ~: The group variable; one curve a group (ADSL's, added to adtte_sub).
  - `population` [target]* (text) = ~: The analysis set whose subjects' records the figure draws (data.yml's populations); no default, give the one the figure is of.
  - `time_unit` (choice: days | weeks | months | years) = months (the series' `time_unit`): The unit the analysis and the axis use; the time is converted from its unit, AVALU, to it (tte_time()).
  - `where` [target] (r) = ~: A condition on the records adtte_sub keeps besides the parameter (an evaluator, a flag ...), as R; none - every record of the parameter.
  - `subject_where` (r) = ~: A condition on the subjects adsl_sub keeps besides the analysis set, as R (AGE >= 65); none - every subject of the set.
  - `time` (text) = AVAL (the series' `time`): The time variable.
  - `censor` (text) = CNSR (the series' `censor`): The censoring variable (0 is the event, any other value a censoring).
  - `conf_level` (number) = 0.95 (the series' `conf_level`): The level of the confidence interval of the curves (0.95 is 95%).
  - `conf_type` (choice: log | log-log | plain | logit | arcsin) = log-log (the series' `conf_type`): The interval's transformation (survfit2(conf.type = )); the series' conf_type by default (log-log, SAS PROC LIFETEST's default, which differs from survfit's own default, log).
  - `y_type` (choice: survival | risk) = survival: The y axis, survival S(t) or the cumulative 1 - S(t) (ggsurvfit's type).
  - `colours` (map<string,colour>) = ~: The colour of each group, by its name. None - the study's palette (scale_colour_tfl) in the group order.
  - `linetypes` (map<string,string>) = ~: The line type of each group, by its name. None - the curves are all solid.
  - `censor_mark` (flag) = true: Whether the censored times are marked on the curves.
  - `median_line` (flag) = false: Whether a dashed line at 50% is drawn (down to each group's median).
  - `conf_band` (choice: none | pointwise) = none: The confidence band of the curves, none or the pointwise one.
  - `x_breaks` (number, several) = ~: The breaks of the time axis (and the times of the number at risk); none for ggplot2's.
  - `x_max` (number) = ~: Where the time axis ends, in the time unit (it starts at 0); none - ggplot2's. Only what is shown: the estimates and the numbers at risk do not change.
  - `y_min` (number) = 0: Where the y axis starts (0 to 1). Only what is shown: the estimates do not change.
  - `y_max` (number) = 1: Where the y axis ends (0 to 1), for a small cumulative risk (0.3). Only what is shown: the estimates do not change.
  - `y_breaks` (number, several) = ~: The breaks of the y axis (0 to 1); none - the figure style's step (its km row y_by, 0.2).
  - `y_percent` (flag) = false: Whether the y axis's breaks are shown in % (80% for 0.8).
  - `x_label` (text) = ~: The x axis title. None - Time (<unit>) of the time unit.
  - `y_label` (text) = ~: The y axis title. None - from y_type (Survival Probability, Cumulative Probability).
  - `axis_title_width` (number) = study: figure_style.axis_title_width, else 50: The number of characters after which an axis title wraps onto a new line (the study's figure style, else 50); `!unset` for no wrap.
  - `legend_position` (choice: bottom | right | top | inside | none) = bottom: Where the legend goes; none for no legend.
  - `legend_inside` (choice: top_right | top_left | bottom_right | bottom_left) = top_right: The corner of the plot the legend takes when its position is inside.
  - `legend_title` (text) = ~: The legend title. None - no title.
  - `legend_n` (flag) = false: Whether each group's name in the legend has its number of subjects, Drug X (N=20): the analysis set's, from the report's ARD.
  - `risktable` (flag) = true: The number of subjects at risk under the curves.
  - `risktable_stats` (choice, several) = n.risk: The rows of the number at risk table (ggsurvfit's statistics).
  - `risktable_labels` (map<enum[n.risk|cum.event|cum.censor|n.event|n.censor],string>) = {n.risk: Number of Patients at Risk} (the series' `risktable_labels`): The heading of each row of the number at risk table.
  - `summary_stats` (choice, several) = []: The statistics of the summary table inside the panel, in this order: per group (n, events, median, median_ci) a column each, the comparison (hr, hr_ci of each group against ref_group; pvalue, the log-rank test's) rows under the groups. Leave it out (the default) for no table, and no analysis for it.
  - `ref_group` (text) = ~: The group the summary's hazard ratios are against; none - the first level of by that has subjects. The order of the groups in the legend does not change.
  - `strata` (text, several) = ~: The variables of adtte_sub that stratify the summary's comparisons: the hazard ratios of a stratified Cox model, the p-value of a stratified log-rank test; none - not stratified. The curves and the numbers at risk do not change.
  - `formats` (map<enum[median|median_ci|hr|hr_ci|pvalue],integer>) = {median: 1, median_ci: 1, hr: 2, hr_ci: 2, pvalue: 4}: The decimals of the summary table's statistics; one left out keeps its default. A p-value below the last decimal is shown as <0.0001 (4 decimals).
  - `summary_position` (choice: top_right | top_left | bottom_right | bottom_left) = bottom_left: The corner of the panel the summary table takes.
  - `summary_labels` (map<enum[n|events|median|median_ci|hr|hr_ci|pvalue],string>) = (the default, whole, on the next line): The heading of each statistic of the summary table. The default headings of median_ci and hr_ci are made from conf_level (e.g. Median (90% CI)); a heading given wins.
    {n: "N", events: Events, median: Median, hr: HR, pvalue: p-value} (the series' `summary_labels`)
- `tflspec_v1/f_trend`: Estimate with limits over x (figure, series tflspec_v1)
  - `population` [target]* (text) = ~: The analysis set adsl_sub keeps (data.yml's populations); no default -- labs and vital signs are the safety set's, an efficacy value the efficacy set's.
  - `where` [target] (r) = ~: A condition on the records rec_sub keeps besides the parameter, as R (ANL01FL == "Y"); none - every record of the parameter.
  - `subject_where` (r) = ~: A condition on the subjects adsl_sub keeps besides the analysis set, as R (AGE >= 65); none - every subject of the set.
  - `from`* (text) = ~: The BDS dataset of the records (the data row rec_sub's from), e.g. ADLB, ADVS, ADEG or ADPC; no default.
  - `subject_from` (text) = ADSL: The dataset of the subjects (the data row adsl_sub's from), one row a subject. Default ADSL.
  - `param`* (text) = ~: The parameter drawn (its code, a value of param_var); no default (the study's, tflplanner proposes it from the data).
  - `by`* (text) = ~: The group variable; a line a group (ADSL's, added to rec_sub).
  - `value`* (text) = ~: The variable whose estimate is drawn (AVAL, CHG, PCHG ...); the records with a value are summarised.
  - `x` (text) = AVISIT: The x axis variable (the visit, a time ...), in the order of its code list.
  - `param_var` (text) = PARAMCD: The parameter variable; the analysis's id is the parameter.
  - `estimate` (text) = mean: The statistic of the ARD drawn as the point (mean, median, geo_mean, or an estimate of another analysis).
  - `lower` (text) = mean_lcl: The statistic of the ARD drawn as the lower limit (mean_lcl, geo_lcl, conf.low ...).
  - `upper` (text) = mean_ucl: The statistic of the ARD drawn as the upper limit (mean_ucl, geo_ucl, conf.high ...).
  - `conf_level` (number) = 0.95 (the series' `conf_level`): The level of the mean's and the geometric mean's confidence limits (mean_lcl, mean_ucl, geo_lcl, geo_ucl; 0.95 is 95%), in the ARD and the y axis title.
  - `formats` (map<string,number|string>) = (the default, whole, on the next line): The decimals (or the format) of each statistic of the ARD (the figure draws the values, not their text). A report's names go over the series' formats; `!unset` removes one.
    {N: 0, mean: 2, sd: 3, median: 1, min: 0, max: 0, p: "xx.x%", AGE:mean: 1, AGE:sd: 2} (the series' `formats`)
  - `x_type` (choice: discrete | continuous) = discrete: discrete: x's values evenly spaced, in their order (visits); continuous: x as numbers on a scale (a time).
  - `log_y` (flag) = false: The y axis on a log scale (a PK concentration).
  - `y_min` (number) = ~: Where the y axis starts; none - ggplot2's. Only what is shown: the ARD's values do not change.
  - `y_max` (number) = ~: Where the y axis ends; none - ggplot2's. Only what is shown: the ARD's values do not change.
  - `y_breaks` (number, several) = ~: The breaks of the y axis; none - ggplot2's.
  - `x_breaks` (number, several) = ~: The breaks of the x axis (the sampling times), for x_type continuous; none - ggplot2's. A discrete x has a break at each value.
  - `x_angle` (choice: 0 | 45 | 90) = 0: The angle of the x axis's texts in degrees, for long visit names: 0 (level), 45 or 90.
  - `ref_y` (number, several) = ~: The y values of the horizontal reference lines (0 for a change, the limits of normal); none - no line. Their look is the figure style's (ref_line_colour, ref_linetype, ref_line_width).
  - `interval` (choice: errorbar | ribbon | none) = errorbar: How lower and upper are drawn: errorbar, ribbon (a band, for many times), or none (the estimates alone).
  - `dodge` (number) = 0.2: How far apart the groups' points at an x are drawn (0 for none), in x's units.
  - `colours` (map<string,colour>) = ~: The colour of each group, by its name. None - the study's palette (scale_colour_tfl) in the group order.
  - `shapes` (map<string,string>) = ~: The shape of each group's points, by its name (triangle, square; ggplot2's shape names), so that the groups are told apart in black and white. None - one shape.
  - `linetypes` (map<string,string>) = ~: The line type of each group, by its name. None - the lines are all solid.
  - `x_label` (text) = ~: The x axis title. None - x's label in the study's code lists (the list variable), else its name.
  - `y_label` (text) = ~: The y axis title. None - Mean (95% CI), of conf_level, for the default statistics, else the estimate's name.
  - `axis_title_width` (number) = study: figure_style.axis_title_width, else 50: The number of characters after which an axis title wraps onto a new line (the study's figure style, else 50); `!unset` for no wrap.
  - `legend_position` (choice: bottom | right | top | none) = bottom: Where the legend goes; none for no legend.
  - `legend_title` (text) = "": The legend title; empty for none.
  - `legend_n` (flag) = false: Whether each group's name in the legend has its number of subjects, Drug X (N=20): the analysis set's, from the report's ARD.
  - `n_table` (flag) = true: A table of the N (the records with a value) of each group at each x, under the x axis.
  - `n_title` (text) = "n": The title of the N table.
  - `n_height` (number) = 0.2: The height of the N table, as a share of the figure's.
