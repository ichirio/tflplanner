# ============================================================================
#  Program    : programs/tfl/14.1.1.R
#  Output     : 14.1.1 (table) -> output/tfl/14.1.1.rtf
#  Description: Demographic and Baseline Characteristics
#  Generated  : tflplanner 0.0.2.9286.4, 2026-12-25
#  Checksum   : e3c97bb1ac57a94ffdd8e0e9f8b717d7
#  The data part makes `ard`; the report part is written from spec/.
# ============================================================================

stopifnot("run it from the study folder" = file.exists("study.yml"))
# this run of the program: the study's setup runs once in it
options(tflplanner.run = basename(tempfile("run")))
# the study's setup: its packages, data, helpers and rounding, the reports' page
source("programs/study_setup.R")

report_id <- "14.1.1"

# ---- data: this report's ARD -----------------------------------------------
# this report's rows of the study ARD (made by programs/ard/14.1.1.R)
ard <- readRDS(file.path(path_ard, "report/14.1.1.rds")) |>
  filter(output_id == report_id) |>
  select(-c(output_id, population_id))
if (!nrow(ard)) {
  stop("The study ARD has no rows for ", report_id, ": run programs/ard/14.1.1.R first.")
}

# ---- report ----------------------------------------------------------------
# the table, as spec/outputs/14.1.1.yml defines it
# BIGN: the column headings' N, apart from the table's rows
bign <- bign_values(ard, total = "Total")
ard <- bign_drop(ard)

# the code lists: each code in its order (its label, when it has one)
cl_trt01a <- c("Placebo", "Drug A 10 mg", "Drug A 20 mg")

plan <- ard |>
  normalize_ard() |>
  table_plan(cols = "TRT01A", rows = c(group = "variable")) |>
  plan_cells(
    categorical = list(n == 0 ~ "0", p > 0 & p < 5e-04 ~ "{n} (<0.1%)", "{n} ({p:.1f%}%)"),
    continuous = list(
      n = "{N}",
      "Mean (SD)" = list(N < 3 ~ "{mean} (-)", "{mean} ({sd})"),
      Median = "{median}",
      "Min, Max" = "{min}, {max}"
    ),
    na = "-"
  ) |>
  plan_total(label = "Total", position = "last") |>
  plan_empty(
    text = "No observations meet the reporting criteria.",
    when = records_none(ard),
    position = "replace"
  ) |>
  plan_levels(
    variable = c("AGE", "AGEGR1", "BMIBL", "SEX", "RACE", "ETHNIC", "ECOGBL"),
    TRT01A = cl_trt01a
  ) |>
  plan_labels(
    variable = c(
      AGE = "Age (years)",
      AGEGR1 = "Age group, n (%)",
      BMIBL = "Body mass index (kg/m2)",
      SEX = "Sex, n (%)",
      RACE = "Race, n (%)",
      ETHNIC = "Ethnicity, n (%)",
      ECOGBL = "Baseline ECOG performance status, n (%)"
    ),
    AGEGR1 = c("<65" = "<65", ">=65" = ">=65"),
    SEX = c(M = "Male", F = "Female"),
    RACE = c(
      ASIAN = "Asian",
      "BLACK OR AFRICAN AMERICAN" = "Black or African American",
      WHITE = "White",
      OTHER = "Other"
    ),
    ETHNIC = c(
      "HISPANIC OR LATINO" = "Hispanic or Latino",
      "NOT HISPANIC OR LATINO" = "Not Hispanic or Latino",
      "NOT REPORTED" = "Not reported"
    ),
    ECOGBL = c("0" = "0", "1" = "1", "2" = "2")
  ) |>
  plan_col_header(
    tribble(
      ~line, ~cols,       ~span,  ~text,
      "1",   "row_label", NA,     NA,
      "1",   ".values",   "each", "{col}",
      "2",   "row_label", NA,     "Characteristic",
      "2",   ".values",   "each", "(N={n})"
    ),
    values = bign
  ) |>
  plan_stub(name = "row_label", heading = "", before = TRUE) |>
  plan_blanks(
    where = "between_groups",
    first = TRUE,
    last = TRUE,
    counted = TRUE
  ) |>
  plan_paginate_rows(max_rows = 26, split = "group_safe") |>
  plan_columns(widths = c(row_label = 3, .values = 1)) |>
  plan_style(align_count_pct = TRUE)

# the report, as spec/outputs/14.1.1.yml defines it
doc <- rtf_document(
  page = list(
    paper_size = "letter",
    orientation = "landscape",
    margin_top_in = 0.75,
    margin_bottom_in = 0.75,
    margin_left_in = 0.75,
    margin_right_in = 0.75
  ),
  style = rtf_style(font = "Courier New"),
  program_fallback = file.path(path_programs_tfl, report_id),
  tokens = list(
    OUTPUT_SECTION = "14.1",
    COMPANY = "Sample Pharma",
    STATUS = "DRAFT",
    OUTPUT_LABEL = "Table 14.1.1",
    OUTPUT_TITLE = "Demographic and Baseline Characteristics",
    OUTPUT_POPULATION = "Safety Population"
  ),
  file = "output/tfl/14.1.1.rtf"
) |>
  rtf_section(
    header = header_page_standard,
    footer = rtf_footer(
      list(
        c(l = "Percentages are based on the number of subjects in the population in each column (N)."),
        c(l = "SD = Standard deviation. ECOG = Eastern Cooperative Oncology Group."),
        c(l = "{PROGRAM_FULL}       Generated on: {DATETIME}")
      )
    )
  ) |>
  rtf_tables(plan, auto_section = TRUE)
generate_rtfreport(doc, file.path(path_tfl, paste0(report_id, ".rtf")), overwrite = TRUE)
record_report(report_id)

# the end of this run
options(tflplanner.run = NULL)
