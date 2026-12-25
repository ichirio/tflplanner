# ============================================================================
#  Program    : programs/ard/14.1.1.R
#  Output     : 14.1.1 -> output/ard/report/14.1.1.rds
#  Analyses   : BIGN (Subjects per group), AGE (Continuous), BMIBL
#               (Continuous), AGEGR1 (Categorical), SEX (Categorical), RACE
#               (Categorical), ETHNIC (Categorical), ECOGBL (Categorical)
#  Generated  : tflplanner 0.0.2.9286.4, 2026-12-25
#  Checksum   : 12102f1ef9b4d5c6839f2221cb752701
# ============================================================================

stopifnot("run it from the study folder" = file.exists("study.yml"))
# this run of the program: the study's setup runs once in it
options(tflplanner.run = basename(tempfile("run")))
source("programs/study_setup.R")

report_id <- "14.1.1"

# ---- code lists: each value in its order, as it is in the ARD ----
# (a value a list does not have stops the program: add it to the list)
cl_agegr1 <- c("<65", ">=65")
cl_sex <- c("M", "F")
cl_race <- c("ASIAN", "BLACK OR AFRICAN AMERICAN", "WHITE", "OTHER")
cl_ethnic <- c("HISPANIC OR LATINO", "NOT HISPANIC OR LATINO", "NOT REPORTED")
cl_ecogbl <- c("0", "1", "2")

# ---- data ----
adsl <- order_levels(adsl)

# adsl_sub: the subjects. population SAF (Safety Population)
adsl_sub <- adsl |>
  filter(SAFFL == "Y") |>
  set_levels(
    AGEGR1 = cl_agegr1,
    SEX = cl_sex,
    RACE = cl_race,
    ETHNIC = cl_ethnic,
    ECOGBL = cl_ecogbl
  )

# ---- analyses ----
# BIGN: Subjects per group
.ard_bign <- adsl_sub |>
  mutate(across(where(is.character), ~ na_if(.x, ""))) |>
  ard_or_none(ard_tabulate, variables = TRT01A) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L,
        `AGE:median` = 1L,
        `AGE:min` = 0L,
        `AGE:max` = 0L,
        `BMIBL:mean` = 1L,
        `BMIBL:sd` = 2L,
        `BMIBL:median` = 1L,
        `BMIBL:min` = 1L,
        `BMIBL:max` = 1L
      )
    )
  ) |>
  tag_ard(report_id, "BIGN", population = "SAF")

# AGE: Continuous
# (and the Total column: the same call without `by`)
.ard_age <- bind_rows(
  adsl_sub |>
    ard_or_none(
      ard_summary,
      by = TRT01A,
      variables = AGE,
      statistic = ~ continuous_summary_fns(
        c("N", "mean", "sd", "median", "min", "max")
      )
    ),
  adsl_sub |>
    filter(!is.na(TRT01A), !TRT01A %in% "") |>
    ard_or_none(
      ard_summary,
      variables = AGE,
      statistic = ~ continuous_summary_fns(
        c("N", "mean", "sd", "median", "min", "max")
      )
    )
) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L,
        `AGE:median` = 1L,
        `AGE:min` = 0L,
        `AGE:max` = 0L,
        `BMIBL:mean` = 1L,
        `BMIBL:sd` = 2L,
        `BMIBL:median` = 1L,
        `BMIBL:min` = 1L,
        `BMIBL:max` = 1L
      )
    )
  ) |>
  tag_ard(report_id, "AGE", population = "SAF")

# BMIBL: Continuous
# (and the Total column: the same call without `by`)
.ard_bmibl <- bind_rows(
  adsl_sub |>
    ard_or_none(
      ard_summary,
      by = TRT01A,
      variables = BMIBL,
      statistic = ~ continuous_summary_fns(
        c("N", "mean", "sd", "median", "min", "max")
      )
    ),
  adsl_sub |>
    filter(!is.na(TRT01A), !TRT01A %in% "") |>
    ard_or_none(
      ard_summary,
      variables = BMIBL,
      statistic = ~ continuous_summary_fns(
        c("N", "mean", "sd", "median", "min", "max")
      )
    )
) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L,
        `AGE:median` = 1L,
        `AGE:min` = 0L,
        `AGE:max` = 0L,
        `BMIBL:mean` = 1L,
        `BMIBL:sd` = 2L,
        `BMIBL:median` = 1L,
        `BMIBL:min` = 1L,
        `BMIBL:max` = 1L
      )
    )
  ) |>
  tag_ard(report_id, "BMIBL", population = "SAF")

# AGEGR1: Categorical
# (and the Total column: the same call without `by`)
.ard_agegr1 <- bind_rows(
  adsl_sub |>
    mutate(across(where(is.character), ~ na_if(.x, ""))) |>
    ard_or_none(
      ard_tabulate,
      by = TRT01A,
      variables = AGEGR1,
      denominator = adsl_sub,
      statistic = ~ c("n", "N", "p")
    ),
  adsl_sub |>
    filter(!is.na(TRT01A), !TRT01A %in% "") |>
    mutate(across(where(is.character), ~ na_if(.x, ""))) |>
    ard_or_none(
      ard_tabulate,
      variables = AGEGR1,
      denominator = filter(adsl_sub, !is.na(TRT01A), !TRT01A %in% ""),
      statistic = ~ c("n", "N", "p")
    )
) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L,
        `AGE:median` = 1L,
        `AGE:min` = 0L,
        `AGE:max` = 0L,
        `BMIBL:mean` = 1L,
        `BMIBL:sd` = 2L,
        `BMIBL:median` = 1L,
        `BMIBL:min` = 1L,
        `BMIBL:max` = 1L
      )
    )
  ) |>
  tag_ard(report_id, "AGEGR1", population = "SAF")

# SEX: Categorical
# (and the Total column: the same call without `by`)
.ard_sex <- bind_rows(
  adsl_sub |>
    mutate(across(where(is.character), ~ na_if(.x, ""))) |>
    ard_or_none(
      ard_tabulate,
      by = TRT01A,
      variables = SEX,
      denominator = adsl_sub,
      statistic = ~ c("n", "N", "p")
    ),
  adsl_sub |>
    filter(!is.na(TRT01A), !TRT01A %in% "") |>
    mutate(across(where(is.character), ~ na_if(.x, ""))) |>
    ard_or_none(
      ard_tabulate,
      variables = SEX,
      denominator = filter(adsl_sub, !is.na(TRT01A), !TRT01A %in% ""),
      statistic = ~ c("n", "N", "p")
    )
) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L,
        `AGE:median` = 1L,
        `AGE:min` = 0L,
        `AGE:max` = 0L,
        `BMIBL:mean` = 1L,
        `BMIBL:sd` = 2L,
        `BMIBL:median` = 1L,
        `BMIBL:min` = 1L,
        `BMIBL:max` = 1L
      )
    )
  ) |>
  tag_ard(report_id, "SEX", population = "SAF")

# RACE: Categorical
# (and the Total column: the same call without `by`)
.ard_race <- bind_rows(
  adsl_sub |>
    mutate(across(where(is.character), ~ na_if(.x, ""))) |>
    ard_or_none(
      ard_tabulate,
      by = TRT01A,
      variables = RACE,
      denominator = adsl_sub,
      statistic = ~ c("n", "N", "p")
    ),
  adsl_sub |>
    filter(!is.na(TRT01A), !TRT01A %in% "") |>
    mutate(across(where(is.character), ~ na_if(.x, ""))) |>
    ard_or_none(
      ard_tabulate,
      variables = RACE,
      denominator = filter(adsl_sub, !is.na(TRT01A), !TRT01A %in% ""),
      statistic = ~ c("n", "N", "p")
    )
) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L,
        `AGE:median` = 1L,
        `AGE:min` = 0L,
        `AGE:max` = 0L,
        `BMIBL:mean` = 1L,
        `BMIBL:sd` = 2L,
        `BMIBL:median` = 1L,
        `BMIBL:min` = 1L,
        `BMIBL:max` = 1L
      )
    )
  ) |>
  tag_ard(report_id, "RACE", population = "SAF")

# ETHNIC: Categorical
# (and the Total column: the same call without `by`)
.ard_ethnic <- bind_rows(
  adsl_sub |>
    mutate(across(where(is.character), ~ na_if(.x, ""))) |>
    ard_or_none(
      ard_tabulate,
      by = TRT01A,
      variables = ETHNIC,
      denominator = adsl_sub,
      statistic = ~ c("n", "N", "p")
    ),
  adsl_sub |>
    filter(!is.na(TRT01A), !TRT01A %in% "") |>
    mutate(across(where(is.character), ~ na_if(.x, ""))) |>
    ard_or_none(
      ard_tabulate,
      variables = ETHNIC,
      denominator = filter(adsl_sub, !is.na(TRT01A), !TRT01A %in% ""),
      statistic = ~ c("n", "N", "p")
    )
) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L,
        `AGE:median` = 1L,
        `AGE:min` = 0L,
        `AGE:max` = 0L,
        `BMIBL:mean` = 1L,
        `BMIBL:sd` = 2L,
        `BMIBL:median` = 1L,
        `BMIBL:min` = 1L,
        `BMIBL:max` = 1L
      )
    )
  ) |>
  tag_ard(report_id, "ETHNIC", population = "SAF")

# ECOGBL: Categorical
# (and the Total column: the same call without `by`)
.ard_ecogbl <- bind_rows(
  adsl_sub |>
    mutate(across(where(is.character), ~ na_if(.x, ""))) |>
    ard_or_none(
      ard_tabulate,
      by = TRT01A,
      variables = ECOGBL,
      denominator = adsl_sub,
      statistic = ~ c("n", "N", "p")
    ),
  adsl_sub |>
    filter(!is.na(TRT01A), !TRT01A %in% "") |>
    mutate(across(where(is.character), ~ na_if(.x, ""))) |>
    ard_or_none(
      ard_tabulate,
      variables = ECOGBL,
      denominator = filter(adsl_sub, !is.na(TRT01A), !TRT01A %in% ""),
      statistic = ~ c("n", "N", "p")
    )
) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L,
        `AGE:median` = 1L,
        `AGE:min` = 0L,
        `AGE:max` = 0L,
        `BMIBL:mean` = 1L,
        `BMIBL:sd` = 2L,
        `BMIBL:median` = 1L,
        `BMIBL:min` = 1L,
        `BMIBL:max` = 1L
      )
    )
  ) |>
  tag_ard(report_id, "ECOGBL", population = "SAF")

ard <- bind_items(
  .ard_bign,
  .ard_age,
  .ard_bmibl,
  .ard_agegr1,
  .ard_sex,
  .ard_race,
  .ard_ethnic,
  .ard_ecogbl
)
# the report's ARD into its own file, with the fingerprint of its
# definition (tfl_ard_spec_hash())
save_ard(ard, report_id, definition = "866a641a5337bc275ce3a9c3ab3b1873")

# the end of this run
options(tflplanner.run = NULL)
