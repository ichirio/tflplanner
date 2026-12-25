# ============================================================================
#  Program    : programs/study_setup.R
#  What every ARD and report program of the study starts with (fig_setup.R
#  sources it too).  tflplanner writes it on every save: do not edit it.
#  The company's code is in company_setup.R and yours in study_user.R:
#  this file runs them, the company's first and yours last.
#  Its sections: common (every program), ARD (the ARD programs), page
#  (the report programs).  An ARD records the md5 of the common and ARD
#  sections, a report the whole file's.
#  Generated  : tflplanner 0.0.2.9286.4, 2026-12-25
#  Checksum   : 706b867bc5b1cc0be5fa49b575fe7a28
# ============================================================================

# This file runs once per program run: a program sets the option
# tflplanner.run when it starts (and clears it at its end), and this
# file sourced again in that run (a figure report: its program, then
# fig_setup.R) is skipped, so the company's code and yours run once and
# what yours sets stays.  Sourced without a program's run (by hand, the
# Plot Designer, a preview), it runs each time.  To run it again by hand:
# rm(.tfl_free_ran)
.tfl_free <- c(company = "programs/company_setup.R", user = "programs/study_user.R")
.tfl_free_key <- paste(getwd(), getOption("tflplanner.run", NA))
.tfl_free_run <- is.null(getOption("tflplanner.run")) ||
  !identical(get0(".tfl_free_ran", envir = environment(), inherits = FALSE),
             .tfl_free_key)
if (.tfl_free_run) {

# ==== common: what every program uses =======================================

# ---- the company's code (company_setup.R)
if (file.exists(.tfl_free[["company"]])) source(.tfl_free[["company"]], local = environment())

# ---- the study: its folders, relative to the study folder (the programs
#      run from it), and what it is (study.yml)
# the data root: an official run copies the programs into its batch folder
# and reads the data where run_paths.R says (the study's data folders);
# anywhere else it is the study folder.  company_setup.R runs before these
# lines: company code cannot use path_adam, path_sdtm or path_other.
.tfl_data_root <- if (file.exists("run_paths.R")) { source("run_paths.R"); .tfl_data_root } else "."
path_adam         <- file.path(.tfl_data_root, "data/adam")
path_sdtm         <- file.path(.tfl_data_root, "data/sdtm")
path_other        <- file.path(.tfl_data_root, "data/other")
path_spec         <- "spec"
path_programs_ard <- "programs/ard"
path_programs_tfl <- "programs/tfl"
path_ard          <- "output/ard"
path_tfl          <- "output/tfl"
path_ard_import   <- "input/ard"
path_toc_import   <- "input/toc"
path_runs         <- "runs"
path_logs_preview <- "logs/preview"
path_docs         <- "docs"

study_id          <- "DMY-003"
study_title       <- "Example Pharma DMY-001 (fictional)"
study_short_title <- NA_character_
study_compound    <- NA_character_
study_phase       <- NA_character_
study_description <- NA_character_

# ADaM levels: none

# the study's rounding (every ARD and report program)
options(rtfreporter.rounding = "r", cards.round_type = "round-to-even")

study <- list(adam_org = new.env(), adam = new.env())

# the study's code lists, by name (spec/defaults.yml codelists:, then its series')
study$codelists <- list(
  # from series tflspec_v1
  SEX = c(F = "Female", M = "Male"),
  AGEGR1 = c(`<65` = "<65 years", `>=65` = ">=65 years"),
  RACE = c(
    WHITE = "White",
    `BLACK OR AFRICAN AMERICAN` = "Black or African American",
    ASIAN = "Asian",
    `AMERICAN INDIAN OR ALASKA NATIVE` = "American Indian or Alaska Native",
    `NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER` = "Native Hawaiian or Other Pacific Islander",
    OTHER = "Other"
  ),
  ETHNIC = c(
    `HISPANIC OR LATINO` = "Hispanic or Latino",
    `NOT HISPANIC OR LATINO` = "Not Hispanic or Latino",
    `NOT REPORTED` = "Not Reported",
    UNKNOWN = "Unknown"
  )
)

# the study's ADaM metadata: each variable's code list, and the code lists
# (spec/defaults.yml adam_meta:)
study$adam_meta <- list(
  variables = tibble::tribble(~dataset, ~variable, ~codelist),
  codelists = tibble::tribble(~codelist, ~value)
)

# the study's input data, read when first used: study$adam_org (the ADaM as read,
# with the catalog's derive), study$adam (blanks as NA; adam_levels: none, so no levels)
delayedAssign(
  "adsl",
  haven::read_xpt(file.path(path_adam, "adsl.xpt")),
  assign.env = study$adam_org
)
delayedAssign("adsl", blank_as_na(study$adam_org$adsl), assign.env = study$adam)

# (the objects the ARD, listing and figure programs read: study$adam's)
delayedAssign("adsl", study$adam$adsl)

# the functions the programs call (tflplanner writes them); where this file
# runs (a program: the global environment; a preview: its own)
source("programs/study_helpers.R", local = environment())

# ---- the series' own functions (the reports' templates call them by name)
# tflspec_v1 (package tflspecv1): the study's copy of its R/
for (.tfl_f in sort(list.files(file.path(path_spec, "series", "tflspec_v1", "R"), "[.][Rr]$", full.names = TRUE))) {
  source(.tfl_f, local = environment())
}

# ==== ARD: what the ARD programs use ========================================

# each statistic's format (company standards), as cards' fmt_fun takes
# it: an integer is that many decimals, label_round(1, scale = 100) a
# proportion as a percent
fmt_default <- list(
  N = 0L,
  mean = 1L,
  sd = 2L,
  median = 1L,
  p25 = 1L,
  p75 = 1L,
  min = 0L,
  max = 0L,
  se = 2L,
  var = 2L,
  cv = 1L,
  range = 0L,
  iqr = 1L,
  sum = 0L,
  p5 = 1L,
  p10 = 1L,
  p90 = 1L,
  p95 = 1L,
  mean_lcl = 1L,
  mean_ucl = 1L,
  geo_mean = 2L,
  geo_sd = 2L,
  geo_cv = 1L,
  geo_lcl = 2L,
  geo_ucl = 2L,
  log_mean = 3L,
  log_sd = 3L,
  n = 0L,
  p = label_round(1, scale = 100),
  n_cum = 0L,
  p_cum = label_round(1, scale = 100),
  N_obs = 0L,
  N_miss = 0L,
  N_nonmiss = 0L,
  p_miss = label_round(1, scale = 100),
  p_nonmiss = label_round(1, scale = 100),
  estimate = 2L,
  conf.low = 2L,
  conf.high = 2L,
  std.error = 3L,
  estimate1 = 2L,
  estimate2 = 2L,
  statistic = 2L,
  parameter = 1L,
  p.value = fmt_pvalue,
  conf.level = 2L,
  n.risk = 0L,
  n.event = 0L
)

# the files each ARD is built with, recorded with it (save_ard(): of
# this file its common and ARD sections, setup_md5(); tflplanner compares)
options(tflspec.ard_sources = c(
  company = "programs/company_setup.R",
  setup = "programs/study_setup.R",
  user = "programs/study_user.R"))

# ==== page: what the report programs use ====================================

options(
  rtfreporter.font = "Courier New",
  rtfreporter.font_size_half_points = 18
)
options(
  rtfreporter.tokens = list(STUDY_ID = "DMY-003", STUDY_TITLE = "Example Pharma DMY-001 (fictional)")
)
header_page_small <- rtf_header(
  list(
    c(l = "{COMPANY}", r = "{STATUS}"),
    c(l = "PROTOCOL: {STUDY_ID}", r = "Page {PAGE} of {TOTAL_PAGES}"),
    c(c = ""),
    c(c = "{OUTPUT_LABEL}"),
    c(c = "{OUTPUT_TITLE}"),
    c(c = "({OUTPUT_POPULATION})")
  ),
  drop_empty_rows = TRUE
)
footer_page_small <- rtf_footer(list(c(l = "{PROGRAM_FULL}       Generated on: {DATETIME}")))
header_page_standard <- rtf_header(
  list(
    c(l = "{COMPANY}", r = "{STATUS}"),
    c(l = "PROTOCOL: {STUDY_ID}", r = "Page {PAGE} of {TOTAL_PAGES}"),
    c(c = ""),
    c(c = "{OUTPUT_LABEL}"),
    c(c = "{OUTPUT_TITLE}"),
    c(c = "({OUTPUT_POPULATION})")
  ),
  drop_empty_rows = TRUE
)
footer_page_standard <- rtf_footer(list(c(l = "{PROGRAM_FULL}       Generated on: {DATETIME}")))

# what was made, with which study setup, and -- a figure printing an
# ARD's numbers -- from which definition of that ARD (tflplanner reads it);
# `empty`: TRUE when the report has no rows (the official run notes it)
record_report <- function(output_id, ard = "", empty = NA) {
  sf <- "output/tfl/report_status.csv"
  setup <- paste0(paste(unname(tools::md5sum(Filter(file.exists, c("programs/company_setup.R", "programs/study_setup.R", "programs/study_user.R",
      sort(list.files(file.path(path_spec, "series", "tflspec_v1", "R"), "[.][Rr]$", full.names = TRUE)))))),
                 collapse = "+"), "|")
  row <- data.frame(output_id = output_id,
                    built = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                    setup = setup,
                    ard = ard,
                    empty = if (isTRUE(empty)) "TRUE" else if (isFALSE(empty)) "FALSE" else "",
                    stringsAsFactors = FALSE)
  dir.create(dirname(sf), recursive = TRUE, showWarnings = FALSE)
  st <- if (file.exists(sf)) utils::read.csv(sf, colClasses = "character")
  if (!is.null(st) && nrow(st)) {
    for (k in setdiff(names(row), names(st))) st[[k]] <- ""
    row <- rbind(st[st$output_id != output_id, names(row), drop = FALSE], row)
  }
  utils::write.csv(row, sf, row.names = FALSE)
  invisible(output_id)
}

# ---- a report of your own code: its `content` as rtfreporter takes it
# (a ggplot becomes a figure; what is not a ggplot, an rtfplot, a table_plan,
# a data frame or rtftable pages, or a list of them, stops, saying which item)
report_content <- function(x, id = NULL) {
  ok <- function(p) is.data.frame(p) ||
    inherits(p, c("rtftable", "rtfplot", "ggplot", "table_plan"))
  fig <- function(p) if (inherits(p, "ggplot")) rtfplot(p) else p
  one <- ok(x)
  items <- if (one) list(x) else if (is.list(x)) x else list(x)
  for (i in seq_along(items)) if (!ok(items[[i]])) {
    msg <- sprintf("%s`content`%s is %s: make it a ggplot, an rtfplot, a table_plan, a data frame or rtftable pages (or a list of them).",
                   if (length(id)) paste0(id, ": ") else "",
                   if (one || !is.list(x)) "" else sprintf(" (item %d)", i),
                   class(items[[i]])[1L])
    stop(structure(class = c("tfl_content_contract", "error", "condition"),
                   list(message = msg, call = NULL)))
  }
  if (one) fig(x) else lapply(items, fig)
}

# ---- a data step of your own code: it left a data frame
report_data <- function(x, what = "data") {
  if (!is.data.frame(x)) {
    stop(sprintf("The data step's code leaves `%s` as %s: make it a data frame.",
                 what, class(x)[1L]), call. = FALSE)
  }
  x
}

# ---- your code (study_user.R)
if (file.exists(.tfl_free[["user"]])) source(.tfl_free[["user"]], local = environment())
.tfl_free_ran <- .tfl_free_key
}
