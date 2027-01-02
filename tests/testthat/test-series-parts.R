# A study of a company's series takes nothing from tflspec_v1: every part file
# of its copy differs from the shipped one in a value that shows, and no
# program, preview, check or AI text of it has the shipped value.
# (tflspec's own: its test-study-series-parts.R)

sp_series <- function() {
  root <- .home_series_dir()
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  file.copy(tflspec::tfl_series_dir("tflspec_v1"), root, recursive = TRUE)
  d <- file.path(root, "acme_v1")
  file.rename(file.path(root, "tflspec_v1"), d)
  change <- function(file, from, to) {
    f <- file.path(d, file)
    x <- readLines(f, encoding = "UTF-8", warn = FALSE)
    stopifnot(any(grepl(from, x, fixed = TRUE)))
    writeLines(gsub(from, to, x, fixed = TRUE), f, useBytes = TRUE)
  }
  change("series.yml", "name: tflspec_v1", "name: acme_v1")
  change("series.yml", "conf_type: log-log", "conf_type: plain")
  change("series.yml", "label: Female", "label: Women")
  change("options.yml", "Sample Pharma", "Acme Pharma")
  change("code_templates.yml", "# this report's rows of the study ARD", "# Acme: the rows of the study ARD")
  change("setup_code.yml", "days_per_week <- 7", "days_per_week <- 8")
  change("templates/page_standard.yml", "font: Courier New", "font: Arial")
  m <- tflspec::tfl_read_ard_methods(file.path(d, "ard_methods.yml"))
  m$defaults <- gsub("log-log", "plain", m$defaults, fixed = TRUE)
  m$label[m$method == "continuous"] <- "Acme summary"
  tflspec::tfl_write_ard_methods(m, file.path(d, "ard_methods.yml"))
  s <- tflspec::tfl_read_ard_statistics(file.path(d, "ard_statistics.yml"))
  s$fun[s$statistic == "se"] <- "function(x) 1000"
  tflspec::tfl_write_ard_statistics(s, file.path(d, "ard_statistics.yml"))
  d
}
sp_shipped <- c("log-log", "Sample Pharma", "# this report's rows of the study ARD", "Courier New", "tflspec_v1")
sp_none <- function(x, what) {
  for (v in sp_shipped) expect_false(any(grepl(v, x, fixed = TRUE)), info = paste(what, v))
}
sp_reports <- list(
  `F-1` = c("kind: figure", "label: Kaplan-Meier", "template:", "  name: acme_v1/f_km_fn", "  population: SAF",
            "  param: TTSKIN", "  by: TRT01A"),
  `T-1` = c("kind: table", "label: Survival", "template:", "  name: acme_v1/t_survival", "  population: SAF",
            "  param: TTSKIN", "  by: TRT01A", "  rows: [median]"),
  `T-2` = c("kind: table", "label: Summary", "template:", "  name: acme_v1/t_summary", "  population: SAF",
            "  by: TRT01A", "  continuous: [AGE]", "  categorical: [SEX]", "  statistics: [N, mean, se]"))

test_that("a company's series: its programs, its checks and the AI's texts have nothing of the shipped one", {
  skip_on_cran()
  local_home()
  # (tflspec's series folder follows this home, whatever an earlier test of the
  # worker left in the option; local_home() puts the option back)
  options(tflspec.series_dir = NULL)
  .tflspec_home_options()
  sp_series()
  s <- suppressMessages(create_study("ACME-1", series = "acme_v1"))
  dir.create(file.path(s$path, "spec", "outputs"), showWarnings = FALSE)
  for (id in names(sp_reports)) {
    writeLines(c(paste("id:", id), sp_reports[[id]]), file.path(s$path, "spec", "outputs", paste0(id, ".yml")))
  }
  s <- suppressMessages(open_study("ACME-1"))
  expect_setequal(output_ids(s$planner), names(sp_reports))
  suppressMessages(save_study(s))
  f <- list.files(file.path(s$path, "programs"), "[.]R$", recursive = TRUE, full.names = TRUE)
  expect_true(length(f) >= 7L)
  for (g in f) {
    x <- readLines(g, encoding = "UTF-8")
    # (the helpers' comments give examples; fig_setup.R has 7 for a study
    # whose setup sets no days_per_week)
    if (basename(g) == "study_helpers.R") x <- x[!grepl("^ *#", x)]
    sp_none(x, basename(g))
  }
  all <- unlist(lapply(f, readLines, encoding = "UTF-8"))
  for (v in c("days_per_week <- 8", "conf.type = \"plain\"", "function(x) 1000", "Acme: the rows", "Arial")) {
    expect_true(any(grepl(v, all, fixed = TRUE)), info = v)
  }
  sp_none(review_problems(s$planner)$message, "review")
  ctx <- tfl_ai_context("table", outputs = "T-9", study_dir = s$path)
  sys <- tfl_ai_prompt("table", ctx)$system
  expect_match(sys, "Acme summary", fixed = TRUE)
})
