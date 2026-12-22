# The company's part SPEC files a series holds beside its series.yml go
# into the study with the series, and an open study's reports read its copy
# (canon 2026-12-09; tflplanner spec 1-2-3, 1-2-9, 1-2-9-1, 1-2-9-2, 7-6-6-2).
# Fictional names and data only.

# a source series `<root>/src/acme_v1` with one template and, with `parts`,
# every part file (tflspec_v1's, canon 12-12), its ARD methods file's
# `continuous` row labelled "Acme summary"
sp_source <- function(root, parts = TRUE) {
  src <- file.path(root, "src")
  dir.create(file.path(src, "acme_v1", "templates"), recursive = TRUE)
  writeLines(c("name: acme_v1", "label: Acme templates"), file.path(src, "acme_v1", "series.yml"))
  writeLines(c("template: demog", "label: Acme demog", "params: {}"),
             file.path(src, "acme_v1", "templates", "demog.yml"))
  if (parts) {
    m <- tflspec::tfl_ard_methods()
    m$label[m$method == "continuous"] <- "Acme summary"
    tflspec::tfl_write_ard_methods(m, file.path(src, "acme_v1", "ard_methods.yml"))
    core <- tflspec::tfl_series_dir("tflspec_v1")
    file.copy(file.path(core, c("options.yml", "ard_statistics.yml", "code_templates.yml", "setup_code.yml")),
              file.path(src, "acme_v1"))
    standards_template(file.path(src, "acme_v1", "company_standards.xlsx"))
  }
  src
}

sp_study <- function(root) {
  st <- file.path(root, "STUDY-P")
  dir.create(file.path(st, "spec"), recursive = TRUE)
  writeLines(c("spec_version: 3", "study_id: STUDY-P"), file.path(st, "study.yml"))
  st
}

test_that("a series' part files are copied into the study with it and recorded", {
  root <- tempfile("sp")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  src <- sp_source(root)
  st <- sp_study(root)
  r <- tfl_copy_templates(st, series = "acme_v1", dir = src)
  expect_true("ard_methods.yml" %in% r$template)
  copy <- file.path(st, "spec", "series", "acme_v1", "ard_methods.yml")
  expect_true(file.exists(copy))
  rec <- yaml::read_yaml(file.path(st, "spec", "series", "acme_v1", "copied.yml"))
  expect_identical(rec[["ard_methods.yml"]]$md5, unname(as.character(tools::md5sum(copy))))
  s <- tfl_template_status(st, dir = src)
  expect_identical(s$status[s$template %in% "ard_methods.yml"], "same")
})

test_that("an open study reads its copy's part files, not the company standards", {
  local_code_context()
  root <- tempfile("sp")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- sp_study(root)
  tfl_copy_templates(st, series = "acme_v1", dir = sp_source(root))
  label <- function() {
    m <- .std_ard_methods()
    m$label[m$method == "continuous"]
  }
  expect_false(identical(label(), "Acme summary"))
  .use_study(st)
  expect_identical(label(), "Acme summary")
  expect_identical(.report_standards()$ard_methods, .std_ard_methods())
  copy <- file.path(st, "spec", "series", "acme_v1", "company_standards.xlsx")
  expect_identical(.report_standards()$settings, read_standards(copy)$settings)
  .use_study(NULL)
  expect_false(identical(label(), "Acme summary"))
})

test_that("SR0422 an open study whose series has no part files: an error naming the file, no fallback", {
  local_code_context()
  root <- tempfile("sp")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- sp_study(root)
  tfl_copy_templates(st, series = "acme_v1", dir = sp_source(root, parts = FALSE))
  .use_study(st)
  expect_error(.std_ard_statistics(), "has no ARD statistics: no ard_statistics.yml",
               class = "tflspec_part_missing")
  expect_error(.report_standards(), class = "tflspec_part_missing")
  # (the settings, tflplanner's own workbook, are not a part SPEC file)
  expect_identical(.study_part("settings"), .builtin_standards()$settings)
})

test_that("1-2-9, 1-2-9-2: the preview's code templates and a new listing's settings are the open study's copy's", {
  local_code_context()
  root <- tempfile("sp")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- sp_study(root)
  tfl_copy_templates(st, series = "acme_v1", dir = sp_source(root))
  copy <- file.path(st, "spec", "series", "acme_v1")
  f <- file.path(copy, "code_templates.yml")
  y <- tflspec::tfl_read_code_templates(f)
  y$code[y$name == "table_process"] <- "data <- normalize_ard(ard)  # Acme's copy"
  tflspec::tfl_write_code_templates(y, f)
  b <- read_standards(file.path(copy, "company_standards.xlsx"))
  b$settings$value[b$settings$key == "listing_max_rows"] <- "25"
  writexl::write_xlsx(b, file.path(copy, "company_standards.xlsx"))
  home <- code_templates("table_process")
  expect_no_match(home, "Acme's copy", fixed = TRUE)
  expect_identical(.study_setting("listing_max_rows", "none"), "none")
  .use_study(st)
  expect_match(code_templates("table_process"), "Acme's copy", fixed = TRUE)
  expect_identical(.study_setting("listing_max_rows", "none"), "25")
  expect_identical(.study_setting("listing_type", "none"), "multiline")
  .use_study(NULL)
  expect_identical(code_templates("table_process"), home)
})
