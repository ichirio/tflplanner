# 7-7-2: a report edited in a copy of the definition files is written as the
# copy's file has it -- a template report stays one --, every other file of
# the study as it was.  Fictional data (SAMPLE-01).

skip_on_cran()

# the sample study with a template table, a template figure (F-14-2-3) and a
# report of cards (T-14-1-2), each with a comment of its own
ikf_study <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  s$planner <- .spec_set_output(s$planner, "T-14-1-3", tflspec::tfl_output("T-14-1-3", "table",
    label = "Demographics", template = list(name = "tflspec_v1/t_dm_baseline",
      args = list(population = "SAF", by = "TRT01A", continuous = "AGE", categorical = c("SEX", "RACE")))))
  s <- suppressMessages(save_study(s))
  for (f in ikf_files(s$path)) {
    writeLines(c("# checked by the statistician", "", readLines(f, encoding = "UTF-8")), f)
  }
  # (the company's word, which no sheet holds)
  cat("tokens:\n  COMPANY: Acme Pharma\n", file = file.path(s$path, "spec", "options.yml"), append = TRUE)
  suppressMessages(save_study(suppressMessages(open_study(s$meta$study_id))))
}
ikf_files <- function(root) {
  ids <- c("T-14-1-2", "T-14-1-3", "F-14-2-3", "F-14-2-4")
  file.path(root, "spec", c("data.yml", "defaults.yml", "options.yml", "toc.yml",
                            file.path("outputs", paste0(ids, ".yml"))))
}
ikf_read <- function(root) {
  f <- .spec_files_yaml(root)
  lapply(stats::setNames(file.path(root, f), f), readLines, encoding = "UTF-8", warn = FALSE)
}
ikf_edit <- function(root, id, from, to) {
  f <- file.path(root, "spec", "outputs", paste0(id, ".yml"))
  x <- readLines(f, encoding = "UTF-8")
  expect_true(any(grepl(from, x)), info = id)
  writeLines(sub(from, to, x), f)
}

test_that("7-7-2: an edited template table, template figure and report of cards are the copy's files", {
  s <- ikf_study()
  before <- ikf_read(s$path)
  copy <- withr_tempdir()
  suppressMessages(export_spec_files(s, copy))
  ikf_edit(copy, "T-14-1-3", "SEX", "ETHNIC")
  ikf_edit(copy, "F-14-2-3", "x_label: .*", "x_label: Time since first dose (days)")
  ikf_edit(copy, "T-14-1-2", "OUTPUT_TITLE: .*", "OUTPUT_TITLE: Disposition of Subjects")
  edited <- paste0("spec/outputs/", c("F-14-2-3", "T-14-1-2", "T-14-1-3"), ".yml")
  expect_setequal(preview_spec_import(s, copy)$parts, edited)
  out <- suppressMessages(import_spec_files(s, copy))
  after <- ikf_read(s$path)
  expect_identical(after[edited], ikf_read(copy)[edited])
  same <- setdiff(names(before), edited)
  expect_identical(after[same], before[same])
  # opened again: no change, and a save writes nothing
  o <- suppressMessages(open_study(s$meta$study_id))
  expect_identical(o$spec$status, "same")
  expect_identical(o$planner$spec$outputs[["F-14-2-3"]]$template$name, "tflspec_v1/f_km")
  suppressMessages(save_study(o))
  expect_identical(ikf_read(s$path), after)
  # one more report, then the backup put back: exactly the backup's files
  o$planner <- add_output(o$planner, "T-99-1", type = "table", description = "New")
  suppressMessages(save_study(o))
  b <- basename(out$backup)
  expect_true("spec/outputs/T-99-1.yml" %in% preview_spec_backup(s, b)$parts)
  suppressMessages(restore_spec_backup(s, b))
  expect_identical(ikf_read(s$path), before)
})

test_that("7-7-2-1: an edited code list and company word are shown, before and after, and taken in; a file left out stays", {
  s <- ikf_study()
  before <- ikf_read(s$path)
  copy <- withr_tempdir()
  suppressMessages(export_spec_files(s, copy))
  f <- file.path(copy, "spec", c("defaults.yml", "options.yml"))
  writeLines(sub("label: Black or African American", "label: Black", readLines(f[1L]), fixed = TRUE), f[1L])
  writeLines(sub("Acme Pharma", "Acme Two", readLines(f[2L]), fixed = TRUE), f[2L])
  pv <- preview_spec_import(s, copy)
  expect_identical(pv$parts, c("spec/defaults.yml", "spec/options.yml"))
  expect_identical(pv$summary, c(
    "codelists: RACE: BLACK OR AFRICAN AMERICAN: label: Black or African American \u2192 Black",
    "tokens: COMPANY: Acme Pharma \u2192 Acme Two"))
  suppressMessages(import_spec_files(s, copy, parts = "spec/defaults.yml"))
  after <- ikf_read(s$path)
  expect_identical(after[["spec/defaults.yml"]], readLines(f[1L]))
  same <- setdiff(names(before), "spec/defaults.yml")
  expect_identical(after[same], before[same])
  suppressMessages(import_spec_files(s, copy))
  expect_identical(ikf_read(s$path)[["spec/options.yml"]], readLines(f[2L]))
  o <- suppressMessages(open_study(s$meta$study_id))
  expect_identical(o$planner$spec$study$codelists$RACE[["BLACK OR AFRICAN AMERICAN"]], "Black")
  # a comment alone differs: said, not "nothing differs"
  writeLines(c("# reviewed", readLines(f[2L])), f[2L])
  expect_identical(preview_spec_import(s, copy)$summary, "comments, order or form only")
})

test_that("7-7-2: a change made in the folder and taken in partly leaves the reports' files as they are", {
  s <- ikf_study()
  before <- ikf_read(s$path)
  ikf_edit(s$path, "F-14-2-4", "OUTPUT_TITLE: .*", "OUTPUT_TITLE: Hazard Ratios")
  ikf_edit(s$path, "F-14-2-3", "x_label: .*", "x_label: Time since first dose (days)")
  edited <- ikf_read(s$path)
  o <- suppressMessages(open_study(s$meta$study_id))
  expect_identical(o$spec$status, "adopted")
  expect_setequal(o$spec$parts, c("report:F-14-2-3", "report:F-14-2-4"))
  suppressMessages(.apply_adoption(o, "report:F-14-2-4"))
  after <- ikf_read(s$path)
  expect_identical(after[["spec/outputs/F-14-2-4.yml"]], edited[["spec/outputs/F-14-2-4.yml"]])
  same <- setdiff(names(before), c("spec/outputs/F-14-2-4.yml", "study.yml"))
  expect_identical(after[same], before[same])
})
