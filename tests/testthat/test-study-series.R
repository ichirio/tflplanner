# A study of several template series (canon 12-04: a study has one or
# more series, none of them the main one; the last one cannot be removed;
# a report uses one series, the one its template `<series>/<template>`
# names, matched by series.yml `name:`): create_study(series = c(...)),
# add_study_series(), remove_study_series(), a report's series
# (.report_series()), and the one path that stays single -- the study's
# rows written into a copy.  The second series, acme_v1, is a copy of
# tflspec_v1 under another name, in a folder of this test only.  Fictional
# names only.

ms_home <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  home
}

# acme_v1: tflspec_v1's folder copied, its series.yml naming acme_v1;
# tflspec finds it while the option tflspec.series_dir points at its folder
ms_acme <- function(env = parent.frame()) {
  dir <- withr_tempdir(env)
  to <- file.path(dir, "acme_v1")
  dir.create(to)
  src <- tflspec::tfl_series_dir("tflspec_v1")
  file.copy(list.files(src, full.names = TRUE, all.files = TRUE, no.. = TRUE), to, recursive = TRUE)
  f <- file.path(to, "series.yml")
  y <- readLines(f, warn = FALSE, encoding = "UTF-8")
  writeLines(sub("^name:.*$", "name: acme_v1", y), f, useBytes = TRUE)
  withr::local_options(tflspec.series_dir = dir, .local_envir = env)
  .arg_defs_reset()
  withr::defer(.arg_defs_reset(), envir = env)
  invisible("acme_v1")
}

# A study folder (study.yml, spec/) holding a copy of each series named
ms_folder <- function(series, env = parent.frame()) {
  d <- withr_tempdir(env)
  writeLines(c("study_id: MS-000", "title: A fictional study"), file.path(d, "study.yml"))
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  invisible(tfl_copy_templates(d, series = series))
  d
}

# A report file naming a template
ms_report <- function(d, id, template, more = character()) {
  writeLines(c(paste0("id: ", id), "kind: table", "template:", paste0("  name: ", template), more),
               file.path(d, "spec", "outputs", paste0(id, ".yml")))
}

# What tflspec does not do yet is skipped, with its message: a study of
# several series that names no series somewhere (tflspec's
# .report_fold_series(), the study's page and setup).  Any other stop fails.
ms_or_skip <- function(expr) {
  tryCatch(expr, error = function(e) {
    if (grepl("what names no series", conditionMessage(e), fixed = TRUE)) {
      skip(paste("tflspec does not read a study of several series yet:", conditionMessage(e)))
    }
    stop(e)
  })
}

series_dir <- function(d, s) file.path(d, "spec", "series", s)

test_that("the series a study is made with: one or more names, each once (the AI's study: one)", {
  skip_on_cran()
  ms_acme()
  expect_identical(.check_series(c("acme_v1", " tflspec_v1"), several = TRUE), c("acme_v1", "tflspec_v1"))
  expect_error(.check_series(c("tflspec_v1", "tflspec_v1"), several = TRUE), "names tflspec_v1 twice")
  expect_error(.check_series(c("acme_v1", "no_such_series"), several = TRUE), "No template series no_such_series")
  expect_error(.check_series(c("acme_v1", "tflspec_v1")), "one name of")
  expect_identical(.check_series("tflspec_v1"), "tflspec_v1")
  expect_error(.check_series("acme_v1", of = "tflspec_v1", several = TRUE),
               "has its own copy of the series tflspec_v1")
})

test_that("a new study's copies: each series whole with its copied.yml; from a study, each one named", {
  skip_on_cran()
  ms_acme()
  d <- withr_tempdir()
  .study_series_copy(d, c("acme_v1", "tflspec_v1"))
  for (s in c("acme_v1", "tflspec_v1")) {
    expect_true(file.exists(file.path(series_dir(d, s), "series.yml")))
    expect_true(file.exists(file.path(series_dir(d, s), "copied.yml")))
  }
  expect_identical(names(.study_series_ymls(d)), c("acme_v1", "tflspec_v1"))
  # (from a study's own copies: the ones named, as they are)
  f <- file.path(series_dir(d, "acme_v1"), "templates", "standard.yml")
  writeLines(c(readLines(f, warn = FALSE), "# the study's note"), f)
  e <- withr_tempdir()
  .study_series_copy(e, "acme_v1", from = d)
  expect_identical(readLines(file.path(series_dir(e, "acme_v1"), "templates", "standard.yml")),
                   readLines(f))
  expect_false(dir.exists(series_dir(e, "tflspec_v1")))
})

test_that("create_study() with two series copies both; a series named twice stops before a folder", {
  skip_on_cran()
  home <- ms_home()
  ms_acme()
  expect_error(suppressMessages(create_study("MS-001", series = c("tflspec_v1", "tflspec_v1"))), "twice")
  expect_false(dir.exists(file.path(studies_root(home), "MS-001")))
  s <- ms_or_skip(suppressMessages(create_study("MS-002", series = c("acme_v1", "tflspec_v1"))))
  for (x in c("acme_v1", "tflspec_v1")) {
    expect_true(file.exists(file.path(series_dir(s$path, x), "series.yml")))
    expect_true(file.exists(file.path(series_dir(s$path, x), "copied.yml")))
  }
  expect_setequal(.planner_series(s$planner)$series, c("acme_v1", "tflspec_v1"))
})

test_that("a study with one series behaves as before", {
  skip_on_cran()
  home <- ms_home()
  s <- suppressMessages(create_study("MS-003", series = "tflspec_v1"))
  expect_identical(names(.study_series_ymls(s$path)), "tflspec_v1")
  seed <- .planner_series(s$planner)
  expect_identical(seed$series, "tflspec_v1")
  expect_true(seed$own)
  # (its study rows go into its one copy; a report with a blank template
  # cell is given the study's series by tflspec, as before)
  expect_identical(.study_rows_series(seed), "tflspec_v1")
  sh <- list(planner = data.frame(output_id = c(NA, "T-1")),
             table = list(report = data.frame(output_id = "T-1", template = NA_character_)))
  expect_identical(.bridge_rows_series(seed, sh), "tflspec_v1")
  # (saved again: as before)
  expect_s3_class(suppressMessages(save_study(s)), "rtfstudy")
})

test_that("add_study_series() then remove_study_series(): the copy comes and goes, nothing else", {
  skip_on_cran()
  ms_acme()
  d <- ms_folder("tflspec_v1")
  rows <- add_study_series(d, "acme_v1")
  expect_true(all(rows$series == "acme_v1"))
  expect_true(file.exists(file.path(series_dir(d, "acme_v1"), "copied.yml")))
  expect_error(add_study_series(d, "acme_v1"), "has a copy of the series acme_v1 already")
  expect_error(add_study_series(d, "no_such_series"), "No template series no_such_series")
  ms_report(d, "T-1", "tflspec_v1/standard_table")
  expect_identical(remove_study_series(d, "acme_v1"), "tflspec_v1")
  expect_false(dir.exists(series_dir(d, "acme_v1")))
  expect_true(file.exists(file.path(series_dir(d, "tflspec_v1"), "copied.yml")))
  expect_true(file.exists(file.path(d, "study.yml")))
  expect_true(file.exists(file.path(d, "spec", "outputs", "T-1.yml")))
  expect_error(remove_study_series(d, "acme_v1"), "has no copy of the series acme_v1")
})

test_that("the last series is not removed", {
  skip_on_cran()
  ms_acme()
  d <- ms_folder("tflspec_v1")
  expect_error(remove_study_series(d, "tflspec_v1"), "tflspec_v1 is its last one")
  expect_true(dir.exists(series_dir(d, "tflspec_v1")))
  invisible(add_study_series(d, "acme_v1"))
  expect_error(remove_study_series(d, c("acme_v1", "tflspec_v1")), "are all it has")
  expect_true(dir.exists(series_dir(d, "acme_v1")))
  expect_true(dir.exists(series_dir(d, "tflspec_v1")))
})

test_that("a series a report names is not removed: the reports are listed", {
  skip_on_cran()
  ms_acme()
  d <- ms_folder(c("acme_v1", "tflspec_v1"))
  ms_report(d, "T-1", "acme_v1/standard_table")
  ms_report(d, "T-2", "acme_v1/tflspec_summary")
  ms_report(d, "T-3", "tflspec_v1/standard_table")
  expect_error(remove_study_series(d, "acme_v1"),
               "T-1 (acme_v1/standard_table), T-2 (acme_v1/tflspec_summary)", fixed = TRUE)
  expect_true(dir.exists(series_dir(d, "acme_v1")))
})

test_that("only a copy tflplanner made is removed", {
  skip_on_cran()
  ms_acme()
  d <- ms_folder(c("acme_v1", "tflspec_v1"))
  # (a copy with no copied.yml: not tflplanner's)
  unlink(file.path(series_dir(d, "acme_v1"), "copied.yml"))
  expect_error(remove_study_series(d, "acme_v1"), "is not a copy of a series as tflplanner makes one")
  expect_true(dir.exists(series_dir(d, "acme_v1")))
  # (a name that is no series name is no folder either)
  expect_error(remove_study_series(d, "../spec"), "is not a series name")
  expect_error(remove_study_series("no-such-study", "acme_v1", home = withr_tempdir()),
               "not registered and not a study folder")
})

test_that("a report of each series gets its own series.yml (by series.yml name:)", {
  skip_on_cran()
  ms_acme()
  d <- ms_folder(c("acme_v1", "tflspec_v1"))
  p <- list(spec = list(study = list(dir = d), outputs = list(
    `T-A` = list(id = "T-A", template = list(name = "acme_v1/standard_table")),
    `T-B` = list(id = "T-B", template = list(name = "tflspec_v1/tflspec_summary")),
    `T-N` = list(id = "T-N", template = list(name = "demog")))),
    sheets = list(report = data.frame(output_id = "T-C", template = "acme_v1/small_table")))
  a <- .report_series(p, "T-A")
  expect_identical(a$series, "acme_v1")
  expect_identical(a$template, "standard_table")
  expect_identical(a$file, normalizePath(file.path(series_dir(d, "acme_v1"), "series.yml"), "/"))
  expect_identical(.report_series(p, "T-B")$file,
                   normalizePath(file.path(series_dir(d, "tflspec_v1"), "series.yml"), "/"))
  # (a report not in the files yet: its report sheet's template cell)
  expect_identical(.report_series(p, "T-C")$series, "acme_v1")
  # (a name of no series; a series the study has not copied: no file)
  expect_null(.report_series(p, "T-N"))
  expect_null(.report_series(p, "T-X"))
  expect_true(is.na(.template_series("other_v1/standard_table", d)$file))
})

test_that("several series: the bridge copies them all and writes the study's rows into none", {
  skip_on_cran()
  ms_acme()
  d <- ms_folder(c("acme_v1", "tflspec_v1"))
  s <- .planner_series(list(spec = list(study = list(dir = d))))
  expect_identical(s$series, c("acme_v1", "tflspec_v1"))
  expect_true(s$own)
  tmp <- withr_tempdir()
  b <- .bridge_seed(NULL, tmp, s)
  expect_identical(names(.study_series_ymls(tmp)), c("acme_v1", "tflspec_v1"))
  # (what tflspec wrote into a copy of the bridge's is gone again)
  f <- file.path(series_dir(tmp, "acme_v1"), "templates", "standard.yml")
  was <- readLines(f, warn = FALSE)
  writeLines(c(was, "page: {}"), f)
  .bridge_copies_back(tmp, b)
  expect_identical(readLines(f, warn = FALSE), was)
  # (every report names its series; one that names none stops, named)
  sh <- list(planner = data.frame(output_id = c(NA, "T-1", "T-2", "T-3")),
             table = list(report = data.frame(output_id = c("T-1", "T-2"),
                                              template = c("acme_v1/standard_table", NA))))
  expect_error(.bridge_rows_series(s, sh), "No series named: T-2, T-3", fixed = TRUE)
  sh$table$report <- data.frame(output_id = c("T-1", "T-2", "T-3"),
                                template = c("acme_v1/standard_table", "tflspec_v1/standard_table",
                                             "acme_v1/small_table"))
  expect_true(.bridge_rows_series(s, sh) %in% s$series)
})

test_that("several series: a change of the study rows stops, naming the series", {
  a <- list(sheets = list(header = data.frame(output_id = c(NA, "T-1"), text = c("A", "B")),
                          cells = data.frame(output_id = NA_character_, stat = "n")))
  b <- a
  expect_identical(.study_rows_changed(a, b), character())
  b$sheets$header$text[[2L]] <- "C"
  expect_identical(.study_rows_changed(a, b), character())
  b$sheets$header$text[[1L]] <- "Z"
  expect_identical(.study_rows_changed(a, b), "header")
  s <- list(series = c("acme_v1", "tflspec_v1"))
  expect_error(.study_rows_series(s, "header"),
               "2 template series (acme_v1, tflspec_v1): its study rows (header)", fixed = TRUE)
  expect_identical(.study_rows_series(list(series = "tflspec_v1")), "tflspec_v1")
})

test_that("a report of each series gets its own program", {
  skip_on_cran()
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
  home <- ms_home()
  ms_acme()
  d <- file.path(studies_root(home), "MS-010")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  saveRDS(getExportedValue("tflspec", "adsl"), file.path(d, "adam", "adsl.rds"))
  invisible(tflspec::tfl_ai_study_init(d, adam = "adam", study_id = "MS-010"))
  invisible(tfl_copy_templates(d, series = c("acme_v1", "tflspec_v1")))
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  args <- c("  by: TRT01A", "  continuous: [AGE]")
  ms_report(d, "T-A", "acme_v1/tflspec_summary", args)
  ms_report(d, "T-B", "tflspec_v1/tflspec_summary", args)
  s <- ms_or_skip(suppressMessages(open_study(d, home = home)))
  expect_identical(.report_series(s$planner, "T-A")$series, "acme_v1")
  expect_identical(.report_series(s$planner, "T-B")$series, "tflspec_v1")
  for (id in c("T-A", "T-B")) {
    code <- ms_or_skip(program_code(s$planner, id))
    expect_true(length(code) > 0L && any(nzchar(code)))
  }
})

# ---- a new report's series: the caller's, never the first copy -------------------

ms_planner <- function(series) {
  x <- new_planner()
  x$series <- series
  x
}

ms_cell <- function(x, id) {
  r <- x$sheets$report
  r$template[!is.na(r$output_id) & r$output_id == id]
}

test_that("a new report in a study of one series: its series by default", {
  x <- ms_planner("tflspec_v1")
  expect_identical(.new_report_series(x), "tflspec_v1")
  y <- add_output(x, "T-1")
  expect_true("T-1" %in% y$outputs$output_id)
  # (none said: its template cell blank, as before -- tflspec gives it the
  # study's one series)
  expect_true(!length(ms_cell(y, "T-1")) || is.na(ms_cell(y, "T-1")))
  y <- add_output(x, "L-1", type = "listing", series = "tflspec_v1")
  expect_identical(ms_cell(y, "L-1"), "tflspec_v1/standard_listing")
  # (a bare template name is the study's one series')
  expect_identical(.new_report_template(x, "demog"), "demog")
  expect_identical(.new_report_template(x, "tflspec_v1/tflspec_summary"), "tflspec_v1/tflspec_summary")
})

test_that("a new report in a study of two series: none said stops, listing both", {
  x <- ms_planner(c("acme_v1", "tflspec_v1"))
  msg <- "The study has 2 template series (acme_v1, tflspec_v1)"
  expect_error(add_output(x, "T-1"), msg, fixed = TRUE)
  expect_error(add_output(x, "T-1", series = "other_v1"), msg, fixed = TRUE)
  expect_error(.new_report_template(x, "tflspec_summary"), msg, fixed = TRUE)
  expect_error(.new_report_template(x, NA_character_), msg, fixed = TRUE)
  expect_error(.spec_add_output(x, tflspec::tfl_output("T-9", "table", template = list(name = "demog"))),
               msg, fixed = TRUE)
  # (a template report of no series is not made code: which series' style
  # it would name is not decided)
  p <- x
  p$spec <- list(outputs = list(`T-2` = list(id = "T-2", template = list(name = "demog"))))
  expect_error(.tpl_to_code(p, "T-2"), msg, fixed = TRUE)
  # (the TOC's new reports likewise)
  expect_error(toc_apply(x, list(report = data.frame(output_id = "T-3", type = "table")),
                         list(reports = data.frame(output_id = "T-3", status = "new"))),
               msg, fixed = TRUE)
})

test_that("a new report in a study of two series: \"<series>/<name>\" or `series =` picks that series", {
  x <- ms_planner(c("acme_v1", "tflspec_v1"))
  y <- add_output(x, "T-1", series = "acme_v1")
  expect_identical(ms_cell(y, "T-1"), "acme_v1/standard_table")
  expect_identical(.report_series(y, "T-1")$series, "acme_v1")
  y <- add_output(y, "F-1", type = "figure", series = "tflspec_v1")
  expect_identical(ms_cell(y, "F-1"), "tflspec_v1/standard_figure")
  # (a copy keeps its report's series)
  y <- copy_output(y, "T-1", "T-2")
  expect_identical(ms_cell(y, "T-2"), "acme_v1/standard_table")
  expect_identical(.new_report_template(x, "acme_v1/tflspec_summary"), "acme_v1/tflspec_summary")
  expect_error(.new_report_template(x, "other_v1/tflspec_summary"), "is of none of them")
})
