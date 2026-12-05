# The company series (#963, R/company_series.R): the company standards'
# look made a series in the home's standards/series/ (once, from an old
# workbook's look sheets: no standards sheet now), and a new study made
# from the standards copying it.  The conversion of the rows is tflspec's
# tfl_series_look_from_sheets(): stood in for here where the folder work is
# tested, and used as it is (skipped when the installed tflspec has none)
# where the files it writes are.  Every company here is fictional.

skip_on_cran()

# The company's look as a workbook of before the company series has it
# (#963: no standards sheet now): the old built-in draft's look sheets, a
# fictional company's header and footer line and categorical cell
cs_old_look <- function() {
  d <- .company_draft_look()
  d$default_header$left[d$default_header$line == "1"] <- "Fictional Pharma Co."
  d$default_footer$left[1L] <- "{PROGRAM}  (a fictional footer)"
  d$default_cells$template[1L] <- "{n:.0f} ({p:.0f%})"
  d[setdiff(names(d), "default_report")]
}

# standards with the old settings font and font size (no setting now)
cs_with_font <- function(std, font = "Arial", size = "10") {
  std$settings <- rbind(std$settings,
                        data.frame(key = c("font", "font_size"), value = c(font, size),
                                   note = NA_character_, stringsAsFactors = FALSE))
  std
}

# A workbook of before the company series, of a fictional company with a
# look of its own: its font, a header and footer line, its categorical cell
# (its folder lasts as long as `env`, the test's)
cs_workbook <- function(env = parent.frame()) {
  f <- file.path(withr_tempdir(env), "fictional-company.xlsx")
  writexl::write_xlsx(c(cs_with_font(.builtin_standards()), cs_old_look()), f)
  f
}

# cs_workbook() installed (read_standards() warns for its look sheets)
cs_install <- function(env = parent.frame()) {
  suppressWarnings(suppressMessages(setup_tflplanner(standards = cs_workbook(env))))
}

# tflspec's converter stood in for, in its shape: it records what it was
# given, adds a line to the folder's standard.yml and returns
# list(paths, not_converted), not_converted's columns sheet, item, reason
cs_stub <- function(env = parent.frame()) {
  got <- new.env()
  testthat::local_mocked_bindings(.tflspec_export = function(name, need) {
    function(sheets, series_dir) {
      got$sheets <- sheets
      got$dir <- series_dir
      f <- file.path(series_dir, "templates", "standard.yml")
      cat("# the look (stub)", file = f, sep = "\n", append = TRUE)
      invisible(list(paths = f,
                     not_converted = data.frame(sheet = "tokens", item = "COMPANY",
                                                reason = "a token is the study's",
                                                stringsAsFactors = FALSE)))
    }
  }, .env = env)
  got
}

test_that("the standards have no look sheets and no font setting", {
  b <- .builtin_standards()
  expect_false(any(.std_look_sheets %in% names(b)))
  expect_false(any(.std_look_settings %in% b$settings$key))
  expect_true(all(c("default_report", "default_digits", "default_tokens") %in% names(b)))
})

test_that("read_standards() warns once for an old workbook's look and leaves it out", {
  skip_on_cran()
  local_home()
  f <- cs_workbook()
  .std_cache$look_said <- NULL
  expect_warning(s <- read_standards(f),
                 "no longer reads: default_header, default_footer, default_cells.*settings font, settings font_size.*make_company_series\\(\\)")
  expect_false(any(.std_look_sheets %in% names(s)))
  expect_false(any(.std_look_settings %in% s$settings$key))
  expect_identical(.std_setting("subject_id", std = s), "USUBJID")
  # once a session for a workbook (it is read when checked, installed and used)
  expect_no_warning(read_standards(f))
  # a workbook of the standards now: no warning
  g <- file.path(withr_tempdir(), "now.xlsx")
  standards_template(g)
  expect_false(any(.std_look_sheets %in% readxl::excel_sheets(g)))
  expect_no_warning(read_standards(g))
  # a blank font setting is no look left
  h <- file.path(withr_tempdir(), "blank-font.xlsx")
  writexl::write_xlsx(cs_with_font(.builtin_standards(), "", ""), h)
  expect_length(.std_look_left(h), 0L)
})

test_that("the migration reads an old workbook's look sheets and font as they are", {
  skip_on_cran()
  home <- local_home()
  # no workbook: the standards' study rows, no look
  none <- .company_old_look(home)
  expect_false(any(.std_look_sheets %in% names(none)))
  expect_false(.company_has_look(none))
  cs_install()
  old <- .company_old_look(home)
  expect_identical(old$default_header$left[old$default_header$line == "1"], "Fictional Pharma Co.")
  expect_identical(.std_setting("font", std = old), "Arial")
  expect_true(.company_has_look(old))
  tab <- .company_look_sheets(old)$table
  expect_identical(tab$footer$left, "{PROGRAM}  (a fictional footer)")
  expect_identical(tab$page$font_size_half_points, "20")
  # (the study rows go along, for tflspec to list as not converted)
  expect_true("digits" %in% names(tab))
  # the workbook rewritten by tflplanner keeps them for the migration
  f <- .standards_file(home)
  expect_length(.standards_would_lose(f), 0L)
  suppressWarnings(remember_toc_map(list(note = "Memo"), home = home))
  expect_true(all(c("default_header", "default_cells") %in% readxl::excel_sheets(f)))
  again <- .company_old_look(home)
  expect_identical(again$default_header$left[again$default_header$line == "1"],
                   "Fictional Pharma Co.")
  expect_identical(.std_setting("font_size", std = again), "10")
})

test_that("the look sheets are the workbook's default sheets under $table, the font in the page row", {
  std <- c(.builtin_standards(), .company_draft_look()[names(cs_old_look())])
  sh <- .company_look_sheets(std)
  expect_identical(names(sh), "table")
  tab <- sh$table
  expect_true(all(c("header", "footer", "cells", "layout", "columns", "col_header") %in% names(tab)))
  expect_false(any(startsWith(names(tab), "default_")))
  # the columns as the workbook has them; a sheet with no rows left out
  expect_identical(names(tab$header), names(std$default_header))
  expect_identical(tab$header$left[tab$header$line == "1"], "{COMPANY}")
  expect_null(tab$titles)
  # the draft has no font: no page row
  expect_null(tab$page)
  pg <- .company_look_sheets(cs_with_font(std, "Arial", "10.5"))$table$page
  expect_identical(nrow(pg), 1L)
  expect_identical(pg$font, "Arial")
  expect_identical(pg$font_size_half_points, "21")
  # a sheet with output_id: only its rows with a blank one
  std$default_footnotes <- data.frame(output_id = c(NA, "T-1"), line = c("1", "1"),
                                      left = c("all", "one"), stringsAsFactors = FALSE)
  expect_identical(.company_look_sheets(std)$table$footnotes$left, "all")
})

test_that("a look of its own is a look row or a font other than the old built-in draft's", {
  b <- c(.builtin_standards(), .company_draft_look()[names(cs_old_look())])
  expect_false(.company_has_look(b))
  expect_false(.company_has_look(.builtin_standards()))
  # the decimals and the report's file are study rows, not a look
  d <- b
  d$default_digits$digits[1L] <- "3"
  d$default_report$file <- "{output_id}_x.rtf"
  expect_false(.company_has_look(d))
  h <- b
  h$default_header$left[1L] <- "Fictional Pharma Co."
  expect_true(.company_has_look(h))
  expect_true(.company_has_look(cs_with_font(b, "", "10")))
  c2 <- b
  c2$default_cells$template[1L] <- "{n:.0f}"
  expect_true(.company_has_look(c2))
})

test_that("a series.yml's top-level key is set, or added after its first line", {
  txt <- "# a comment\nname: tflspec_v1\nlabel: tflspec templates\nvalues:\n  name: x\n"
  out <- .yml_top_set(.yml_top_set(txt, "name", "company_v1"), "label", "Company (from tflspec_v1)")
  y <- yaml::yaml.load(out)
  expect_identical(y$name, "company_v1")
  expect_identical(y$label, "Company (from tflspec_v1)")
  expect_identical(y$values$name, "x")
  expect_identical(yaml::yaml.load(.yml_top_set("name: a\nvalues: {}\n", "label", "L"))$label, "L")
})

test_that("with no workbook, or the old draft's look, a study copies the series asked for", {
  home <- local_home()
  expect_identical(.study_series_choice("tflspec_v1", home), "tflspec_v1")
  f <- file.path(withr_tempdir(), "draft.xlsx")
  writexl::write_xlsx(c(.builtin_standards(), .company_draft_look()[names(cs_old_look())]), f)
  suppressWarnings(suppressMessages(setup_tflplanner(standards = f)))
  expect_identical(.study_series_choice("tflspec_v1", home), "tflspec_v1")
  expect_false(dir.exists(.home_series_dir(home)))
})

test_that("make_company_series() copies the base into the home's series folder and hands tflspec the rows", {
  home <- local_home()
  cs_install()
  got <- cs_stub()
  expect_error(make_company_series(name = "tflspec_v1"), "name of its own")
  expect_message(r <- make_company_series(), "not converted \\(1\\).*item: COMPANY")
  expect_true(r$made)
  expect_identical(r$name, "company_v1")
  to <- file.path(.home_series_dir(home), "company_v1")
  expect_identical(normalizePath(r$path, "/"), normalizePath(to, "/"))
  y <- yaml::read_yaml(file.path(to, "series.yml"))
  expect_identical(y$name, "company_v1")
  src <- tflspec::tfl_series_dir("tflspec_v1")
  expect_identical(y$values, yaml::read_yaml(file.path(src, "series.yml"))$values)
  expect_setequal(list.files(file.path(to, "templates")),
                  list.files(file.path(src, "templates"), "[.]yml$"))
  expect_true(any(grepl("the look (stub)", readLines(file.path(to, "templates", "standard.yml")),
                        fixed = TRUE)))
  # tflspec was given the company's rows, in a folder that is now the series
  tab <- got$sheets$table
  expect_identical(tab$header$left[tab$header$line == "1"], "Fictional Pharma Co.")
  expect_identical(tab$page$font, "Arial")
  expect_identical(tab$page$font_size_half_points, "20")
  expect_false(dir.exists(got$dir))
  expect_identical(nrow(r$not_converted), 1L)
  # tflspec finds it in the company's folder
  expect_identical(normalizePath(tflspec::tfl_series_dir("company_v1", dir = .home_series_dir(home)), "/"),
                   normalizePath(to, "/"))
  # a one-time migration: the series is the source after it, its edits kept
  cat("# the company's edit\n", file = file.path(to, "templates", "standard.yml"), append = TRUE)
  got$sheets <- NULL
  again <- make_company_series()
  expect_false(again$made)
  expect_null(got$sheets)
  expect_true(any(grepl("the company's edit", readLines(file.path(to, "templates", "standard.yml")))))
  # converted again only when asked: the one before kept aside, read by no lister
  suppressMessages(make_company_series(overwrite = TRUE))
  expect_false(any(grepl("the company's edit", readLines(file.path(to, "templates", "standard.yml")))))
  expect_true(file.exists(file.path(paste0(to, ".prev"), "templates", "standard.yml")))
  expect_identical(list.files(.home_series_dir(home), "^company"), c("company_v1", "company_v1.prev"))
  expect_false("company_v1.prev" %in% tflspec::tfl_series_list(dir = .home_series_dir(home))$name)
})

test_that("a tflspec with no converter stops make_company_series() before anything is written", {
  home <- local_home()
  cs_install()
  testthat::local_mocked_bindings(.tflspec_export = function(name, need) {
    stop("The installed tflspec has no ", name, "(): ", need, " needs a newer tflspec.", call. = FALSE)
  })
  expect_error(make_company_series(), "needs a newer tflspec")
  expect_false(dir.exists(file.path(.home_series_dir(home), "company_v1")))
})

test_that("a study made from standards with a look copies the company series, and its reports name it", {
  home <- local_home()
  cs_install()
  cs_stub()
  expect_message(s <- new_study("CS-1"), "company series company_v1")
  root <- file.path(s$path, "spec", "series")
  expect_identical(list.files(root), "company_v1")
  expect_true(any(grepl("the look (stub)", fixed = TRUE,
                        readLines(file.path(root, "company_v1", "templates", "standard.yml")))))
  expect_identical(.planner_series(s$planner)$series, "company_v1")
  # the series is there: the next study copies it, the workbook not converted again
  got <- cs_stub()
  expect_message(new_study("CS-1B"), "company series company_v1")
  expect_null(got$sheets)
  # a series other than the base, or a study made from a planner: as asked
  expect_identical(.study_series_choice("other_v1", home), "other_v1")
  s2 <- suppressMessages(new_study("CS-2", planner = add_output(new_planner(), "T-1")))
  expect_identical(list.files(file.path(s2$path, "spec", "series")), "tflspec_v1")
})

test_that("add_standard_defaults() leaves a study that copies a series with it, naming the company series", {
  home <- local_home()
  s <- new_study("CS-3")
  cs_install()
  cs_stub()
  x <- add_standard_defaults(open_study("CS-3")$planner, "CS-3")
  expect_identical(attr(x, "look"), "company_v1")
  expect_false("series" %in% attr(x, "added"))
  expect_identical(list.files(file.path(s$path, "spec", "series")), "tflspec_v1")
  # a planner of no study folder: nothing of the series
  y <- add_standard_defaults(new_planner(), "CS-4")
  expect_null(attr(y, "look"))
})

test_that("tflspec's converter writes the company's look into the company series", {
  skip_if_not("tfl_series_look_from_sheets" %in% getNamespaceExports("tflspec"),
              "this tflspec has no tfl_series_look_from_sheets()")
  home <- local_home()
  cs_install()
  r <- suppressMessages(make_company_series())
  std <- paste(readLines(file.path(r$path, "templates", "standard.yml"), encoding = "UTF-8"),
               collapse = "\n")
  expect_match(std, "Fictional Pharma Co.", fixed = TRUE)
  expect_match(std, "a fictional footer", fixed = TRUE)
  expect_match(std, "Arial", fixed = TRUE)
  tab <- paste(readLines(file.path(r$path, "templates", "standard_table.yml"), encoding = "UTF-8"),
               collapse = "\n")
  expect_match(tab, "{p:.0f%}", fixed = TRUE)
  expect_identical(tflspec::tfl_series_read("company_v1", dir = .home_series_dir(home))$name,
                   "company_v1")
})

test_that("a company series of the company's own name is the one a study copies; several stop", {
  home <- local_home()
  cs_install()
  got <- cs_stub()
  r <- suppressMessages(make_company_series(name = "acme_tpl_v2"))
  expect_identical(r$name, "acme_tpl_v2")
  expect_identical(yaml::read_yaml(file.path(r$path, "series.yml"))$name, "acme_tpl_v2")
  expect_identical(.company_series_found(home), "acme_tpl_v2")
  # found, not converted again, and no series of the default name made
  got$sheets <- NULL
  expect_identical(suppressMessages(.study_series_choice("tflspec_v1", home)),
                   "acme_tpl_v2")
  expect_null(got$sheets)
  expect_false(dir.exists(file.path(.home_series_dir(home), "company_v1")))
  # a second series in the company standard folder: the study's is named
  suppressMessages(make_company_series(name = "acme_jp_v1"))
  expect_error(.study_series_choice("tflspec_v1", home),
               "several series (acme_jp_v1, acme_tpl_v2)", fixed = TRUE)
  expect_identical(.study_series_choice("acme_jp_v1", home), "acme_jp_v1")
})

test_that("with no workbook a company series made once is the one a new study copies", {
  home <- local_home()
  got <- cs_stub()
  # (no old look to migrate: a plain copy of the base, the rows given are the study rows)
  r <- suppressMessages(make_company_series(name = "acme_v1"))
  expect_true(r$made)
  expect_false(any(c("header", "footer", "page", "cells") %in% names(got$sheets$table)))
  expect_message(s <- new_study("CS-5"), "company series acme_v1")
  expect_identical(list.files(file.path(s$path, "spec", "series")), "acme_v1")
})

# A new study of the home as it is, with tflspec's example ADSL and one
# demographics report from its template; its hand run's RTF as one text
# (the company look checked where it prints: #963's comparison of the old
# route and the new, by RTF, made a test)
cs_rtf <- function(id) {
  s <- suppressMessages(new_study(id))
  adam <- file.path(s$path, "data", "adam")
  dir.create(adam, recursive = TRUE, showWarnings = FALSE)
  e <- new.env()
  utils::data(list = "adsl", package = "tflspec", envir = e)
  saveRDS(e$adsl, file.path(adam, "adsl.rds"))
  s <- suppressMessages(open_study(id))
  args <- list(population = "SAF", by = "TRT01A", continuous = "AGE", categorical = "SEX")
  o <- tflspec::tfl_output("T-DM", "table", label = "demog", common = list(population = "SAF"),
                           template = list(name = "demog", args = args))
  b <- tflspec::tfl_template_to_spec(o, .code_spec(s$planner)$study)
  s$planner <- suppressMessages(.spec_add_output(s$planner, b, label = "demog", population = "SAF"))
  s <- suppressWarnings(suppressMessages(save_study(s, fill_widths = TRUE)))
  suppressWarnings(suppressMessages(run_study(s, "T-DM")))
  f <- file.path(s$path, "output", "tfl", "T-DM.rtf")
  if (!file.exists(f)) {
    log <- file.path(s$path, "logs", "preview", "T-DM.log")
    fail(paste(c("no T-DM.rtf", if (file.exists(log)) utils::tail(readLines(log), 20)),
               collapse = "\n"))
    return(NA_character_)
  }
  paste(readLines(f, warn = FALSE), collapse = "\n")
}

test_that("a report of a study from a workbook with a look prints the company's header, footer and font", {
  skip_if_not("tfl_series_look_from_sheets" %in% getNamespaceExports("tflspec"),
              "this tflspec has no tfl_series_look_from_sheets()")
  local_home()
  cs_install()
  rtf <- cs_rtf("CS-R1")
  expect_match(rtf, "Fictional Pharma Co.", fixed = TRUE)
  expect_match(rtf, "a fictional footer", fixed = TRUE)
  expect_match(rtf, "\\\\f[0-9]+\\\\f[a-z]+[^;]* Arial;")
})

test_that("a report of a study from the built-in standards prints, its {STATUS} the study's", {
  local_home()
  rtf <- cs_rtf("CS-R2")
  # (tflspec_v1's header says {COMPANY} and {STATUS}: a new study has both)
  expect_match(rtf, "DRAFT", fixed = TRUE)
  expect_false(grepl("Fictional Pharma Co.", rtf, fixed = TRUE))
})
