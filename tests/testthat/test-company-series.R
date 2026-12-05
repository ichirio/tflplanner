# The company series (#963, R/company_series.R): the company standards'
# look made a series in the home's standards/series/, and a new study made
# from the standards copying it.  The conversion of the rows is tflspec's
# tfl_series_look_from_sheets(): stood in for here where the folder work is
# tested, and used as it is (skipped when the installed tflspec has none)
# where the files it writes are.  Every company here is fictional.

skip_on_cran()

# A workbook of a fictional company with a look of its own: its font, a
# header and footer line, its categorical cell
cs_workbook <- function() {
  b <- .builtin_standards()
  b$settings$value[b$settings$key == "font"] <- "Arial"
  b$settings$value[b$settings$key == "font_size"] <- "10"
  b$default_header$left[b$default_header$line == "1"] <- "Fictional Pharma Co."
  b$default_footer$left[1L] <- "{PROGRAM}  (a fictional footer)"
  b$default_cells$template[1L] <- "{n:.0f} ({p:.0f%})"
  f <- file.path(withr_tempdir(), "fictional-company.xlsx")
  writexl::write_xlsx(b, f)
  f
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

test_that("the look sheets are the workbook's default sheets under $table, the font in the page row", {
  std <- .builtin_standards()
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
  std$settings$value[std$settings$key == "font"] <- "Arial"
  std$settings$value[std$settings$key == "font_size"] <- "10.5"
  pg <- .company_look_sheets(std)$table$page
  expect_identical(nrow(pg), 1L)
  expect_identical(pg$font, "Arial")
  expect_identical(pg$font_size_half_points, "21")
  # a sheet with output_id: only its rows with a blank one
  std$default_footnotes <- data.frame(output_id = c(NA, "T-1"), line = c("1", "1"),
                                      left = c("all", "one"), stringsAsFactors = FALSE)
  expect_identical(.company_look_sheets(std)$table$footnotes$left, "all")
})

test_that("a look of its own is a look row or a font other than the built-in draft's", {
  b <- .builtin_standards()
  expect_false(.company_has_look(b))
  # the decimals and the report's file are study rows, not a look
  d <- b
  d$default_digits$digits[1L] <- "3"
  d$default_report$file <- "{output_id}_x.rtf"
  expect_false(.company_has_look(d))
  h <- b
  h$default_header$left[1L] <- "Fictional Pharma Co."
  expect_true(.company_has_look(h))
  f <- b
  f$settings$value[f$settings$key == "font_size"] <- "10"
  expect_true(.company_has_look(f))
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

test_that("with no workbook, or the draft's look, a study copies the series asked for", {
  home <- local_home()
  expect_identical(.study_series_choice("tflspec_v1", company_standards(home), home), "tflspec_v1")
  f <- file.path(withr_tempdir(), "draft.xlsx")
  writexl::write_xlsx(.builtin_standards(), f)
  suppressMessages(setup_tflplanner(standards = f))
  expect_identical(.study_series_choice("tflspec_v1", company_standards(home), home), "tflspec_v1")
  expect_false(dir.exists(.home_series_dir(home)))
})

test_that("make_company_series() copies the base into the home's series folder and hands tflspec the rows", {
  home <- local_home()
  suppressMessages(setup_tflplanner(standards = cs_workbook()))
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
  suppressMessages(setup_tflplanner(standards = cs_workbook()))
  testthat::local_mocked_bindings(.tflspec_export = function(name, need) {
    stop("The installed tflspec has no ", name, "(): ", need, " needs a newer tflspec.", call. = FALSE)
  })
  expect_error(make_company_series(), "needs a newer tflspec")
  expect_false(dir.exists(file.path(.home_series_dir(home), "company_v1")))
})

test_that("a study made from standards with a look copies the company series, and its reports name it", {
  home <- local_home()
  suppressMessages(setup_tflplanner(standards = cs_workbook()))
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
  expect_identical(.study_series_choice("other_v1", company_standards(home), home), "other_v1")
  s2 <- suppressMessages(new_study("CS-2", planner = add_output(new_planner(), "T-1")))
  expect_identical(list.files(file.path(s2$path, "spec", "series")), "tflspec_v1")
})

test_that("add_standard_defaults() leaves a study that copies a series with it, naming the company series", {
  home <- local_home()
  s <- new_study("CS-3")
  suppressMessages(setup_tflplanner(standards = cs_workbook()))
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
  suppressMessages(setup_tflplanner(standards = cs_workbook()))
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
  suppressMessages(setup_tflplanner(standards = cs_workbook()))
  got <- cs_stub()
  r <- suppressMessages(make_company_series(name = "acme_tpl_v2"))
  expect_identical(r$name, "acme_tpl_v2")
  expect_identical(yaml::read_yaml(file.path(r$path, "series.yml"))$name, "acme_tpl_v2")
  expect_identical(.company_series_found(home), "acme_tpl_v2")
  # found, not converted again, and no series of the default name made
  got$sheets <- NULL
  expect_identical(suppressMessages(.study_series_choice("tflspec_v1", company_standards(home), home)),
                   "acme_tpl_v2")
  expect_null(got$sheets)
  expect_false(dir.exists(file.path(.home_series_dir(home), "company_v1")))
  # a second series in the company standard folder: the study's is named
  suppressMessages(make_company_series(name = "acme_jp_v1"))
  expect_error(.study_series_choice("tflspec_v1", company_standards(home), home),
               "several series (acme_jp_v1, acme_tpl_v2)", fixed = TRUE)
  expect_identical(.study_series_choice("acme_jp_v1", company_standards(home), home), "acme_jp_v1")
})
