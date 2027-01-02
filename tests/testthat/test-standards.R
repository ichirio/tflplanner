home_for_test <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "ws")))
  home
}

test_that("the draft writes and reads back as it is", {
  skip_on_cran()
  home_for_test()
  f <- file.path(withr_tempdir(), "std.xlsx")
  standards_template(f)
  expect_true("_README" %in% readxl::excel_sheets(f))
  s <- read_standards(f)
  b <- .builtin_standards()
  expect_setequal(names(s), names(b))
  norm <- function(d) {
    d[] <- lapply(d, function(v) ifelse(is.na(v) | !nzchar(v), NA, v))
    rownames(d) <- NULL
    d
  }
  for (n in names(b)) expect_equal(norm(s[[n]]), norm(b[[n]]), label = n)
  # without an installed workbook the draft applies
  expect_identical(company_standards(), b)
})

test_that("a company's workbook changes what the app offers", {
  skip_on_cran()
  local_code_context()
  home <- home_for_test()
  f <- file.path(withr_tempdir(), "acme.xlsx")
  s <- .builtin_standards()
  s$cell_presets <- rbind(s$cell_presets, data.frame(
    preset = "ACME: n / Mean (SD)", variable = "continuous",
    row = c("n", "Mean (SD)"), template = c("{N}", "{mean} ({sd})"),
    digits = c("0", "1,2")))
  s$default_digits$digits[s$default_digits$statistic == "mean"] <- "2"
  m <- data.frame(
    method = "ae_socpt", label = "AE by SOC / PT",
    call = "cards::ard_stack_hierarchical",
    kind = "categorical",
    defaults = "denominator = population, id = <id>, over_variables = TRUE",
    statistics = NA, formats = NA, note = "AE by SOC / PT, with the Any row",
    form = "", blank_as_missing = "")
  # (the catalog's min_n, tflspec#1248: none for this method)
  if ("min_n" %in% names(s$ard_methods)) m$min_n <- NA
  # (and its makes: a company's own method says none)
  if ("makes" %in% names(s$ard_methods)) m$makes <- NA
  s$ard_methods <- rbind(s$ard_methods, m)
  s$settings$value[s$settings$key == "subject_id"] <- "SUBJID"
  s$default_header$left[1] <- "ACME Pharma"
  s$choices <- rbind(s$choices, data.frame(sheet = "page",
                                           column = "orientation",
                                           value = "portrait-wide"))
  writexl::write_xlsx(s, f)
  suppressMessages(setup_tflplanner(standards = f))
  expect_true(file.exists(file.path(home, "standards",
                                    "company_standards.xlsx")))

  expect_true("ACME: n / Mean (SD)" %in% names(cell_presets()))
  expect_equal(.std_digits()[["mean"]], 2L)
  expect_true("ae_socpt" %in% .std_ard_methods()$method)
  expect_true("portrait-wide" %in% .std_choices("page")$orientation)

  st <- new_study("NEW-1")
  # (the sheets hold reports only, tflspec#1078: the company's header is no
  # study row -- a study's header is its copy of its series' standard page)
  expect_identical(nrow(sheet_rows(st$planner, "header", NA)), 0L)
  # each statistic's decimals are read from the standards, a study keeps no copy
  expect_equal(.report_digits(st$planner, "T1")[["mean"]], 2L)
  # the protocol is a token, tflspec's from study.yml (no row of its own)
  expect_equal(study_token(st$planner, "STUDY_ID"), NA_character_)
  expect_equal(st$meta$study_id, "NEW-1")
  expect_equal(st$planner$ard$study$value[st$planner$ard$study$key == "id"],
               "SUBJID")
  expect_true("SAF" %in% st$planner$ard$populations$population_id)
  expect_true(all(c("ADaM", "SDTM") %in% st$planner$ard$datasets$level))

  # the company keyword becomes its call with its defaults (no study open:
  # the company standards'; an open study reads its copy, canon 12-09,
  # test-study-parts.R)
  .use_study(NULL)
  st$planner <- add_output(st$planner, "T1")
  st$planner <- set_ard_rows(st$planner, "analyses", "", data.frame(
    output_id = "T1", analysis_id = "AE", method = "ae_socpt",
    dataset = "ADAE", population_id = "SAF", by = "TRTA",
    variables = "AEBODSYS | AEDECOD"))
  code <- .ard_spec_code(.ard_spec(st$planner$ard))
  expect_true(any(grepl("ard_stack_hierarchical(", code,
                        fixed = TRUE)))
  expect_true(any(grepl("id = SUBJID", code, fixed = TRUE)))
  expect_true(any(grepl("over_variables = TRUE", code, fixed = TRUE)))

  # and back to the draft
  suppressMessages(setup_tflplanner(standards = "builtin"))
  expect_false("ae_socpt" %in% .std_ard_methods()$method)
  expect_equal(.std_digits()[["mean"]], 1L)
})

test_that("a workbook that does not read is refused", {
  home_for_test()
  f <- file.path(withr_tempdir(), "bad.xlsx")
  writexl::write_xlsx(list(statistics = data.frame(key = "n")), f)
  expect_error(setup_tflplanner(standards = f), "lacks column")
})

test_that("a table without data code starts from the company's template", {
  skip_on_cran()
  local_code_context()
  home <- home_for_test()
  f <- file.path(withr_tempdir(), "acme.xlsx")
  s <- .builtin_standards()
  s$code_templates$code[s$code_templates$name == "table_process"] <-
    "data <- tfl_ard_normalize(ard)\ndata <- acme_rework(data)"
  s$code_templates$code[s$code_templates$name == "setup"] <-
    "library(acme)  # {STUDY_ID}"
  writexl::write_xlsx(s, f)
  suppressMessages(setup_tflplanner(standards = f))
  p <- add_output(new_planner(), "T1")
  code <- data_lines(p, "T1")
  # (with no analysis there are no results to read: the program says so, and keeps the template's lines)
  expect_false(any(grepl("filter(output_id == report_id)", code, fixed = TRUE)))
  expect_true(any(grepl("is still to be written", code, fixed = TRUE)))
  expect_true(any(grepl("acme_rework(data)", code, fixed = TRUE)))
  # a template saved with the former name is read with the new one
  expect_true(any(grepl("data <- normalize_ard(ard)", code, fixed = TRUE)))
  expect_false(any(grepl("tfl_ard_normalize", code, fixed = TRUE)))
  st <- new_study("NEW-2")
  expect_equal(st$planner$setup, "library(acme)  # NEW-2")
  suppressMessages(setup_tflplanner(standards = "builtin"))
  expect_false(any(grepl("acme", data_lines(p, "T1"))))
})

test_that("a standards workbook's old sheet `figure_colors` stops and names `figure_colours` (SR0723)", {
  skip_on_cran()
  home_for_test()
  f <- file.path(withr_tempdir(), "old.xlsx")
  b <- .builtin_standards()
  names(b)[names(b) == "figure_colours"] <- "figure_colors"
  writexl::write_xlsx(b, f)
  expect_error(read_standards(f), "old name of the colour table: name it `figure_colours`", fixed = TRUE)
})

test_that("the figure style is part of the company standards", {
  skip_on_cran()
  home_for_test()
  s <- company_standards()
  for (sh in c("figure_settings", "figure_colours", "figure_markers")) {
    expect_true(nrow(s[[sh]]) > 0, label = sh)
  }
  code <- tflspec::tfl_fig_setup_code(.std_fig_style())
  expect_true(any(grepl('"median_linetype"', code, fixed = TRUE)))

  # a company's colour reaches the helper script
  f <- file.path(withr_tempdir(), "acme.xlsx")
  b <- .builtin_standards()
  b$figure_colours$colour[b$figure_colours$palette == "response" &
                           b$figure_colours$value %in% "CR"] <- "#00AA00"
  writexl::write_xlsx(b, f)
  suppressMessages(setup_tflplanner(standards = f))
  code <- tflspec::tfl_fig_setup_code(.std_fig_style())
  expect_true(any(grepl('"CR" = "#00AA00"', code, fixed = TRUE)))
  suppressMessages(setup_tflplanner(standards = "builtin"))
})

test_that("a company's methods sheet written before labels still reads", {
  home_for_test()
  f <- file.path(withr_tempdir(), "old.xlsx")
  s <- .builtin_standards()
  s$ard_methods$label <- NULL
  writexl::write_xlsx(s, f)
  m <- read_standards(f)$ard_methods
  expect_true("label" %in% names(m))
  expect_true(all(is.na(m$label)))
})

test_that("a company's methods sheet written before min_n still reads, min_n missing", {
  home_for_test()
  f <- file.path(withr_tempdir(), "old.xlsx")
  s <- .builtin_standards()
  # (min_n: tflspec's catalog has it from tflspec#1248)
  has <- "min_n" %in% names(s$ard_methods)
  s$ard_methods$min_n <- NULL
  writexl::write_xlsx(s, f)
  m <- read_standards(f)$ard_methods
  expect_identical("min_n" %in% names(m), has)
  if (has) expect_true(all(is.na(m$min_n)))
})

# Each sheet's columns in its first version (spec 7-2-2-2): a workbook of
# that version must read, so a column a sheet gains later is optional
# (.std_optional).  Write a new sheet's here; never add to a sheet's list.
# The study-row sheets (default_*) need none of their columns.
first_columns <- list(
  about = c("key", "value"),
  settings = c("key", "value", "note"),
  choices = c("sheet", "column", "value"),
  cell_presets = c("preset", "variable", "row", "template", "digits"),
  header_presets = c("preset", "line", "cols", "span", "text"),
  statistics = c("key", "row", "template", "digits", "note"),  # digits: dropped 10-07
  categorical_formats = c("key", "label", "template", "note"),
  ard_methods = c("method", "call", "kind", "defaults", "statistics", "note"),
  ard_statistics = c("statistic", "kind", "group", "label", "fmt", "fun", "note"),
  figure_settings = c("type", "key", "value", "note"),
  figure_colours = c("palette", "value", "colour", "note"),
  figure_markers = c("marker", "shape", "fill", "colour", "size", "note"),
  code_templates = c("name", "code", "note"),
  setup_code = c("code", "note"),
  listing_types = c("type", "label", "note"),
  toc_map = c("item", "columns"),
  toc_rules = c("rule_set", "label", "sheet_names", "topline_sheet_names",
                "header_rows", "phase_values", "phase_blank", "number_suffix",
                "title_suffix", "title_line", "topline_values", "topline_batch",
                "shell_phase_suffix", "id_rule", "id_pattern", "type_from", "note"),
  ard_fn_keywords = c("fn", "lang", "keyword", "rank", "note_ja", "note_en"),
  populations = c("population_id", "dataset", "where", "derive", "note"),
  datasets = c("dataset", "level", "path", "derive", "note"),
  codelists = c("set", "variable", "value", "label", "order", "note"))

test_that("no sheet requires a column it gained after its first version", {
  home_for_test()
  b <- .builtin_standards()
  for (s in names(b)) {
    req <- .std_required(s, names(b[[s]]))
    if (startsWith(s, "default_")) {
      expect_length(req, 0L)
      next
    }
    expect_true(s %in% names(first_columns), label = paste("first columns of", s))
    expect_identical(setdiff(req, first_columns[[s]]), character(), label = s)
  }
})

test_that("a workbook with only each sheet's first columns reads, the later ones blank", {
  home_for_test()
  f <- file.path(withr_tempdir(), "first.xlsx")
  b <- .builtin_standards()
  old <- lapply(stats::setNames(names(b), names(b)), function(s) {
    keep <- if (startsWith(s, "default_")) "note" else first_columns[[s]]
    b[[s]][intersect(keep, names(b[[s]]))]
  })
  writexl::write_xlsx(old, f)
  got <- read_standards(f)
  expect_identical(names(got), names(b))
  for (s in names(b)) {
    expect_identical(names(got[[s]]), names(b[[s]]), label = s)
    later <- setdiff(names(b[[s]]), names(old[[s]]))
    expect_true(all(is.na(unlist(got[[s]][later]))), label = s)
  }
})

test_that("a workbook without blank_as_missing gets the series' value, as a catalog without it", {
  home_for_test()
  f <- file.path(withr_tempdir(), "old-methods.xlsx")
  s <- .builtin_standards()
  s$ard_methods$blank_as_missing <- NULL
  s$ard_methods$form <- NULL
  writexl::write_xlsx(s, f)
  suppressMessages(setup_tflplanner(standards = f))
  on.exit(suppressMessages(setup_tflplanner(standards = "builtin")), add = TRUE)
  st <- new_study("OLD-1")
  .use_study(NULL)
  st$planner <- add_output(st$planner, "T1")
  st$planner <- set_ard_rows(st$planner, "analyses", "", data.frame(
    output_id = "T1", analysis_id = "SEX", method = "categorical",
    dataset = "ADSL", population_id = "SAF", by = "TRT01A",
    variables = "SEX"))
  spec <- .ard_spec(st$planner$ard)
  code <- .ard_spec_code(spec)
  # tflspec's own catalog without the columns: the same program
  m <- .builtin_standards()$ard_methods
  m$blank_as_missing <- NULL
  m$form <- NULL
  expect_identical(code, tflspec::tfl_ard_code(
    spec, statistics = .std_ard_statistics(), methods = m))
  # a blank text value of a categorical variable counts as missing
  expect_true(any(grepl('na_if(.x, "")', code, fixed = TRUE)))
})

test_that("a company's report rows written before the report sheet's template column still read", {
  home_for_test()
  f <- file.path(withr_tempdir(), "old-report.xlsx")
  s <- .builtin_standards()
  s$default_report$template <- NULL
  writexl::write_xlsx(s, f)
  r <- read_standards(f)$default_report
  expect_true("template" %in% names(r))
  expect_true(all(is.na(r$template)))
  expect_identical(r$file, .builtin_standards()$default_report$file)
})

test_that("7-2-2-2-1: a renamed column is read under its new name, with a message", {
  home_for_test()
  f <- file.path(withr_tempdir(), "old-names.xlsx")
  s <- .builtin_standards()
  names(s$default_columns)[names(s$default_columns) == "rel_width"] <- "width"
  writexl::write_xlsx(s, f)
  expect_message(r <- read_standards(f), "`width` read as `rel_width`")
  expect_identical(r$default_columns$rel_width,
                   .builtin_standards()$default_columns$rel_width)
  # both there: the new one wins, with a warning
  s$default_columns$rel_width <- "50"
  writexl::write_xlsx(s, f)
  expect_warning(r <- read_standards(f), "`rel_width` is used, `width` is not")
  expect_true(all(r$default_columns$rel_width == "50"))
})

test_that("7-2-2-2-3: one import shows an old column's note once", {
  home_for_test()
  f <- file.path(withr_tempdir(), "old-once.xlsx")
  s <- .builtin_standards()
  names(s$default_columns)[names(s$default_columns) == "rel_width"] <- "width"
  writexl::write_xlsx(s, f)
  said <- character()
  withCallingHandlers(setup_tflplanner(standards = f), message = function(m) {
    said <<- c(said, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  on.exit(suppressMessages(setup_tflplanner(standards = "builtin")), add = TRUE)
  expect_identical(sum(grepl("`width` read as `rel_width`", said, fixed = TRUE)), 1L)
})

test_that("7-2-2-2-2: a removed column with values is warned about, an empty one is not", {
  home_for_test()
  f <- file.path(withr_tempdir(), "removed.xlsx")
  s <- .builtin_standards()
  s$default_layout$pages_by <- "PARAMCD"
  writexl::write_xlsx(s, f)
  expect_warning(read_standards(f), "`pages_by` is no longer used")
  s$default_layout$pages_by <- NA_character_
  writexl::write_xlsx(s, f)
  expect_no_warning(read_standards(f))
})

# ---- safe writes of the company workbook

good_std <- function(env = parent.frame()) {
  f <- file.path(withr_tempdir(env), "std.xlsx")
  standards_template(f)
  f
}

test_that("an install writes the file and keeps the one it replaces as .prev", {
  skip_on_cran()
  home <- home_for_test()
  f1 <- good_std()
  suppressMessages(setup_tflplanner(standards = f1))
  f <- .standards_file(home)
  expect_true(file.exists(f))
  expect_false(file.exists(paste0(f, ".prev")))
  f2 <- good_std()
  s <- .builtin_standards()
  s$about$value[s$about$key == "version"] <- "9.9"
  writexl::write_xlsx(s, f2)
  suppressMessages(setup_tflplanner(standards = f2))
  expect_identical(.standards_in_use(home)$text,
                   sprintf("%s 9.9 (%s)", s$about$value[s$about$key == "name"], f))
  expect_true(file.exists(paste0(f, ".prev")))
  expect_identical(length(list.files(dirname(f), all.files = TRUE, no.. = TRUE)), 2L)
  # swapped back
  restore_previous_standards(home)
  expect_false(identical(company_standards(home)$about$value[2], "9.9"))
  expect_true(file.exists(paste0(f, ".prev")))
})

test_that("a failed install leaves the old file as it was", {
  skip_on_cran()
  home <- home_for_test()
  suppressMessages(setup_tflplanner(standards = good_std()))
  f <- .standards_file(home)
  before <- unname(tools::md5sum(f))
  bad <- file.path(withr_tempdir(), "bad.xlsx")
  writexl::write_xlsx(list(statistics = data.frame(key = "n")), bad)
  expect_error(setup_tflplanner(standards = bad), "lacks column")
  expect_error(.install_standards_file(bad, f), "do not read")
  expect_error(.install_standards_file(file.path(tempdir(), "none.xlsx"), f),
               "not written")
  expect_identical(unname(tools::md5sum(f)), before)
  expect_false(file.exists(paste0(f, ".prev")))
})

test_that("back to the built-in moves the file to .prev", {
  skip_on_cran()
  home <- home_for_test()
  suppressMessages(setup_tflplanner(standards = good_std()))
  f <- .standards_file(home)
  suppressMessages(setup_tflplanner(standards = "builtin"))
  expect_false(file.exists(f))
  expect_true(file.exists(paste0(f, ".prev")))
  restore_previous_standards(home)
  expect_true(file.exists(f))
  expect_error(restore_previous_standards(home = tempfile()), "no previous")
})

test_that("remember_toc_map keeps the file it replaces as .prev", {
  skip_on_cran()
  home <- home_for_test()
  remember_toc_map(list(note = "Remark"), home = home)
  f <- .standards_file(home)
  expect_false(file.exists(paste0(f, ".prev")))
  remember_toc_map(list(note = "Memo"), home = home)
  expect_true(file.exists(paste0(f, ".prev")))
  expect_identical(toc_map_for("Memo", company_standards(home)$toc_map)$note, "Memo")
})

test_that("the settings block says when the workbook does not read", {
  skip_on_cran()
  home <- home_for_test()
  expect_null(.standards_in_use(home)$text)
  f <- .standards_file(home)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  writeLines("not a workbook", f)
  x <- .standards_in_use(home)
  expect_null(x$text)
  expect_true(nzchar(x$error))
})

test_that("an unknown sheet name is warned about, not ignored", {
  skip_on_cran()
  home_for_test()
  s <- .builtin_standards()
  names(s)[names(s) == "statistics"] <- "statistcs"
  f <- file.path(withr_tempdir(), "typo.xlsx")
  writexl::write_xlsx(c(list(`_README` = data.frame(a = 1)), s), f)
  expect_warning(read_standards(f), "statistcs.*Known sheets")
  g <- good_std()
  expect_no_warning(read_standards(g))
})

test_that("remember_toc_map refuses to rewrite a workbook with content it would drop", {
  skip_on_cran()
  home <- home_for_test()
  suppressMessages(setup_tflplanner(standards = good_std()))
  f <- .standards_file(home)
  s <- suppressWarnings(read_standards(f))
  # an extra sheet
  writexl::write_xlsx(c(s, list(notes = data.frame(a = "keep me"))), f)
  before <- unname(tools::md5sum(f))
  expect_error(remember_toc_map(list(note = "Memo"), home = home), "not remembered")
  expect_identical(unname(tools::md5sum(f)), before)
  expect_false(file.exists(paste0(f, ".prev")))
  # an extra column in a known sheet
  s$about$comment <- "mine"
  writexl::write_xlsx(s, f)
  before <- unname(tools::md5sum(f))
  expect_error(remember_toc_map(list(note = "Memo"), home = home), "not remembered")
  expect_identical(unname(tools::md5sum(f)), before)
  expect_false(file.exists(paste0(f, ".prev")))
})

test_that("remember_toc_map still works on a plain installed workbook", {
  skip_on_cran()
  home <- home_for_test()
  suppressMessages(setup_tflplanner(standards = good_std()))
  f <- .standards_file(home)
  expect_length(.standards_would_lose(f), 0L)
  expect_no_error(remember_toc_map(list(note = "Memo"), home = home))
  expect_true(file.exists(paste0(f, ".prev")))
  expect_identical(toc_map_for("Memo", company_standards(home)$toc_map)$note, "Memo")
})

test_that("a broken current file does not replace the valid .prev", {
  skip_on_cran()
  home <- home_for_test()
  suppressMessages(setup_tflplanner(standards = good_std()))
  f <- .standards_file(home)
  suppressMessages(setup_tflplanner(standards = good_std()))
  prev <- paste0(f, ".prev")
  expect_true(file.exists(prev))
  prev_md5 <- unname(tools::md5sum(prev))
  broken <- file.path(withr_tempdir(), "bad.xlsx")
  writexl::write_xlsx(list(statistics = data.frame(key = "n")), broken)
  # back to the built-in over a broken file
  file.copy(broken, f, overwrite = TRUE)
  suppressWarnings(suppressMessages(setup_tflplanner(standards = "builtin")))
  expect_false(file.exists(f))
  expect_identical(unname(tools::md5sum(prev)), prev_md5)
  expect_true(file.exists(paste0(f, ".broken")))
  expect_true(.standards_reads(prev))
  unlink(paste0(f, ".broken"))
  # an install over a broken file
  file.copy(broken, f, overwrite = TRUE)
  expect_warning(suppressMessages(setup_tflplanner(standards = good_std())), "did not read")
  expect_true(file.exists(f))
  expect_identical(unname(tools::md5sum(prev)), prev_md5)
  expect_true(file.exists(paste0(f, ".broken")))
})
