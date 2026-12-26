# A study on a company series that is not tflspec_v1: its new study takes
# the series' tokens (options.yml `tokens:`), and its figure request's
# likely templates are the series' own.  The series is made here from a
# copy of tflspec_v1, renamed (no tflspec_v1 name left in it), its tokens
# its own.
# spec: tflplanner 1-2-2, 6-3-1, 6-3-3, 6-3-3-2, 6-3-3-4 (tfl_dev d163fae); tflspec SR0341

skip_on_cran()

# The series co_test under `root` (a folder of series), tflspec_v1 renamed
co_series <- function(root, rename = character(), drop = character()) {
  to <- file.path(root, "co_test")
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  file.copy(tflspec::tfl_series_dir("tflspec_v1"), root, recursive = TRUE)
  file.rename(file.path(root, "tflspec_v1"), to)
  for (f in list.files(to, pattern = "[.]ya?ml$", recursive = TRUE, full.names = TRUE)) {
    x <- readLines(f, encoding = "UTF-8", warn = FALSE)
    writeLines(gsub("tflspec_v1", "co_test", x, fixed = TRUE), f, useBytes = TRUE)
  }
  writeLines("tokens: {COMPANY: Co Test Inc., STATUS: CO DRAFT}", file.path(to, "options.yml"))
  # (a template of its own name, one it has not)
  for (nm in names(rename)) {
    for (f in list.files(to, pattern = "[.]ya?ml$", recursive = TRUE, full.names = TRUE)) {
      x <- readLines(f, encoding = "UTF-8", warn = FALSE)
      writeLines(gsub(paste0("\\b", nm, "\\b"), rename[[nm]], x, perl = TRUE), f, useBytes = TRUE)
    }
    file.rename(file.path(to, "templates", paste0(nm, ".yml")),
                file.path(to, "templates", paste0(rename[[nm]], ".yml")))
  }
  unlink(file.path(to, "templates", paste0(drop, ".yml")))
  to
}

co_adam <- function(d, x = c("adsl", "adtte")) {
  dir.create(file.path(d, "adam"), recursive = TRUE, showWarnings = FALSE)
  for (n in x) {
    df <- getExportedValue("tflspec", n)
    for (v in names(df)) if (is.factor(df[[v]])) df[[v]] <- as.character(df[[v]])
    haven::write_xpt(df, file.path(d, "adam", paste0(n, ".xpt")))
  }
}

co_tokens <- function(d) {
  yaml::read_yaml(file.path(d, "spec", "options.yml"))$tokens
}

test_that("tfl_ai_study_init(): the tokens of the study's copy of its series, never tflspec_v1's", {
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  withr::local_options(tflspec.series_dir = dirname(co_series(file.path(root, "series"))))
  # the copy first (the app's new AI study): its tokens
  a <- file.path(root, "A")
  co_adam(a, "adsl")
  suppressMessages(tfl_copy_templates(a, series = "co_test"))
  suppressMessages(tfl_ai_study_init(a, adam = "adam", study_id = "CO-A"))
  expect_identical(co_tokens(a), list(COMPANY = "Co Test Inc.", STATUS = "CO DRAFT"))
  # no copy yet (the copy is made after): none written, the copy's are read
  b <- file.path(root, "B")
  co_adam(b, "adsl")
  suppressMessages(tfl_ai_study_init(b, adam = "adam", study_id = "CO-B"))
  expect_null(co_tokens(b))
  suppressMessages(tfl_copy_templates(b, series = "co_test"))
  expect_identical(tflspec:::.study_series_tokens(file.path(b, "spec"))$COMPANY, "Co Test Inc.")
})

test_that("create_study(series = ): the series' tokens over the built-in default ones", {
  local_home()
  # (the series in a folder of its own, said by the option: not the
  # machine's home or series, whatever they hold)
  dir <- file.path(withr::local_tempdir(), "series")
  co_series(dir)
  withr::local_options(tflspec.series_dir = dir)
  s <- suppressMessages(create_study("CO-1", series = "co_test"))
  tk <- co_tokens(s$path)
  expect_identical(tk$COMPANY, "Co Test Inc.")
  expect_identical(tk$STATUS, "CO DRAFT")
  # (a token the series does not give: the company standards')
  expect_identical(tk$ANALYSIS_TYPE, "Final Analysis")
  # (study.yml says none of them: they are not the study's own words)
  expect_false(any(names(tk) %in% names(yaml::read_yaml(file.path(s$path, "study.yml"))$tokens)))
  expect_identical(study_token(s$planner, "COMPANY"), "Co Test Inc.")
})

test_that("a figure request on a company series: the likely templates are the study's series'", {
  skip_if_not_installed("haven")
  skip_if_not_installed("readxl")
  root <- withr::local_tempdir()
  withr::local_options(tflspec.series_dir = dirname(co_series(file.path(root, "series"))))
  d <- file.path(root, "S")
  co_adam(d, c("adsl", "adae", "adrs", "adlb", "adtte"))
  suppressMessages(tfl_copy_templates(d, series = "co_test"))
  suppressMessages(tfl_ai_study_init(d, adam = "adam", study_id = "CO-S"))
  ex <- system.file("ai", "example", package = "tflplanner")
  shell <- tfl_ai_read_shell(file.path(ex, "onco_toc_shell.xlsx"))
  r <- suppressMessages(tfl_ai_write_requests(unit = "toc", d, shell,
                                              tfl_ai_adam_summary(file.path(d, "adam"))))
  fig <- shell$toc$output_id[grepl("Kaplan|KM", shell$toc$title)]
  expect_true(length(fig) >= 1L)
  txt <- readLines(file.path(d, r$file[match(fig[1L], r$request)]), encoding = "UTF-8")
  likely <- grep(sprintf("^- %s: `", fig[1L]), txt, value = TRUE)
  expect_length(likely, 1L)
  expect_match(likely, "co_test/f_km", fixed = TRUE)
  expect_false(any(grepl("tflspec_v1", txt, fixed = TRUE)))
})

test_that("the kit's examples name the study's series' templates: one that fits, else <series>/<template>", {
  skip_if_not_installed("haven")
  skip_if_not_installed("readxl")
  root <- withr::local_tempdir()
  withr::local_options(tflspec.series_dir = dirname(co_series(file.path(root, "series"),
                                                              rename = c(t_summary = "co_summary"),
                                                              drop = c("t_shift", "t_lab_shift", "sample_shift_fn"))))
  d <- file.path(root, "S")
  co_adam(d, c("adsl", "adae", "adrs", "adlb", "adtte"))
  suppressMessages(tfl_copy_templates(d, series = "co_test"))
  suppressMessages(tfl_ai_study_init(d, adam = "adam", study_id = "CO-S"))
  ex <- system.file("ai", "example", package = "tflplanner")
  shell <- tfl_ai_read_shell(file.path(ex, "onco_toc_shell.xlsx"))
  suppressMessages(tfl_ai_write_requests(unit = "toc", d, shell, tfl_ai_adam_summary(file.path(d, "adam"))))
  .ai_instructions_spec(d)
  tpl <- .ai_templates_file_text(d)
  ins <- readLines(file.path(d, "ai", "instructions-table.md"), encoding = "UTF-8")
  expect_false(grepl("tflspec_v1", tpl, fixed = TRUE))
  expect_false(any(grepl("tflspec_v1", ins, fixed = TRUE)))
  expect_match(tpl, "name: co_test/co_summary", fixed = TRUE)
  expect_match(tpl, "name: co_test/t_hierarchy", fixed = TRUE)
  expect_match(tpl, "item: t_hierarchy", fixed = TRUE)
  expect_true(any(grepl("co_test/<template>", ins, fixed = TRUE)))
  expect_true(any(grepl("co_test/page_standard", ins, fixed = TRUE)))
})

test_that("a copyable example holds no placeholder: a block is written from a real template of the series", {
  skip_if_not_installed("haven")
  skip_if_not_installed("readxl")
  root <- withr::local_tempdir()
  # (a series with no t_summary, t_shift or f_km: its summary template
  # takes other arguments)
  withr::local_options(tflspec.series_dir = dirname(co_series(file.path(root, "series"), drop = c(
    "t_summary", "t_dm_baseline", "t_disposition", "sample_dm_rows", "t_shift", "t_lab_shift", "sample_shift_fn", "f_km", "f_km_fn"))))
  d <- file.path(root, "S")
  co_adam(d, c("adsl", "adae", "adrs", "adlb", "adtte", "advs"))
  suppressMessages(tfl_copy_templates(d, series = "co_test"))
  suppressMessages(tfl_ai_study_init(d, adam = "adam", study_id = "CO-S"))
  ex <- system.file("ai", "example", package = "tflplanner")
  shell <- tfl_ai_read_shell(file.path(ex, "onco_toc_shell.xlsx"))
  suppressMessages(tfl_ai_write_requests(unit = "toc", d, shell, tfl_ai_adam_summary(file.path(d, "adam"))))
  .ai_instructions_spec(d)
  writeLines(.ai_templates_file_text(d), file.path(d, "ai", "templates.md"), useBytes = TRUE)
  # every file the kit writes it in, and a chat request's template text
  txt <- c(lapply(file.path(d, "ai", c("templates.md", "instructions-table.md", "instructions-figure.md")),
                  function(f) paste(readLines(f, encoding = "UTF-8"), collapse = "\n")),
           list(.ai_templates_text("table", study_dir = d), .ai_templates_text("figure", study_dir = d)))
  for (x in txt) {
    expect_false(grepl("tflspec_v1", x, fixed = TRUE))
    l <- strsplit(x, "\n", fixed = TRUE)[[1]]
    inb <- cumsum(grepl("^ *```", l)) %% 2 == 1
    expect_false(any(grepl("<template>", l[inb], fixed = TRUE)))
    # (running text: the placeholder said what it is)
    if (grepl("co_test/<template>", x, fixed = TRUE)) expect_match(x, "a placeholder, not a template name", fixed = TRUE)
  }
  # the demographics example: a real template of the series, and
  # it passes the check
  tpl <- txt[[1]]
  dm <- regmatches(tpl, regexpr("(?s)```yaml\nid: T-14-1-1.*?```", tpl, perl = TRUE))
  nm <- sub(".*\n  name: co_test/([a-z_]+)\n.*", "\\1", dm)
  expect_true(file.exists(file.path(d, "spec", "series", "co_test", "templates", paste0(nm, ".yml"))))
  writeLines(sub("```$", "", sub("^```yaml\n", "", dm)), file.path(d, "spec", "outputs", "T-14-1-1.yml"))
  res <- tflspec::tfl_check_spec(d, output_id = "T-14-1-1")
  expect_identical(res$message[res$level == "error"], character())
})

test_that("a company series' demographics template: the kit says to take only the series' templates, and why (6-3-3-4, 6-3-3-2)", {
  skip_if_not_installed("haven")
  skip_if_not_installed("readxl")
  root <- withr::local_tempdir()
  withr::local_options(tflspec.series_dir = dirname(co_series(file.path(root, "series"))))
  d <- file.path(root, "S")
  co_adam(d, c("adsl", "adae", "adrs", "adlb", "adtte"))
  suppressMessages(tfl_copy_templates(d, series = "co_test"))
  suppressMessages(tfl_ai_study_init(d, adam = "adam", study_id = "CO-S"))
  ex <- system.file("ai", "example", package = "tflplanner")
  shell <- tfl_ai_read_shell(file.path(ex, "onco_toc_shell.xlsx"))
  suppressMessages(tfl_ai_write_requests(unit = "toc", d, shell, tfl_ai_adam_summary(file.path(d, "adam"))))
  .ai_instructions_spec(d)
  tpl <- .ai_templates_file_text(d)
  req <- .ai_templates_text("table", study_dir = d)
  ins <- paste(readLines(file.path(d, "ai", "instructions-table.md"), encoding = "UTF-8"), collapse = "\n")
  expect_match(tpl, "co_test/t_dm_baseline", fixed = TRUE)
  rule <- "Take a template only from the study's series (with the series it extends): there are no others."
  for (x in list(tpl, req)) {
    expect_match(gsub("\\s+", " ", x), rule, fixed = TRUE)
    expect_match(x, "`{where: template, item: <template>, why: <one sentence>}`", fixed = TRUE)
    expect_match(gsub("\\s+", " ", x), "Every template shows a value the data does not have as a 0 row", fixed = TRUE)
    expect_match(gsub("\\s+", " ", x), "A default (`= ...`) is what a report gets when it does not write the argument",
                 fixed = TRUE)
  }
  expect_match(gsub("\\s+", " ", ins), rule, fixed = TRUE)
  # only the series' templates are listed; another name is an error naming the series
  expect_false(grepl("- `demog`:", tpl, fixed = TRUE))
  expect_false(grepl("- `demog`:", req, fixed = TRUE))
  p <- .ai_check_template(list(name = "demog", population = "SAF"), "T-1", "table", d)
  expect_match(p$problem, "'demog' is not a template of the study's series co_test", fixed = TRUE, all = FALSE)
  p <- .ai_check_template(list(name = "co_test/t_dm_baseline", population = "SAF", by = "TRT01A"), "T-1", "table", d)
  expect_false(any(grepl("is not a template", p$problem, fixed = TRUE)))
})

test_that("the kit tells once where a denominator is chosen: the subjects tested a data row of its own, a laboratory shift the lab templates; the series' names", {
  skip_if_not_installed("haven")
  skip_if_not_installed("readxl")
  say <- function(ins) {
    at <- grep("For a percent of the", ins, fixed = TRUE)
    expect_length(at, 1L)
    paste(ins[at:(at + 5L)], collapse = " ")
  }
  run <- function(root, series) {
    d <- file.path(root, "S")
    co_adam(d, c("adsl", "adae", "adrs", "adlb", "adtte"))
    suppressMessages(tfl_copy_templates(d, series = series))
    suppressMessages(tfl_ai_study_init(d, adam = "adam", study_id = "CO-S"))
    ex <- system.file("ai", "example", package = "tflplanner")
    shell <- tfl_ai_read_shell(file.path(ex, "onco_toc_shell.xlsx"))
    suppressMessages(tfl_ai_write_requests(unit = "toc", d, shell, tfl_ai_adam_summary(file.path(d, "adam"))))
    .ai_instructions_spec(d)
    d
  }
  # the shipped series
  root <- withr::local_tempdir()
  d <- run(root, "tflspec_v1")
  ins <- readLines(file.path(d, "ai", "instructions-table.md"), encoding = "UTF-8")
  s <- say(ins)
  expect_match(s, "{id: lb_den, from: <the records>, distinct: [USUBJID, PARAMCD]}", fixed = TRUE)
  expect_match(s, "tflspec_v1/t_lab_shift` or `tflspec_v1/t_lab_shift_grade`", fixed = TRUE)
  lk <- .ai_templates_likely("Shift table of laboratory ALT, baseline to worst reference range", "table", study_dir = d)
  expect_true(any(grepl("t_lab_shift", unlist(lk), fixed = TRUE)))
  # a company's series: its own names, none of tflspec_v1's
  root2 <- withr::local_tempdir()
  withr::local_options(tflspec.series_dir = dirname(co_series(file.path(root2, "series"),
                                                              rename = c(t_lab_shift = "co_lab_shift"))))
  d2 <- run(root2, "co_test")
  ins2 <- readLines(file.path(d2, "ai", "instructions-table.md"), encoding = "UTF-8")
  s2 <- say(ins2)
  expect_match(s2, "co_test/co_lab_shift` or `co_test/t_lab_shift_grade`", fixed = TRUE)
  expect_false(grepl("tflspec_v1", s2, fixed = TRUE))
  lk2 <- .ai_templates_likely("Shift table of laboratory ALT, baseline to worst reference range", "table", study_dir = d2)
  expect_true(any(grepl("co_lab_shift", unlist(lk2), fixed = TRUE)))
})
