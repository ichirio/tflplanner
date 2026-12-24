# Basic tests of rows whose behaviour is built: 1-6-4-1, 1-4-4-1, 2-3-2,
# 2-4-1-2, 3-14-5-5 / 3-14-6.  The bundled sample study, labelled values.

rg_home <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  home
}
rg_sample <- function(env = parent.frame()) {
  home <- rg_home(env)
  suppressMessages(sample_study_copy(home))
}
rg_yaml <- function(s, rel) yaml::read_yaml(file.path(s$path, rel))

test_that("1-6-4-1: {OUTPUT_POPULATION} is a field of the Page step's report information, the default label greyed when it is empty", {
  skip_on_cran()
  p <- rg_sample()$planner
  step <- .step_no("data")
  # a report with no value of its own (T-14-1-1C, set SAF): the label of its
  # analysis set is the placeholder
  h <- as.character(.page_form_ui(p, "T-14-1-1C", identity))
  expect_match(h, "{OUTPUT_POPULATION}", fixed = TRUE)
  ph <- regmatches(h, gregexpr('placeholder="[^"]*"', h))[[1L]]
  expect_identical(grep("analysis set", ph, value = TRUE),
                   sprintf('placeholder="(blank: step %s&#39;s analysis set, Safety Analysis Set)"', step))
  # in Japanese the card is "帳票の情報と差し込む値"
  hj <- as.character(.page_form_ui(p, "T-14-1-1C", function(x) tr(x, "ja")))
  expect_match(hj, "帳票の情報と差し込む値", fixed = TRUE)
  # a report with a value of its own (T-14-1-1): the value is in the field
  h1 <- as.character(.page_form_ui(p, "T-14-1-1", identity))
  expect_match(h1, 'value="Safety Analysis Set"', fixed = TRUE)
})

test_that("1-4-4-1: the font and size for all reports go to the rtf_style of the series' page style", {
  skip_on_cran()
  p <- rg_sample()$planner
  q <- set_study_settings(p, font = "Courier New", font_size = 10)
  e <- q$style_edits[["tflspec_v1/page_standard"]]
  # the size: rtf_style, in half points
  expect_identical(e$rtf_style$font_size_half_points, 20L)
  # the font: the sample's page style says rtf_style: font, so it goes there
  # (a series whose page style has no rtf_style font gets rtf_document's
  # font_table instead, R/tokens.R)
  expect_identical(e$rtf_style$font, "Courier New")
  expect_null(e$rtf_document$font_table)
  expect_identical(study_settings(q)[["font_size"]], "10")
  # nothing is written into the spec's files before the save
  expect_identical(q$spec$text, p$spec$text)
})

test_that("2-3-2: a report added and saved names its kind's page style and look style in template: name:", {
  skip_on_cran()
  s <- rg_sample()
  p <- add_output(s$planner, "T-ZZ-1", "A table")
  p <- add_output(p, "L-ZZ-1", "A listing", type = "listing")
  p <- add_output(p, "F-ZZ-1", "A figure", type = "figure")
  s$planner <- p
  s <- suppressMessages(save_study(s))
  nm <- function(id) unlist(rg_yaml(s, file.path("spec", "outputs", paste0(id, ".yml")))$template$name)
  expect_identical(nm("T-ZZ-1"), c("tflspec_v1/page_standard", "tflspec_v1/style_table"))
  expect_identical(nm("L-ZZ-1"), "tflspec_v1/page_standard")
  expect_identical(nm("F-ZZ-1"), c("tflspec_v1/page_standard", "tflspec_v1/style_figure"))
})

test_that("2-4-1-2: a template with only name: is in the Add dialog's list, under Other", {
  skip_on_cran()
  s <- rg_sample()
  writeLines("name: empty_one", file.path(s$path, "spec", "series", "tflspec_v1", "templates", "empty_one.yml"))
  rows <- .tpl_tree_rows(s$path)
  expect_true("tflspec_v1/empty_one" %in% rows$name)
  tb <- .tpl_tree("table", rows)
  expect_identical(tb$group[tb$name == "tflspec_v1/empty_one"], "other")
  h <- as.character(.tpl_tree_input("x", "Template", tb, "table", identity, function(n) ""))
  expect_match(h, "empty_one", fixed = TRUE)
  expect_match(h, '<optgroup label="Other">', fixed = TRUE)
})

test_that("3-14-5-5, 3-14-6: set_page_arg() and set_page_line() with \"@series/name\" write the study's copy of the series on save; the reports' files stay", {
  skip_on_cran()
  s <- rg_sample()
  out_dir <- file.path(s$path, "spec", "outputs")
  before <- tools::md5sum(list.files(out_dir, full.names = TRUE))
  copy <- file.path(s$path, "spec", "series", "tflspec_v1", "templates", "page_small.yml")
  target <- "@tflspec_v1/page_small"
  p <- set_page_arg(s$planner, target, "rtf_page", "margin_left_in", "0.6")
  p <- set_page_line(p, target, "header", "first:1", left = "ACME Pharma", right = "DRAFT")
  # read back through the target
  expect_identical(page_arg(p, target, "rtf_page", "margin_left_in"), "0.6")
  expect_identical(page_lines(p, target, "header")$left[1L], "ACME Pharma")
  # not written before the save
  expect_false(any(grepl("ACME Pharma", readLines(copy))))
  s$planner <- p
  s <- suppressMessages(save_study(s))
  y <- yaml::read_yaml(copy)
  expect_identical(y$page$rtf_page$margin_left_in, 0.6)
  expect_true(any(grepl("ACME Pharma", readLines(copy))))
  # the reports' files stay as they were
  expect_identical(tools::md5sum(list.files(out_dir, full.names = TRUE)), before)
})
