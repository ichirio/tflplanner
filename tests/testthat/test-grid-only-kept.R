# What only the sheet grids can set on a report (tflplanner#1513, step 8): a
# report whose file has each of those settings is opened, other things are
# changed through the forms, and saved: each setting is still in the file with
# its own words, and in the program.  (The report sheet's `treatment` is not
# here: a report's file no longer takes it.)

# the report file's lines with each setting, and its line of the TOC
grid_only_files <- function(dir, id) {
  f <- file.path(dir, "spec", "outputs", paste0(id, ".yml"))
  x <- readLines(f, encoding = "UTF-8")
  end <- grep("^      split: group_safe$", x)
  x <- append(x, c(
    "  - plan_col_header:",
    "      header:",
    "        - {line: '1', cols: .values, text: '{col}', border_top: double}",
    "  - plan_style:",
    "      font_size_half_points: 16",
    "  - plan_footnotes:",
    "      footnotes: A note of the content"), after = end)
  x <- sub("^  - table_plan:$", "  - rework: {source: ard, object: ard_dm}\n  - table_plan:", x)
  x <- sub("^  - plan_cells:$", "  - plan_cells:\n      ? \"SEX\\\\rtabulate\"\n      : {n (%): '{n} ({p}%)'}", x)
  x <- x[seq_len(grep("^page:$", x) - 1L)]
  line <- function(band, word) c(paste0("  ", band, ":"),
                                 paste0("    '2': {left: ", word, ", row_height_twips: 377}"))
  x <- c(x,
         "page:",
         "  header:",
         "    first:",
         "      '2': {left: Own header, row_height_twips: 377}",
         line("footer", "Own footer"), line("titles", "Own titles"),
         "  footnotes:",
         "    '1': {left: SD = Standard Deviation.}",
         "    '2': {left: Own footnotes, row_height_twips: 377}",
         "  rtf_titles: {row_height_twips: 333, font_size_half_points: 22}",
         "  rtf_footnotes: {font_size_half_points: 14}",
         "  rtf_tables: {page_break: false, space_before: 2, first_rows: 5, cont_title: (continued)}",
         "note: my remark")
  writeLines(x, f, useBytes = TRUE)
  toc <- file.path(dir, "spec", "toc.yml")
  y <- readLines(toc, encoding = "UTF-8")
  i <- grep(paste0("id: ", id, "$"), y)
  y <- append(y, c("    file: my-demog.rtf", "    program: my_demog.R"), after = i)
  writeLines(y, toc, useBytes = TRUE)
}

# each setting, as the files of the study say it
grid_only_said <- function(dir, id) {
  y <- yaml::read_yaml(file.path(dir, "spec", "outputs", paste0(id, ".yml")))
  e <- Filter(function(e) identical(e$id, id), yaml::read_yaml(file.path(dir, "spec", "toc.yml"))$outputs)[[1L]]
  item <- function(fn) Find(function(it) identical(names(it), fn), y$content)[[fn]]
  list(file = e$file, program = e$program,
       title_font_size = y$page$rtf_titles$font_size_half_points,
       footnote_font_size = y$page$rtf_footnotes$font_size_half_points,
       table_font_size = item("plan_style")$font_size_half_points,
       page_break = y$page$rtf_tables$page_break, space_before = y$page$rtf_tables$space_before,
       first_rows = y$page$rtf_tables$first_rows, cont_title = y$page$rtf_tables$cont_title,
       header_row_height = y$page$header$first[["2"]]$row_height_twips,
       footer_row_height = y$page$footer[["2"]]$row_height_twips,
       titles_row_height = y$page$titles[["2"]]$row_height_twips,
       footnotes_row_height = y$page$footnotes[["2"]]$row_height_twips,
       page_more = y$page$rtf_titles$row_height_twips,
       border_top = item("plan_col_header")$header[[1L]]$border_top,
       context = item("plan_cells")[["SEX\rtabulate"]],
       content_more = item("plan_footnotes")$footnotes,
       ard_object = item("rework")$object, note = y$note)
}

grid_only_program <- c("Output     : T-14-1-1C (table) -> output/tfl/my-demog.rtf",
                       "programs/tfl/my_demog.R", "font_size_half_points = 22", "font_size_half_points = 14",
                       "font_size_half_points = 16", "page_break = FALSE", "space_before = 2",
                       "first_rows = 5", "cont_title = \"(continued)\"", "row_height_twips = 377",
                       "row_height_twips = 333", "~border_top", "\"double\"", "SEX\\rtabulate",
                       "A note of the content", "ard_dm <- readRDS")

test_that("what only the grids can set is kept when the forms change the report and it is saved", {
  skip_on_cran()
  home <- withr_tempdir()
  old <- options(tflplanner.home = home)
  on.exit(options(old), add = TRUE)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  id <- "T-14-1-1C"
  grid_only_files(s$path, id)
  # (the files were written outside the app: taken in)
  s <- suppressMessages(reload_from_spec("SAMPLE-01", home = home))
  was <- grid_only_said(s$path, id)
  expect_false(any(vapply(was, is.null, NA)))
  has <- function(p) {
    code <- paste(program_code(p, id), collapse = "\n")
    grid_only_program[!vapply(grid_only_program, grepl, NA, x = code, fixed = TRUE)]
  }
  expect_identical(has(s$planner), character())
  # one edit of each form, each saved and read again
  edits <- list(
    description = function(p) .set_report_description(p, id, "Another description"),
    rework = function(p) set_report_process_code(p, id, "data <- data[data$n > 0, ]"),
    page_line = function(p) set_page_line(p, id, "footnotes", "1", left = "Another footnote"),
    page_arg = function(p) set_page_arg(p, id, "rtf_page", "margin_top_in", "1"),
    card = function(p) .spec_set_items(p, id, list(list(fn = "plan_paginate_rows",
                                                        args = list(max_rows = 20L, split = "group_safe"), k = 1L))))
  for (e in names(edits)) {
    s$planner <- edits[[e]](s$planner)
    s <- suppressMessages(save_study(s, home = home))
    s <- suppressMessages(open_study("SAMPLE-01", home = home))
    now <- grid_only_said(s$path, id)
    for (k in names(was)) expect_identical(now[[k]], was[[k]], label = paste(k, "after", e))
    expect_identical(has(s$planner), character(), label = paste("the program after", e))
  }
  # (the edits did reach the file)
  y <- yaml::read_yaml(file.path(s$path, "spec", "outputs", paste0(id, ".yml")))
  expect_identical(y$label, "Another description")
  expect_identical(y$page$footnotes[["1"]]$left, "Another footnote")
})
