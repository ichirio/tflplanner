# A study that copies two template series (#1556): it opens, saves and works, each
# report with its own template's series (.report_series()); what names no series is
# said, never guessed (canon 12-04).  And the sample study made with one more
# series (#1553).

test_that("a study of two series is made, saved, opened and saved again", {
  s <- two_series_study(look = TRUE)
  expect_setequal(basename(list.dirs(.series_copy_root(s$path), recursive = FALSE)), c("acme_v1", "tflspec_v1"))
  o <- open_study(s$path)
  expect_identical(o$planner$outputs$output_id, s$planner$outputs$output_id)
  expect_true(file.exists(file.path(s$path, "programs", "tfl", report_info(s$planner, "T-1")$program)))
  expect_no_error(suppressMessages(save_study(o)))
  # each report's series is its template's; the study's is not one
  expect_identical(.report_series(o$planner, "T-1"), "tflspec_v1")
  expect_error(.report_series(o$planner), "several series (acme_v1, tflspec_v1)", fixed = TRUE)
})

test_that("a report of the second series is added by R, saved, opened: its program has its series' page", {
  s <- two_series_study(look = TRUE)
  p <- add_output(s$planner, "T-2", "Acme demographics", template = list(name = "acme_v1/t_acme_dm", continuous = "AGE"))
  expect_identical(.report_series(p, "T-2"), "acme_v1")
  s$planner <- p
  s <- suppressMessages(save_study(s))
  o <- open_study(s$path)
  expect_identical(.report_series(o$planner, "T-2"), "acme_v1")
  prog <- function(id) paste(readLines(file.path(s$path, "programs", "tfl", report_info(o$planner, id)$program),
                                       encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_match(prog("T-2"), "\"Arial\"", fixed = TRUE)
  expect_match(prog("T-2"), "ACME {COMPANY}", fixed = TRUE)
  expect_match(prog("T-1"), "\"Courier New\"", fixed = TRUE)
  expect_no_match(prog("T-1"), "ACME", fixed = TRUE)
  setup <- paste(readLines(file.path(s$path, "programs", "study_setup.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_no_match(setup, "header_page_standard|rtfreporter.font")
  # the page tab: its own series' styles and lines
  sp <- .pgs_spec(o$planner)
  expect_identical(.pgs_arg(sp, "T-2", "rtf_style", "font")$value, "Arial")
  hd <- .pgs_lines(sp, "T-2", "header")
  expect_true(any(grepl("ACME", hd$left)))
  expect_identical(names(.pgs_style_names_all(sp)), c("acme_v1", "tflspec_v1"))
  # the builder's cells and defaults of the page sheets, by the report
  expect_true(any(grepl("ACME", inherited_rows(o$planner, "header", "T-2")$left)))
  expect_false(any(grepl("ACME", inherited_rows(o$planner, "header", "T-1")$left)))
  expect_true(length(.cells_study(o$planner, "acme_v1")) > 0L)
})

test_that("a report with no template in a study of two series is said, nothing added", {
  s <- two_series_study()
  expect_error(add_output(s$planner, "T-3", "No template"),
               "name the template of T-3 with its series", fixed = TRUE)
})

test_that("what is asked of the whole study works when the series say the same, else says why", {
  same <- two_series_study()$planner
  expect_true(.study_header_says(same, "OUTPUT_TITLE"))
  expect_type(toc_title_offset(same), "integer")
  diff <- two_series_study(look = TRUE)$planner
  expect_error(.study_header_says(diff, "OUTPUT_TITLE"), "The study's series acme_v1, tflspec_v1 have different page headers",
               fixed = TRUE)
  # the Study tab's cells: a line, no error
  expect_match(as.character(.cells_std_ui(diff)), "Each series its own: acme_v1, tflspec_v1", fixed = TRUE)
  expect_error(copy_company_cells(diff), class = "tflplanner_several_series")
  # the check reads it
  expect_s3_class(suppressMessages(.review_planner(diff)), "data.frame")
})

test_that("the code templates of a report's program are its own series'", {
  s <- two_series_study()
  g <- file.path(.series_copy_root(s$path), "acme_v1", "code_templates.yml")
  x <- tflspec::tfl_read_code_templates(g)
  x$code[1L] <- paste0("# Acme\n", x$code[1L])
  tflspec::tfl_write_code_templates(x, g)
  .use_study(s$path)
  p <- add_output(s$planner, "T-2", "Acme demographics", template = list(name = "acme_v1/t_acme_dm", continuous = "AGE"))
  expect_identical(.report_part_series(p, "T-2"), "acme_v1")
  expect_match(.report_standards("acme_v1")$code_templates$code[1L], "# Acme", fixed = TRUE)
  expect_no_match(.report_standards("tflspec_v1")$code_templates$code[1L], "# Acme", fixed = TRUE)
  expect_error(code_templates(), "Keep code_templates.yml the same in both series", fixed = TRUE)
  s$planner <- p
  expect_no_error(suppressMessages(save_study(s)))
})

test_that("one series: .report_series() is the study's, whatever the report names", {
  home <- local_home()
  s <- new_study("ONE")
  expect_identical(.report_series(s$planner), "tflspec_v1")
  p <- add_output(s$planner, "T-1", "No template")
  expect_identical(.report_series(p, "T-1"), "tflspec_v1")
})

test_that("the sample with one more series: its results stay current; a series that differs is said, no study left", {
  acme_series(local_home())
  s <- suppressMessages(tflplanner::create_sample_study(run = TRUE, series = "acme_v1"))
  expect_setequal(.root_series(s$path), c("acme_v1", "tflspec_v1"))
  st <- study_status(s)
  expect_true(all(st$state %in% "current" | st$status %in% "current"))
  one <- file.path(studies_root(), "X1")
  f <- file.path(.home_series_dir(), "acme_v1", "ard_statistics.yml")
  y <- tflspec::tfl_read_ard_statistics(f)
  y$fmt[match("mean", y$statistic)] <- "3"
  tflspec::tfl_write_ard_statistics(y, f)
  e <- expect_error(suppressMessages(tflplanner::create_sample_study(run = FALSE, study_id = "X1", series = "acme_v1")),
                    "Keep ard_statistics.yml the same in both series", fixed = TRUE)
  expect_s3_class(e, "tflspec_series_differ")
  expect_false(dir.exists(one))
})
