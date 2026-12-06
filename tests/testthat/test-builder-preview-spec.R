# The builder's preview of a table in a study with a spec (#964): the report
# resolved -- its template chain and the study's copy of its series -- not
# the sheets, which hold reports only since tflspec#1078.  So the study's
# look (the series' stub, cells, blanks, column header) is in the preview.

pv_table_planner <- function(id = "T-DM") {
  p <- add_output(new_planner(), id, type = "table")
  set_sheet_rows(p, "tables", id, data.frame(cols = "TRT01A", rows = "group = variable"))
}

pv_ard <- function() {
  cards::ard_stack(
    cards::ADSL, .by = TRT01A,
    cards::ard_continuous(variables = AGE),
    cards::ard_categorical(variables = c(SEX, RACE)),
    .total_n = TRUE)
}

test_that("a study's preview has its series' stub: a preset header naming row_label previews (#964)", {
  skip_on_cran()
  local_home()
  # the report's own header, a preset that names the stub's column
  # (row_label); no stub of its own: the series' standard_table has it
  p <- add_preset(pv_table_planner(), "T-DM", "Arm / (N=n)")
  expect_true("row_label" %in% sheet_rows(p, "col_header", "T-DM")$cols)
  expect_identical(nrow(sheet_rows(p, "layout", "T-DM")), 0L)
  s <- suppressMessages(new_study("PV1", planner = p))
  expect_false(is.null(.code_spec(s$planner)))
  data <- rtfreporter::normalize_ard(pv_ard())
  pages <- preview_pages(s$planner, "T-DM", data)
  expect_s3_class(pages[[1]], "rtftable")
  # the series' stub, plan_stub(name = row_label)
  expect_identical(names(pages[[1]]$data)[1L], "row_label")
  # its blanks between the groups (SEX, RACE)
  expect_gt(length(attr(pages[[1]]$data, "rtf_blank_rows") %||% pages[[1]]$blank_rows), 0L)
  # the preset's lines
  expect_true("Characteristic" %in% unlist(pages[[1]]$col_header))
  # the series' cells: a count and its percent, {n} ({p:.1f%})
  cells <- unlist(lapply(pages[[1]]$data[-1L], as.character))
  expect_true(any(grepl("^[0-9]+ [(][0-9]+[.][0-9][)]$", cells)))
  h <- as.character(preview_html(pages))
  expect_match(h, "<table class=\"rp-pv")
  # a view ahead of its spec (an edit not saved yet): bridged, the same look
  q <- set_sheet_rows(s$planner, "col_header", "T-DM", data.frame(
    line = c("1", "1"), cols = c("row_label", ".values"), span = c(NA, "each"),
    text = c("Parameter", "{col}")))
  pages <- preview_pages(q, "T-DM", data)
  expect_identical(names(pages[[1]]$data)[1L], "row_label")
  expect_true("Parameter" %in% unlist(pages[[1]]$col_header))
})

test_that(".header_asks_n() reads the column header of the study's copy of its series (#964)", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(new_study("PV2", planner = pv_table_planner("T1")))
  expect_identical(nrow(sheet_rows(s$planner, "col_header", "T1")), 0L)
  # the test series' standard_table has no column header: no N
  expect_false(.header_asks_n(s$planner, "T1"))
  # the study's copy says one with {n}: the report takes it
  f <- file.path(.series_copy_root(s$path), test_series, "templates", "standard_table.yml")
  writeLines(c(readLines(f, encoding = "UTF-8"),
               "  - id: col_header",
               "    plan_col_header:",
               "      lines:",
               "        - {row_label: \"\", .values: \"{col}\"}",
               "        - {row_label: Characteristic, .values: \"(N={n})\"}"),
             f, useBytes = TRUE)
  expect_true(.header_asks_n(s$planner, "T1"))
  # the report's own header, with no {n}, over it
  q <- set_sheet_rows(s$planner, "col_header", "T1", data.frame(
    line = c("1", "1"), cols = c("row_label", ".values"), span = c(NA, "each"),
    text = c(NA, "{col}")))
  expect_false(.header_asks_n(q, "T1"))
  # no spec: the sheets alone, which hold no study row
  r <- s$planner
  r$spec <- NULL
  expect_false(.header_asks_n(r, "T1"))
})

test_that("the page sample's lines are the study's copy of its series' (not the sheets), landscape by default (#964)", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(new_study("PV3", planner = pv_table_planner("T1")))
  f <- file.path(.series_copy_root(s$path), test_series, "templates", "standard.yml")
  x <- readLines(f, encoding = "UTF-8")
  expect_true(any(grepl("{COMPANY}", x, fixed = TRUE)))
  x <- sub("{left: \"{COMPANY}\", right: \"{STATUS}\"}",
           "{left: \"Series header ZZ\", right: \"Series right ZZ\"}", x, fixed = TRUE)
  writeLines(x, f, useBytes = TRUE)
  h <- as.character(.page_sample_html(s$planner, "T1", "PV3", htmltools::div("BODY")))
  expect_match(h, "Series header ZZ", fixed = TRUE)
  expect_match(h, "Series right ZZ", fixed = TRUE)
  # the series' footer line, the program's name filled
  expect_match(h, "rp-page-line foot", fixed = TRUE)
  # the series says no orientation: rtfreporter's default, landscape
  expect_false(any(grepl("orientation", x)))
  expect_match(h, "class=\"rp-page rp-landscape\"", fixed = TRUE)
  expect_false(grepl("rp-portrait\"", h))
  # a page that writes portrait is portrait, and has a definite width
  writeLines(sub("page:", "page:\n  rtf_page: {orientation: portrait}", x, fixed = TRUE), f, useBytes = TRUE)
  h <- as.character(.page_sample_html(s$planner, "T1", "PV3", htmltools::div("BODY")))
  expect_match(h, "class=\"rp-page rp-portrait\"", fixed = TRUE)
  expect_match(h, ".rp-page.rp-landscape { width: ", fixed = TRUE)
  expect_false(grepl("max-content", h, fixed = TRUE))
})

test_that("a view with no spec: the page sample is landscape unless the sheets say portrait", {
  p <- add_output(new_planner(), "T1")
  h <- as.character(.page_sample_html(p, "T1", "S-01", htmltools::div("BODY")))
  expect_match(h, "rp-page rp-landscape", fixed = TRUE)
  expect_true(.preview_landscape(p, "T1"))
  p <- set_sheet_rows(p, "page", "T1", data.frame(orientation = "portrait"))
  expect_false(.preview_landscape(p, "T1"))
})
