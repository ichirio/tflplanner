# The builder's preview of a table in a study with a spec (#964): the report
# resolved -- its template chain and the study's copy of its series -- not
# the sheets, which hold reports only since tflspec#1078.  So the study's
# look (the series' stub, cells, blanks, column header) is in the preview.

pv_table_planner <- function(id = "T-DM") {
  p <- with_plan(add_output(new_planner(), id, type = "table"), id, cols = "TRT01A")
  .spec_set_item(p, id, "table_plan", list(cols = "TRT01A", rows = list(group = "variable")))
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
  # (row_label); no stub of its own: the series' style_table has it
  p <- add_preset(pv_table_planner(), "T-DM", "Arm / (N=n)")
  hd <- .builder_args(builder_items(p, "T-DM"), "plan_col_header")$header
  expect_true("row_label" %in% unlist(lapply(hd, `[[`, "cols")))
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
  # the series' cells: a count and its percent, {n} ({p:.1f%}), aligned
  # (style_table's align_count_pct pads the count and the percent to
  # their widths with no-break spaces: " 53 (61.6)", "  8  (9.3)")
  cells <- unlist(lapply(pages[[1]]$data[-1L], as.character))
  expect_true(any(grepl("^[ \u00a0]*[0-9]+[ \u00a0]+[(][0-9]+[.][0-9][)]$", cells)))
  h <- as.character(preview_html(pages))
  expect_match(h, "<table class=\"rp-pv")
  # an edit not saved yet: the same look
  q <- .spec_set_item(s$planner, "T-DM", "plan_col_header", list(header = list(
    list(line = "1", cols = "row_label", text = "Parameter"),
    list(line = "1", cols = ".values", span = "each", text = "{col}"))))
  pages <- preview_pages(q, "T-DM", data)
  expect_identical(names(pages[[1]]$data)[1L], "row_label")
  expect_true("Parameter" %in% unlist(pages[[1]]$col_header))
})

test_that(".header_asks_n() reads the column header of the study's copy of its series (#964)", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(new_study("PV2", planner = pv_table_planner("T1")))
  expect_identical(nrow(sheet_rows(s$planner, "col_header", "T1")), 0L)
  # the test series' style_table shows "(N={n})" under each arm (its
  # built-in look since tflspec#1117): the report asks N
  expect_true(.header_asks_n(s$planner, "T1"))
  # the study's copy says its header without {n}: the report takes it
  f <- file.path(.series_copy_root(s$path), test_series, "templates", "style_table.yml")
  x <- readLines(f, encoding = "UTF-8")
  expect_true(any(grepl("(N={n})", x, fixed = TRUE)))
  writeLines(gsub("(N={n})", "Total", x, fixed = TRUE), f, useBytes = TRUE)
  expect_false(.header_asks_n(s$planner, "T1"))
  # the report's own header, with {n}, over it
  q <- .spec_set_item(s$planner, "T1", "plan_col_header", list(header = list(
    list(line = "1", cols = "row_label"),
    list(line = "1", cols = ".values", span = "each", text = "{col} (N={n})"))))
  expect_true(.header_asks_n(q, "T1"))
  # the report's own header, with no {n}, over it
  q <- .spec_set_item(s$planner, "T1", "plan_col_header", list(header = list(
    list(line = "1", cols = "row_label"),
    list(line = "1", cols = ".values", span = "each", text = "{col}"))))
  expect_false(.header_asks_n(q, "T1"))
  # no spec: the sheets alone, which hold no study row
  r <- s$planner
  r$spec <- NULL
  expect_false(.header_asks_n(r, "T1"))
})

test_that("the preview page takes a fixed width, not max-content (Chromium: 1e6 px)", {
  src <- paste(deparse(.page_sample_html), collapse = "\n")
  expect_false(grepl("width: max-content", src, fixed = TRUE))
  expect_match(src, ".rp-page.rp-landscape { width: 60rem; }", fixed = TRUE)
  expect_match(src, ".rp-page.rp-portrait { width: 46rem; }", fixed = TRUE)
})
