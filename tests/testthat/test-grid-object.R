# The grids of the content and page steps are drawn from the reports' SPEC
# objects and written into them (tflplanner#1513, step 8): every column of a
# grid, edited, saved and read again, holds the value.

grid_study <- function(env = parent.frame()) {
  home <- withr_tempdir(env = env)
  old <- options(tflplanner.home = home)
  withr::defer(options(old), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  list(home = home, s = s)
}

grid_saved <- function(g, p) {
  g$s$planner <- p
  g$s <- suppressMessages(save_study(g$s, home = g$home))
  g$s <- suppressMessages(open_study("SAMPLE-01", home = g$home))
  g
}

spec_bytes <- function(path) {
  f <- sort(list.files(file.path(path, "spec"), recursive = TRUE, full.names = TRUE))
  stats::setNames(unname(tools::md5sum(f)), sub(paste0(path, "/"), "", f, fixed = TRUE))
}

report_yaml <- function(g, id) {
  yaml::yaml.load(paste(readLines(file.path(g$s$path, "spec", "outputs", paste0(id, ".yml")),
                                  encoding = "UTF-8"), collapse = "\n"),
                  handlers = list(r = as.character, unset = function(x) "!unset"))
}

# one cell of a report's row of a grid set (the row made when it has none)
cell_set <- function(p, sheet, id, col, value, key = NULL) {
  d <- .grid_rows(p, sheet, id)
  i <- if (is.null(key)) 1L else which(d[[names(key)]] == key)
  if (!nrow(d) || !length(i)) {
    i <- nrow(d) + 1L
    d[i, ] <- NA_character_
    if (!is.null(key)) d[[names(key)]][i] <- key
  }
  d[[col]][i[1L]] <- value
  .grid_write(p, sheet, id, d)$p
}

test_that("tokens: each column edited on the grid is in the report's tokens:", {
  skip_on_cran()
  g <- grid_study()
  id <- "T-14-1-1C"
  p <- cell_set(g$s$planner, "tokens", id, "value", "My value", key = c(name = "MYTOKEN"))
  g <- grid_saved(g, p)
  expect_identical(report_yaml(g, id)$tokens$MYTOKEN, "My value")
  d <- .grid_rows(g$s$planner, "tokens", id)
  expect_identical(d$value[d$name == "MYTOKEN"], "My value")
  # the name
  d$name[d$name == "MYTOKEN"] <- "OTHER"
  g <- grid_saved(g, .grid_write(g$s$planner, "tokens", id, d)$p)
  expect_identical(report_yaml(g, id)$tokens$OTHER, "My value")
  expect_null(report_yaml(g, id)$tokens$MYTOKEN)
})

line_values <- c(line = "7", left = "Left text", center = "\"  spaced\"", right = "(none)",
                 row_height_twips = "311")

test_that("band lines: every column of each band, edited on the grid, is at its place in the report", {
  skip_on_cran()
  g <- grid_study()
  id <- "T-14-1-1C"
  p <- g$s$planner
  for (band in c("header", "footer", "titles", "footnotes")) {
    cols <- setdiff(sheet_columns(band), c("output_id", "note"))
    expect_identical(cols, names(line_values))
    d <- .grid_rows(p, band, id)
    d[nrow(d) + 1L, ] <- NA_character_
    d$output_id[nrow(d)] <- id
    for (col in cols) d[[col]][nrow(d)] <- line_values[[col]]
    w <- .grid_write(p, band, id, d)
    expect_null(w$p$kept)
    p <- w$p
  }
  g <- grid_saved(g, p)
  y <- report_yaml(g, id)
  for (band in c("header", "footer", "titles", "footnotes")) {
    d <- .grid_rows(g$s$planner, band, id)
    at <- which(d$line == "7")
    for (col in names(line_values)) {
      expect_identical(d[[col]][at], line_values[[col]], label = paste("read back:", band, col))
    }
    expect_identical(y$page[[band]][["7"]],
                     list(left = "Left text", center = "  spaced", right = "!unset",
                          row_height_twips = 311L),
                     label = paste("in the YAML:", band))
  }
  # a line's number typed over: the same line under the new one; a row taken away: its line
  p <- g$s$planner
  d <- .grid_rows(p, "titles", id)
  d$line[d$line == "7"] <- "8"
  g <- grid_saved(g, .grid_write(p, "titles", id, d)$p)
  expect_null(report_yaml(g, id)$page$titles[["7"]])
  expect_identical(report_yaml(g, id)$page$titles[["8"]]$left, "Left text")
  d <- .grid_rows(g$s$planner, "titles", id)
  g <- grid_saved(g, .grid_write(g$s$planner, "titles", id, d[d$line != "8", ])$p)
  expect_null(report_yaml(g, id)$page$titles[["8"]])
})

page_values <- c(paper_size = "A4", orientation = "portrait", width_in = "8", height_in = "11",
                 margin_top_in = "0.8", margin_bottom_in = "0.9", margin_left_in = "1",
                 margin_right_in = "1.1", header_dist_in = "0.4", footer_dist_in = "0.3",
                 font = "Courier New", font_lang = "latin = en-US | east_asian = ja-JP",
                 font_size_half_points = "17", title_format = "table", footnote_format = "text",
                 title_width = "page", footnote_width = "content", markup = "none",
                 page_more = "rtf_style:\n  color: navy")

test_that("the page grid: every column, edited on the grid, is at its place in the report", {
  skip_on_cran()
  g <- grid_study()
  id <- "T-14-1-1C"
  expect_identical(setdiff(sheet_columns("page"), c("output_id", "note")), names(page_values))
  d <- .grid_rows(g$s$planner, "page", id)
  if (!nrow(d)) d[1L, ] <- NA_character_
  d$output_id <- id
  for (col in names(page_values)) d[[col]] <- page_values[[col]]
  g <- grid_saved(g, .grid_write(g$s$planner, "page", id, d)$p)
  d <- .grid_rows(g$s$planner, "page", id)
  for (col in names(page_values)) expect_identical(d[[col]], page_values[[col]], label = col)
  y <- report_yaml(g, id)
  expect_identical(y$page$rtf_page$paper_size, "A4")
  expect_equal(y$page$rtf_page$margin_right_in, 1.1)
  expect_identical(y$page$rtf_document$font_table[[1L]]$name, "Courier New")
  expect_identical(y$page$rtf_style$font_size_half_points, 17L)
  expect_identical(y$page$rtf_style$color, "navy")
})

# (a row typed on a band's grid with no line number once went to the file as
# `NA: ~`, its text lost)
test_that("a band line typed without its number is the next line, never NA, and its text is kept", {
  skip_on_cran()
  g <- grid_study()
  id <- "T-14-1-1C"
  p <- g$s$planner
  for (band in c("header", "footer", "titles", "footnotes")) {
    d <- .grid_rows(p, band, id)
    d[nrow(d) + 1L, ] <- NA_character_
    d$output_id[nrow(d)] <- id
    d$left[nrow(d)] <- paste("Typed in", band)
    w <- .grid_write(p, band, id, d)
    expect_true(w$numbered)
    expect_null(w$p$kept)
    p <- w$p
  }
  g <- grid_saved(g, p)
  y <- report_yaml(g, id)
  for (band in c("header", "footer", "titles", "footnotes")) {
    keys <- names(y$page[[band]])
    expect_false("NA" %in% keys, label = paste("NA key in", band))
    expect_true(paste("Typed in", band) %in% unlist(y$page[[band]]), label = band)
    d <- .grid_rows(g$s$planner, band, id)
    expect_false(is.na(d$line[d$left %in% paste("Typed in", band)]))
  }
  # with every report shown and no report said yet: kept by the grid, nothing written
  d <- .grid_rows(g$s$planner, "titles", "")
  d[nrow(d) + 1L, ] <- NA_character_
  d$left[nrow(d)] <- "Whose line?"
  w <- .grid_write(g$s$planner, "titles", "", d)
  expect_identical(.kept_rows(w$p, "titles", NA)$left, "Whose line?")
  # (nothing of the study's written)
  q <- w$p
  q$kept <- NULL
  expect_identical(q, g$s$planner)
})

content_values <- list(
  tables = c(cols = "TRT01A | SEX", rows = "group1 = variable", label = ".label", stats = "rows",
             value = "stat_fmt", sep = "~", sort = "TRUE", sort_stat = "n", na = "NE",
             col_header_values = "table", total = "All", total_position = "first",
             overall_label = "Any", stat_groups = "n = n, mean", stack = "subgroup = ALL, SEX",
             stack_sep = "~", stack_nest = "TRUE", compare = "AGE", compare_by = "variable",
             compare_position = "before", show_keys = "variable", keep_where = "variable == \"AGE\"",
             keep_any = "FALSE", keep_parents = "drop", content_more = "- plan_empty: {}"),
  style = c(border = "top | bottom", align_count_pct = "TRUE", auto_width = "TRUE",
            row_height_twips = "300", row_height_exact = "TRUE", header_row_height_twips = "301",
            blank_row_height_twips = "120", cell_padding_left_twips = "10",
            cell_padding_right_twips = "11", cell_padding_top_twips = "12",
            cell_padding_bottom_twips = "13", font = "Courier New", font_size_half_points = "17",
            table_align = "left", cell_valign = "top", markup = "none", blank_row_normalize = "TRUE",
            border_header = "top", border_spanning = "bottom", border_body = "none",
            border_first_row = "left", border_last_row = "bottom", border_group = "top",
            header_align = "center", header_bold = "TRUE", header_italic = "TRUE", align = "left",
            bold = "TRUE", italic = "TRUE", underline = "TRUE", table_width_twips = "9000",
            table_width_pct = "90", table_width_pct_of_writable = "80", col_header_align = "center"),
  layout = c(pages_max_rows = "20", pages_split = "TRUE", pages_break_before = "3",
             pages_min_group_rows = "2", pages_cont_label = "(cont.)", pages_page_by = "variable",
             pages_heading = "TRUE", pages_heading_at = "top", pages_na_label = "Missing",
             group_col = "variable", group_mode = "merge", group_collapse = "group",
             group_page = "TRUE", group_keep = "TRUE", group_heading = "TRUE",
             group_heading_at = "top", blank_where = "3", blank_first = "TRUE", blank_last = "TRUE",
             blank_counted = "TRUE", stub_vars = "variable", stub_name = "Stub", stub_indent = "200",
             stub_summary = "TRUE", stub_before = "TRUE", stub_heading = "Head",
             colpages_every = "2", colpages_at = "3", colpages_keep = "1", colpages_order = "across",
             colpages_cut_by = "span", colpages_fit = "TRUE", colpages_allow_span_break = "TRUE"))

# the rows of a grid of several rows: one row per case
row_values <- list(
  # (a row nested under another has no place of its own in the order)
  variables = list(c(variable = "BMI", label = "BMI", levels = "a | b", empty_levels = "hide",
                     under = "SEX: F"),
                   c(variable = "HGT", label = "Height", order = "1")),
  cells = list(c(variable = "AGE", template = "{n}"),
               c(variable = "HEIGHT", context = "continuous", row = "Mean", when = "n == 0", template = "-"),
               c(variable = "HEIGHT", context = "continuous", row = "Mean", template = "{mean:.1f}")),
  columns = list(c(column = "group1", rel_width = "2", row_title = "TRUE", decimal_split = "TRUE",
                   hide = "TRUE")),
  cell_styles = list(c(cols = "1", header = "TRUE", where = ".label == \"n\"", bold = "TRUE",
                       italic = "TRUE", align = "left", color = "red", background = "gray",
                       underline = "TRUE", indent_twips = "100")),
  col_header = list(c(line = "1", cols = "1", span = "one", text = "H", align = "left", bold = "TRUE",
                      border_top = "TRUE", border_bottom = "TRUE"),
                    c(line = "2", cols = "2", text = "B")))

rows_added <- function(p, sheet, id, rows) {
  d <- .grid_rows(p, sheet, id)
  for (r in rows) {
    d[nrow(d) + 1L, ] <- NA_character_
    for (k in names(r)) d[[k]][nrow(d)] <- r[[k]]
  }
  d$output_id <- id
  .grid_write(p, sheet, id, d)
}

test_that("content grids of one row a report: every column, edited, is read back from the files", {
  skip_on_cran()
  g <- grid_study()
  id <- "T-14-1-1C"
  p <- rows_added(g$s$planner, "cells", id, list(c(variable = "AGE", template = "{n}")))$p
  for (sheet in names(content_values)) {
    values <- content_values[[sheet]]
    expect_identical(setdiff(sheet_columns(sheet), c("output_id", "note")), names(values), label = sheet)
    for (col in names(values)) {
      d <- .grid_rows(p, sheet, id)
      if (!nrow(d)) d[1L, ] <- NA_character_
      d$output_id <- id
      d[[col]] <- values[[col]]
      p <- .grid_write(p, sheet, id, d)$p
      expect_identical(.grid_rows(p, sheet, id)[[col]], values[[col]], label = paste(sheet, col, "drawn"))
    }
  }
  g <- grid_saved(g, p)
  for (sheet in names(content_values)) {
    d <- .grid_rows(g$s$planner, sheet, id)
    for (col in names(content_values[[sheet]])) {
      expect_identical(d[[col]], content_values[[sheet]][[col]], label = paste(sheet, col, "read back"))
    }
  }
})

test_that("content grids of several rows: every column of a new row is read back from the files", {
  skip_on_cran()
  g <- grid_study()
  id <- "T-14-1-1C"
  p <- g$s$planner
  for (sheet in names(row_values)) {
    cols <- setdiff(sheet_columns(sheet), c("output_id", "note"))
    said <- unique(unlist(lapply(row_values[[sheet]], names)))
    # (digits and signif are put into the template: the tab's own cells stay blank)
    expect_identical(setdiff(cols, said), if (sheet == "cells") c("digits", "signif") else character(),
                     label = sheet)
    w <- rows_added(p, sheet, id, row_values[[sheet]])
    expect_null(w$p$kept, label = sheet)
    p <- w$p
  }
  g <- grid_saved(g, p)
  for (sheet in names(row_values)) {
    d <- .grid_rows(g$s$planner, sheet, id)
    for (r in row_values[[sheet]]) {
      found <- vapply(seq_len(nrow(d)), function(i) all(vapply(names(r), function(k)
        identical(d[[k]][i], r[[k]]), NA)), NA)
      expect_true(any(found), label = paste(sheet, "row", paste(r, collapse = " / "), "read back"))
    }
  }
})

# the digits tab and the cells tab's two cells show what the templates say:
# typed, drawn again, saved and opened again, the same number
test_that("digits and significant digits typed are read back, for every statistic", {
  skip_on_cran()
  g <- grid_study()
  id <- "T-14-1-1C"
  stats <- unique(unlist(lapply(builder_stats()$template, .template_stats)))
  expect_gt(length(stats), 8L)
  typed <- stats::setNames(as.character(seq_along(stats) %% 4L), stats)
  p <- rows_added(g$s$planner, "cells", id, lapply(stats, function(x)
    c(variable = "AGE", row = x, template = paste0("{", x, "}"))))$p
  p <- rows_added(p, "digits", id, lapply(stats, function(x)
    c(variable = "AGE", statistic = x, digits = typed[[x]])))$p
  shows <- function(p) {
    d <- .grid_rows(p, "digits", id)
    d <- d[d$variable %in% "AGE", , drop = FALSE]
    expect_identical(stats::setNames(d$digits, d$statistic)[stats], typed)
    ce <- .grid_rows(p, "cells", id)
    ce <- ce[ce$variable %in% "AGE", , drop = FALSE]
    expect_identical(stats::setNames(ce$digits, ce$row)[stats], typed)
  }
  shows(p)
  g <- grid_saved(g, p)
  shows(g$s$planner)
  # the cells tab: digits by statistic, significant digits, and a template typed over
  p <- g$s$planner
  set <- function(p, row, col, value) {
    d <- .grid_rows(p, "cells", id)
    d[[col]][d$row %in% row] <- value
    .grid_write(p, "cells", id, d)$p
  }
  p <- set(p, "Mean (SD)", "digits", "1,2")
  p <- set(p, "Median", "signif", "3")
  g <- grid_saved(g, p)
  d <- .grid_rows(g$s$planner, "cells", id)
  at <- function(row, col) d[[col]][d$row %in% row & d$variable %in% "continuous"]
  expect_identical(at("Mean (SD)", "template"), "{mean:.1f} ({sd:.2f})")
  expect_identical(at("Mean (SD)", "digits"), "1,2")
  expect_identical(at("Median", "template"), "{median:.3s}")
  expect_identical(at("Median", "signif"), "3")
  p <- set(g$s$planner, "Median", "template", "{median:.1f}")
  d <- .grid_rows(p, "cells", id)
  expect_identical(at("Median", "digits"), "1")
  expect_identical(at("Median", "signif"), NA_character_)
  # templates that differ: the digits tab's cell is empty, with a hint
  d <- .grid_rows(set(p, "Median", "template", "{mean:.3f}"), "digits", id)
  i <- which(is.na(d$variable) & d$statistic == "mean")
  expect_identical(d$digits[i], NA_character_)
  expect_true(any(.grid_hints("digits", d)$row == i))
})

# the treatment cell: the value of the template's one group argument, over
# every template tflspec ships
test_that("treatment: editable where the template has one group argument, else shown with why", {
  dir <- file.path(system.file(package = "tflspec"), "series", "tflspec_v1", "templates")
  names <- paste0("tflspec_v1/", sub("[.]yml$", "", list.files(dir, "[.]yml$")))
  expect_gt(length(names), 20L)
  seen <- character()
  for (name in names) {
    params <- .tpl_params(name)
    group <- Filter(function(x) identical(x$def$role, "group"), params)
    g <- .grid_group(params, list())
    if (!length(group)) {
      expect_identical(g$why, "none", label = name)
      seen <- c(seen, "none")
      next
    }
    expect_length(group, 1L)
    prm <- group[[1L]]
    expect_true(prm$def$type %in% c("column", "list<column>"), label = name)
    one <- .grid_group(params, stats::setNames(list("TRT01A"), prm$name))
    expect_null(one$why, label = name)
    expect_identical(one$value, "TRT01A", label = name)
    seen <- c(seen, "one")
    if (prm$multiple) {
      two <- .grid_group(params, stats::setNames(list(c("TRT01A", "SEX")), prm$name))
      expect_identical(two$why, "list", label = name)
      expect_identical(two$value, "TRT01A | SEX", label = name)
      seen <- c(seen, "list")
    }
    # (no shipped template has two: one made of this one's)
    second <- prm
    second$name <- "second"
    both <- .grid_group(c(params, list(second = second)),
                        stats::setNames(list("TRT01A", "SEX"), c(prm$name, "second")))
    expect_identical(both$why, "several", label = name)
    expect_identical(both$value, "TRT01A | SEX", label = name)
  }
  expect_setequal(seen, c("none", "one", "list"))
})

test_that("treatment typed is the template's group argument in the report's file", {
  skip_on_cran()
  g <- grid_study()
  p <- g$s$planner
  ids <- p$outputs$output_id
  open <- Filter(function(id) is.null(.grid_group_of(p, id)$why), ids)
  shut <- setdiff(ids, open)
  expect_gt(length(open) + length(shut), 1L)
  for (id in utils::head(open, 1L)) {
    prm <- .grid_group_of(p, id)$prm
    d <- .grid_rows(p, "report", id)
    d$treatment <- "TRT01P"
    g <- grid_saved(g, .grid_write(p, "report", id, d)$p)
    y <- report_yaml(g, id)
    expect_identical(unlist(y$template[[prm$name]]), "TRT01P")
    expect_identical(.grid_rows(g$s$planner, "report", id)$treatment, "TRT01P")
  }
  # what is shown only is grey, with its reason: pattern and extends on every
  # row, treatment where the template has no one group argument
  p <- g$s$planner
  d <- .grid_rows(p, "report", "")
  h <- .grid_hints("report", d, p = p)
  expect_true(all(h$grey))
  col <- function(x) h$row[h$col == match(x, names(d))]
  expect_setequal(col("pattern"), seq_len(nrow(d)))
  expect_setequal(col("extends"), seq_len(nrow(d)))
  expect_setequal(d$output_id[col("treatment")], shut)
})

# a report's file with what no grid shows: a call, code of the report's own,
# keys and a map in braces.  The file is compared as the app itself writes it:
# two limits are the common file writer's, the same for every form's save and
# as before the grids wrote the objects -- a one-line form written by hand
# (`steps: !r x`) comes back as a list, and comments are not kept.
test_that("one cell edited leaves every other line of the report's file as it was", {
  skip_on_cran()
  g <- grid_study()
  id <- "T-14-1-1C"
  p <- g$s$planner
  o <- .spec_output(p, id)
  o$content <- c(o$content, list(tflspec::tfl_item("plan_footnotes", list(footnotes = "A note"))))
  o$data <- c(o$data[setdiff(names(o$data), "steps")],
              list(steps = list(tflspec::tfl_r("data <- data[data$n > 0, ]"))))
  o$page$titles <- list(`2` = list(left = "Own titles"), `3` = list(left = "Second"))
  o$tokens$MINE <- "x"
  p <- .spec_set_report(p, id, o)
  g <- grid_saved(g, p)
  f <- file.path(g$s$path, "spec", "outputs", paste0(id, ".yml"))
  before <- readLines(f, encoding = "UTF-8")
  others <- spec_bytes(g$s$path)
  one <- function(g, sheet, row, col, value) {
    d <- .grid_rows(g$s$planner, sheet, id)
    d[[col]][row(d)] <- value
    g <- grid_saved(g, .grid_write(g$s$planner, sheet, id, d)$p)
    now <- readLines(f, encoding = "UTF-8")
    other <- spec_bytes(g$s$path)
    expect_identical(names(other)[other != others], paste0("spec/outputs/", id, ".yml"))
    expect_identical(length(now), length(before))
    was <- before[now != before]
    expect_identical(length(was), 1L, label = paste("lines changed by", sheet, col))
    writeLines(before, f, useBytes = TRUE)
    g$s <- suppressMessages(reload_from_spec("SAMPLE-01", home = g$home))
    invisible()
  }
  one(g, "titles", function(d) d$line == "3", "left", "Third")
  one(g, "tokens", function(d) d$name == "MINE", "value", "y")
})

test_that("one paste over several reports writes those reports' files and nothing else", {
  skip_on_cran()
  g <- grid_study()
  g <- grid_saved(g, g$s$planner)
  before <- spec_bytes(g$s$path)
  p <- g$s$planner
  d <- .grid_rows(p, "tokens", "")
  ids <- c("T-14-1-1C", "T-14-1-2")
  expect_true(all(ids %in% p$outputs$output_id))
  add <- d[c(NA_integer_, NA_integer_), ]
  add$output_id <- ids
  add$name <- "PASTED"
  add$value <- c("a", "b")
  d <- rbind(d, add)
  g <- grid_saved(g, .grid_write(p, "tokens", "", d)$p)
  after <- spec_bytes(g$s$path)
  expect_identical(names(after), names(before))
  expect_identical(names(after)[after != before],
                   sort(paste0("spec/outputs/", ids, ".yml")))
})

test_that("a grid sent back as drawn writes nothing", {
  skip_on_cran()
  g <- grid_study()
  g <- grid_saved(g, g$s$planner)
  p <- g$s$planner
  before <- spec_bytes(g$s$path)
  for (sheet in c("tokens", "header", "titles", "footnotes", "page")) {
    for (target in list("", "T-14-1-1C")) {
      w <- .grid_write(p, sheet, target, .grid_rows(p, sheet, target))
      expect_identical(w$p, p, label = paste(sheet, "of", target))
      expect_null(w$p$kept)
    }
  }
  g <- grid_saved(g, p)
  expect_identical(spec_bytes(g$s$path), before)
})

# what rhandsontable sends for a grid as it holds `data` (rows of the drawn
# one, edited)
grid_send <- function(session, output, id, edit, event = "afterChange") {
  w <- jsonlite::fromJSON(output[[id]], simplifyVector = FALSE)$x
  hdr <- unlist(w$colHeaders)
  data <- edit(w$data, hdr)
  v <- list(list(
    data = data,
    changes = list(event = event, changes = list(list(0L, hdr[[1L]], NULL, "x"))),
    params = list(planner_key = w$planner_key, rClass = "data.frame",
                  rColHeaders = as.list(hdr), rColClasses = w$rColClasses,
                  rDataDim = list(length(data), length(hdr)))))
  names(v) <- id
  do.call(session$setInputs, v)
  list(data = w$data, hdr = hdr)
}

a_row <- function(hdr, ...) {
  v <- list(...)
  lapply(hdr, function(h) v[[h]] %||% "")
}

test_that("a typed row without its report is kept by the grid until it has one, and undone", {
  skip_on_cran()
  g <- grid_study()
  g <- grid_saved(g, g$s$planner)
  id <- "T-14-1-1C"
  shiny::testServer(server_for("SAMPLE-01"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "page", target = "", page_sheets_open = TRUE)
    before <- rv$p
    typed <- function(oid) function(data, hdr) c(data, list(a_row(hdr, output_id = oid, name = "TYPED",
                                                                 value = "v")))
    first <- grid_send(session, output, "hot_tokens", typed(""))
    expect_identical(.kept_rows(rv$p, "tokens")$name, "TYPED")
    now <- rv$p
    now$kept <- NULL
    expect_identical(now, before)
    # its report typed: written
    grid_send(session, output, "hot_tokens", function(data, hdr) {
      c(first$data, list(a_row(hdr, output_id = id, name = "TYPED", value = "v")))
    })
    expect_identical(.spec_output(rv$p, id)$tokens$TYPED, "v")
    # Undo (Ctrl+Z in the grid): the rows as before are sent back
    grid_send(session, output, "hot_tokens", function(data, hdr) first$data)
    expect_null(.spec_output(rv$p, id)$tokens$TYPED)
    expect_identical(.spec_output(rv$p, id), .spec_output(before, id))
  })
})

test_that("an edit of a grid drawn before the newest drawing is not lost in silence", {
  skip_on_cran()
  g <- grid_study()
  g <- grid_saved(g, g$s$planner)
  id <- "T-14-1-1C"
  shiny::testServer(server_for("SAMPLE-01"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "page", target = id, page_sheets_open = TRUE)
    add <- function(name) function(data, hdr) c(data, list(a_row(hdr, name = name, value = "v")))
    # two edits from one drawing: both stay
    was <- grid_send(session, output, "hot_tokens", add("ONE"))
    grid_send(session, output, "hot_tokens", function(data, hdr) {
      c(was$data, list(a_row(hdr, name = "ONE", value = "v"), a_row(hdr, name = "TWO", value = "w")))
    })
    expect_identical(.spec_output(rv$p, id)$tokens[c("ONE", "TWO")], list(ONE = "v", TWO = "w"))
  })
})

# (the grids read and write the reports' objects: the sheets' converter is not
# on their way -- the grids not yet moved go through set_sheet_rows() alone)
test_that("no grid function calls the sheets' converter", {
  ns <- asNamespace("tflplanner")
  fns <- grep("^[.]grid_", ls(ns, all.names = TRUE), value = TRUE)
  expect_gt(length(fns), 10L)
  code <- unlist(lapply(fns, function(f) deparse(get(f, envir = ns))))
  for (w in c("tfl_sheets_from_spec", "plan_content_from_sheets", "[.]conv_", "planner_from_spec",
              "sheets_from_spec")) {
    expect_identical(sum(grepl(w, code)), 0L, label = w)
  }
})

# (a grid redrawn loses the person's selection and scroll: after an edit no grid
# is drawn again, unless the server changed a value -- then that one alone)
test_that("one cell edited draws no grid again; a line given its number draws its own alone", {
  skip_on_cran()
  g <- grid_study()
  g <- grid_saved(g, g$s$planner)
  drawn <- new.env()
  real <- .grid
  local_mocked_bindings(.grid = function(d, sheet, ...) {
    drawn$sheets <- c(drawn$sheets, sheet)
    real(d, sheet, ...)
  })
  shiny::testServer(server_for("SAMPLE-01"), {
    session$setInputs(nav = "make", step = "page", target = "T-14-1-1C", page_sheets_open = TRUE)
    grids <- paste0("hot_", setdiff(c(table_sheets(), report_sheets()), "codelists"))
    look <- function() {
      session$flushReact()
      for (id in grids) output[[id]]
    }
    add <- function(row) function(data, hdr) c(data, list(do.call(a_row, c(list(hdr), row))))
    look()
    drawn$sheets <- NULL
    grid_send(session, output, "hot_tokens", add(list(name = "ONE", value = "v")))
    look()
    expect_null(drawn$sheets)
    grid_send(session, output, "hot_footer", add(list(left = "No number typed")))
    look()
    expect_identical(drawn$sheets, "footer")
  })
})

# (the report grid: its columns one at a time, so a column whose value the
# report's files do not take is named; `pattern` and `extends` have no place)
report_values <- list(
  table = c(watermark = "DRAFT", auto_section = "TRUE", section_align = "center", auto_title = "TRUE",
            title_align = "center", title_font_size_half_points = "18",
            footnote_font_size_half_points = "16", page_break = "section", space_before = "TRUE",
            first_rows = "3", cont_title = "TRUE", table_font_size_half_points = "17",
            file = "my_table", program = "my_program.R", population_label = "My population",
            page_header = "FALSE", page_footer = "FALSE", data_code = "data <- data.frame(x = 1)", content_code = "content <- NULL",
            ard_object = "my_ard", template = "tflspec_v1/compact", type = "listing", note = "A note"),
  figure = c(figure_width_in = "8", figure_height_in = "5", ard_source = "table:T-14-1-1"))

test_that("the report grid: every column, edited, is read back from the files", {
  skip_on_cran()
  g <- grid_study()
  g <- grid_saved(g, g$s$planner)
  expect_identical(sort(setdiff(sheet_columns("report"), c("output_id", "pattern", "extends", "treatment"))),
                   sort(unlist(lapply(report_values, names), use.names = FALSE)))
  ids <- c(table = "T-14-1-1C", figure = "F-14-2-3")
  for (kind in names(report_values)) {
    for (col in names(report_values[[kind]])) {
      d <- .grid_rows(g$s$planner, "report", ids[[kind]])
      d[[col]] <- report_values[[kind]][[col]]
      got <- tryCatch({
        p <- .grid_write(g$s$planner, "report", ids[[kind]], d)$p
        s <- g$s
        s$planner <- p
        suppressMessages(save_study(s, home = g$home))
        again <- suppressMessages(open_study("SAMPLE-01", home = g$home))
        .grid_rows(again$planner, "report", ids[[kind]])[[col]]
      }, error = function(e) paste("stops:", conditionMessage(e)))
      expect_identical(got, report_values[[kind]][[col]], label = paste(kind, col))
      # (each column on the study as the sample has it)
      g <- grid_study()
      g <- grid_saved(g, g$s$planner)
    }
  }
})

# every grid of the app (from the list, not by hand): a row taken away and
# taken back, the rows turned round and taken back (Undo sends the rows as they
# were)
test_that("every grid: a row deleted or moved, and undone, leaves the report as it was", {
  skip_on_cran()
  g <- grid_study()
  g <- grid_saved(g, g$s$planner)
  ids <- c("T-14-1-1C", "T-14-1-1")
  grids <- setdiff(c(table_sheets(), report_sheets()), "codelists")
  p <- g$s$planner
  for (sheet in c(names(row_values), "header", "footer", "titles", "footnotes", "tokens")) {
    typed <- switch(sheet, tokens = list(c(name = "ONE", value = "1"), c(name = "TWO", value = "2")),
                    header = , footer = , titles = , footnotes = list(c(line = "1", left = "a"), c(line = "2", left = "b")),
                    row_values[[sheet]])
    for (id in ids) p <- rows_added(p, sheet, id, typed)$p
  }
  # (one report shown, then every report: a row may be either's)
  rows <- function(p, sheet, target) {
    d <- .grid_rows(p, sheet, target)
    rownames(d) <- NULL
    d
  }
  all_rows <- function(p, target) lapply(stats::setNames(nm = grids), function(sh) rows(p, sh, target))
  put <- function(p, sheet, target, d) .grid_write(p, sheet, target, d)$p
  key <- function(x) sort(do.call(paste, c(unname(as.list(x)), sep = "\r")))
  for (target in c(ids[1L], "")) {
    before <- all_rows(p, target)
    for (sheet in grids) {
      d <- before[[sheet]]
      if (!nrow(d)) next
      what <- paste(sheet, if (nzchar(target)) "one" else "all")
      # (the last row of each report's)
      drop <- if (nzchar(target)) nrow(d) else which(!duplicated(d$output_id, fromLast = TRUE) & d$output_id %in% ids)
      gone <- put(p, sheet, target, d[-drop, , drop = FALSE])
      # (a grid of one row a report: its settings taken away, the report stays)
      if (sheet %in% c(names(row_values), "header", "footer", "titles", "footnotes", "tokens")) {
        expect_identical(nrow(rows(gone, sheet, target)), nrow(d) - length(drop), label = paste(what, "deleted"))
      }
      expect_identical(all_rows(put(gone, sheet, target, d), target), before, label = paste(what, "delete undone"))
      if (nrow(d) < 2L) next
      moved <- put(p, sheet, target, d[rev(seq_len(nrow(d))), , drop = FALSE])
      expect_identical(key(rows(moved, sheet, target)), key(d), label = paste(what, "moved keeps its rows"))
      expect_identical(all_rows(put(moved, sheet, target, d), target), before, label = paste(what, "move undone"))
    }
  }
})

# ---- kept rows: what a person typed and the SPEC cannot hold (p$kept) -------

kept_study <- function(env = parent.frame()) {
  g <- grid_study(env)
  g$id <- "T-14-1-1C"
  p <- rows_added(g$s$planner, "header", g$id, list(c(left = "Kept \"left\"", right = "007"),
                                                    c(center = "\"  spaced\"")))$p
  p <- rows_added(p, "footer", g$id, list(c(left = "Kept foot")))$p
  g$s$planner <- p
  g
}

band <- function(p, sheet, id) {
  d <- .grid_rows(p, sheet, id)
  rownames(d) <- NULL
  d
}

switch_band <- function(p, id, col, to) {
  d <- .grid_rows(p, "report", id)
  d[[col]] <- to
  .grid_write(p, "report", id, d)$p
}

# (a row's note has no place in the report's object, but the report grid's)
test_that("a note typed in any grid is kept by its row, saved and opened again", {
  skip_on_cran()
  g <- grid_study()
  id <- "T-14-1-1C"
  p <- g$s$planner
  grids <- setdiff(c(table_sheets(), report_sheets()), c("codelists", "report"))
  for (sheet in c(names(row_values), "header", "footer", "titles", "footnotes", "tokens")) {
    typed <- switch(sheet, tokens = list(c(name = "ONE", value = "1")),
                    header = , footer = , titles = , footnotes = list(c(line = "1", left = "a")),
                    row_values[[sheet]])
    p <- rows_added(p, sheet, id, typed)$p
  }
  g <- grid_saved(g, p)
  p <- g$s$planner
  bytes <- spec_bytes(g$s$path)
  noted <- character()
  for (sheet in grids) {
    d <- .grid_rows(p, sheet, id)
    if (!nrow(d)) next
    d$note[1L] <- paste("note", sheet)
    p <- .grid_write(p, sheet, id, d)$p
    noted <- c(noted, sheet)
  }
  expect_gt(length(noted), 10L)
  g <- grid_saved(g, p)
  # (no file of the SPEC has them)
  expect_identical(spec_bytes(g$s$path), bytes)
  for (sheet in noted) {
    d <- .grid_rows(g$s$planner, sheet, id)
    expect_identical(d$note[1L], paste("note", sheet), label = sheet)
    expect_identical(sum(!is.na(d$note)), 1L, label = paste(sheet, "one note"))
    expect_identical(nrow(d), nrow(.grid_rows(p, sheet, id)), label = paste(sheet, "no row more"))
  }
  # taken away again; a header's note goes with its lines when switched off
  d <- .grid_rows(g$s$planner, "titles", id)
  d$note[1L] <- NA
  q <- .grid_write(g$s$planner, "titles", id, d)$p
  expect_true(all(is.na(.grid_rows(q, "titles", id)$note)))
  off <- switch_band(g$s$planner, id, "page_header", "FALSE")
  expect_identical(.grid_rows(off, "header", id)$note[1L], "note header")
  on <- switch_band(off, id, "page_header", NA)
  expect_identical(.grid_rows(on, "header", id), .grid_rows(g$s$planner, "header", id))
})

test_that("a header switched off keeps its lines, grey, and on again has them", {
  skip_on_cran()
  g <- kept_study()
  id <- g$id
  p <- g$s$planner
  lines <- band(p, "header", id)
  foot <- band(p, "footer", id)
  off <- switch_band(switch_band(p, id, "page_header", "FALSE"), id, "page_footer", "FALSE")
  expect_identical(band(off, "header", id), lines)
  expect_identical(band(off, "footer", id), foot)
  expect_true(all(.grid_hints("header", lines, p = off)$dim))
  expect_identical(unique(.grid_hints("footer", foot, p = off)$text), "The footer is off")
  expect_null(.grid_hints("header", lines, p = p))
  # on again, word for word; the planner before the switch is the Undo's
  on <- switch_band(switch_band(off, id, "page_header", NA), id, "page_footer", NA)
  expect_identical(band(on, "header", id), lines)
  expect_identical(band(on, "footer", id), foot)
  expect_null(on$kept)
  expect_identical(on$spec$outputs[[id]]$page$header, p$spec$outputs[[id]]$page$header)
  # off, saved, opened again: the file says !unset alone, no program has them
  g <- grid_saved(g, off)
  y <- paste(readLines(file.path(g$s$path, "spec", "outputs", paste0(id, ".yml"))), collapse = "\n")
  expect_match(y, "header: !unset", fixed = TRUE)
  expect_false(grepl("Kept", y))
  expect_false(any(grepl("Kept", program_code(g$s$planner, id))))
  expect_identical(band(g$s$planner, "header", id), lines)
  all <- .grid_rows(g$s$planner, "header", "")
  expect_identical(all$left[all$output_id %in% id], lines$left)
  # a grey line typed into: the kept one changes, the band stays off
  d <- band(g$s$planner, "header", id)
  d$left[1L] <- "changed while off"
  p <- .grid_write(g$s$planner, "header", id, d)$p
  expect_true(.kept_band_off(p$spec, id, "header"))
  # (an edit of kept rows alone: unsaved; no program's or check's input)
  expect_true(.unsaved(list(planner = p, meta = g$s$meta), g$s))
  expect_identical(.program_key(p, id), .program_key(g$s$planner, id))
  expect_identical(.review_key(p, NULL, g$s$path), .review_key(g$s$planner, NULL, g$s$path))
  g <- grid_saved(g, p)
  on <- switch_band(g$s$planner, id, "page_header", NA)
  expect_identical(band(on, "header", id)$left[1L], "changed while off")
  expect_identical(band(on, "header", id)[-1L, ], d[-1L, ])
})

test_that("a row without its ID is kept, saved and opened again; a study with none as before", {
  skip_on_cran()
  g <- grid_study()
  state <- function(g) .read_state(g$s$meta$study_id, g$home)
  g <- grid_saved(g, g$s$planner)
  st <- state(g)
  expect_null(st$planner$kept)
  # (a state without the field reads as none, and as the same planner)
  old <- st
  old$planner$kept <- NULL
  expect_identical(.planner_from_state(old), .planner_from_state(st))
  expect_identical(setdiff(names(st$planner), "kept"),
                   c("study", "setup", "outputs", "sheets", "ard", "lf", "fig_designs"))
  expect_false("kept" %in% names(g$s$planner))
  p <- g$s$planner
  d <- .grid_rows(p, "variables", "")
  d[nrow(d) + 1L, ] <- NA_character_
  d$label[nrow(d)] <- "Typed, no variable yet"
  p <- .grid_write(p, "variables", "", d)$p
  g <- grid_saved(g, p)
  d <- .grid_rows(g$s$planner, "variables", "")
  expect_identical(d$label[nrow(d)], "Typed, no variable yet")
  # its ID typed: the object's, and no longer kept
  d$output_id[nrow(d)] <- "T-14-1-1C"
  d$variable[nrow(d)] <- "AGEX"
  p <- .grid_write(g$s$planner, "variables", "", d)$p
  expect_null(p$kept)
  expect_identical(sum(.grid_rows(p, "variables", "")$label %in% "Typed, no variable yet"), 1L)
})

test_that("kept rows follow their report: renamed, copied, taken away", {
  skip_on_cran()
  g <- kept_study()
  p <- switch_band(g$s$planner, g$id, "page_header", "FALSE")
  lines <- band(p, "header", g$id)
  said <- function(p, id) band(p, "header", id)[, c("left", "center", "right")]
  r <- rename_output(p, g$id, "T-NEW")
  expect_identical(said(r, "T-NEW"), lines[, c("left", "center", "right")])
  expect_identical(unique(.kept_rows(r, "header")$output_id), "T-NEW")
  k <- copy_output(p, g$id, "T-COPY")
  expect_identical(said(k, "T-COPY"), said(k, g$id))
  expect_null(remove_output(p, g$id)$kept)
  # (renamed, saved, opened again)
  g <- grid_saved(g, r)
  expect_identical(said(g$s$planner, "T-NEW"), lines[, c("left", "center", "right")])
})

test_that("kept rows and another session's save: each keeps what it changed", {
  skip_on_cran()
  g <- kept_study()
  id <- g$id
  g <- grid_saved(g, switch_band(g$s$planner, id, "page_header", "FALSE"))
  # (as the app saves: with the study as it was opened)
  opened <- new.env()
  open <- function() {
    s <- suppressMessages(open_study("SAMPLE-01", home = g$home))
    opened$n <- c(opened$n, list(s))
    s
  }
  save <- function(s) suppressMessages(save_study(s, home = g$home, base = opened$n[[length(opened$n) - 1L]]))
  foot_off <- function(s) {
    s$planner <- switch_band(s$planner, id, "page_footer", "FALSE")
    s
  }
  edit <- function(s, text) {
    d <- band(s$planner, "header", id)
    d$left[1L] <- text
    s$planner <- .grid_write(s$planner, "header", id, d)$p
    s
  }
  # the other changes a kept row, this one a report: both
  a <- open()
  b <- open()
  save(edit(b, "theirs"))
  a$planner <- set_study_token(a$planner, "STUDY", "mine")
  save(a)
  expect_identical(band(open()$planner, "header", id)$left[1L], "theirs")
  # each changes another report's and sheet's: both
  a <- open()
  b <- open()
  save(edit(b, "theirs again"))
  save(foot_off(a))
  now <- open()$planner
  expect_identical(band(now, "header", id)$left[1L], "theirs again")
  expect_identical(.kept_rows(now, "footer", id)$left, "Kept foot")
  # both changed the same: the person's own, no question
  a <- open()
  b <- open()
  save(edit(b, "b's"))
  save(edit(a, "a's"))
  expect_identical(band(open()$planner, "header", id)$left[1L], "a's")
  # the file got header lines from outside: the file wins, the kept rows go
  a <- open()
  f <- file.path(a$path, "spec", "outputs", paste0(id, ".yml"))
  y <- readLines(f)
  y <- sub("header: !unset ''", "header:\n    '1':\n      left: From outside", y, fixed = TRUE)
  writeLines(y, f)
  now <- open()
  expect_identical(band(now$planner, "header", id)$left, "From outside")
  expect_identical(nrow(.kept_rows(now$planner, "header", id)), 0L)
  expect_identical(.kept_rows(now$planner, "footer", id)$left, "Kept foot")
})

test_that("kept rows stay when files changed from outside are taken in", {
  skip_on_cran()
  g <- kept_study()
  id <- g$id
  g <- grid_saved(g, switch_band(g$s$planner, id, "page_header", "FALSE"))
  lines <- band(g$s$planner, "header", id)
  # (a file with no object writer and a report's file, both changed)
  p <- g$s$planner
  plain <- .plain_files(p$spec)
  expect_gt(length(plain), 0L)
  q <- .put_plain_files(p, stats::setNames(list(c("# from outside", p$spec$text[[plain[1L]]])), plain[1L]),
                        g$s$path)
  expect_identical(q$kept, p$kept)
  for (f in c(file.path("spec", "outputs", paste0(id, ".yml")), plain[1L])) {
    path <- file.path(g$s$path, f)
    writeLines(c("# from outside", readLines(path)), path)
  }
  now <- suppressMessages(open_study("SAMPLE-01", home = g$home))
  expect_identical(band(now$planner, "header", id), lines)
})

# what p$kept may hold, and who writes it
test_that("a report renamed with its kept lines, and another session's kept row of another report: both stay", {
  skip_on_cran()
  g <- kept_study()
  id <- g$id
  other <- "T-14-1-1"
  g <- grid_saved(g, switch_band(g$s$planner, id, "page_header", "FALSE"))
  lines <- .kept_rows(g$s$planner, "header", id)$left
  open <- function() suppressMessages(open_study("SAMPLE-01", home = g$home))
  base_a <- open()
  a <- base_a
  base_b <- open()
  b <- base_b
  d <- .grid_rows(b$planner, "variables", other)
  d[nrow(d) + 1L, ] <- NA
  d$label[nrow(d)] <- "Theirs, no variable yet"
  b$planner <- .grid_write(b$planner, "variables", other, d)$p
  expect_identical(.kept_rows(b$planner, "variables", other)$label, "Theirs, no variable yet")
  suppressMessages(save_study(b, home = g$home, base = base_b))
  a$planner <- rename_output(a$planner, id, "T-NEW")
  suppressMessages(save_study(a, home = g$home, base = base_a))
  now <- open()$planner
  expect_identical(.kept_rows(now, "header", "T-NEW")$left, lines)
  expect_identical(nrow(.kept_rows(now, "header", id)), 0L)
  expect_identical(.kept_rows(now, "variables", other)$label, "Theirs, no variable yet")
})

test_that("kept rows edited alone and saved: no file of the study changes, and nothing is left unsaved", {
  skip_on_cran()
  g <- kept_study()
  id <- g$id
  g <- grid_saved(g, switch_band(g$s$planner, id, "page_header", "FALSE"))
  files <- function() {
    f <- sort(list.files(g$s$path, recursive = TRUE, all.files = TRUE, full.names = TRUE))
    stats::setNames(unname(tools::md5sum(f)), sub(g$s$path, "", f, fixed = TRUE))
  }
  before <- files()
  shiny::testServer(server_for("SAMPLE-01"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "page", target = id, page_sheets_open = TRUE)
    grid_send(session, output, "hot_header", function(data, hdr) {
      data[[1L]][[match("left", hdr)]] <- "Changed while off"
      data
    })
    session$flushReact()
    expect_true(session$userData$dirty())
    session$setInputs(save = 1)
    session$flushReact()
    expect_false(session$userData$dirty())
  })
  expect_identical(files(), before)
  s <- suppressMessages(open_study("SAMPLE-01", home = g$home))
  expect_identical(.kept_rows(s$planner, "header", id)$left[1L], "Changed while off")
})

test_that("nothing but a switched-off band's lines and a row without its key is ever kept", {
  skip_on_cran()
  g <- kept_study()
  p <- switch_band(g$s$planner, g$id, "page_header", "FALSE")
  d <- .grid_rows(p, "titles", "")
  d[nrow(d) + 1L, ] <- NA_character_
  d$left[nrow(d)] <- "no line yet"
  p <- .grid_write(p, "titles", "", d)$p
  for (sheet in names(p$kept)) {
    k <- .kept_rows(p, sheet)
    off <- sheet %in% .kept_bands & k$output_id %in% g$id
    expect_true(all(off | .grid_row_incomplete(.grid_kind(sheet), k) |
                    !k$output_id %in% names(p$spec$outputs)), label = sheet)
  }
  ns <- asNamespace("tflplanner")
  writes <- Filter(function(n) {
    f <- get(n, ns)
    is.function(f) && any(grepl("(^|[^._a-zA-Z0-9])(p|planner|x|q|s[$]planner)[$]kept(\\[[^]]*\\])? <-",
                                deparse(f)))
  }, ls(ns, all.names = TRUE))
  # (two take it off a copy; .kept_set() is the one writer)
  expect_setequal(setdiff(writes, c(".planner_body", ".program_key")), ".kept_set")
})

# (kept rows are no change that could be saved while a report is held back)
test_that("a study with kept rows stops a refused save as one without them does", {
  skip_on_cran()
  g <- grid_study()
  g <- grid_saved(g, g$s$planner)
  args <- list(continuous = "AGE", value_labels = list(SEX = "Woman"))
  bad <- tflspec::tfl_output("T-VL", "table", template = list(name = "tflspec_v1/t_dm_baseline", args = args))
  said <- function(p) {
    g$s$planner <- .spec_add_output(p, bad)
    tryCatch({
      suppressMessages(save_study(g$s, home = g$home))
      "saved"
    }, error = conditionMessage)
  }
  kept <- rows_added(g$s$planner, "variables", "T-14-1-1C", list(c(label = "no variable yet")))$p
  expect_false(is.null(kept$kept))
  without <- said(g$s$planner)
  expect_false(identical(without, "saved"))
  expect_identical(said(kept), without)
  # a new kept row and a refused report, nothing else changed: the save stops,
  # the row is there and still unsaved
  stopped <- g$s
  stopped$planner <- .spec_add_output(kept, bad)
  expect_error(suppressMessages(save_study(stopped, home = g$home)), "value_labels")
  expect_false(is.null(stopped$planner$kept))
  g$s <- suppressMessages(open_study("SAMPLE-01", home = g$home))
  expect_null(g$s$planner$kept)
  expect_true(.unsaved(list(planner = stopped$planner, meta = g$s$meta), g$s))
  # a study open as last saved, its files not read, is not saved over them:
  # its kept rows stay unsaved with it
  f <- file.path(g$s$path, "spec", "outputs", "F-14-2-3.yml")
  y <- readLines(f)
  writeLines(append(y, "  gone_arg: yes", grep("^  name: ", y)[1L]), f)
  # (the line recorded as another session's: the study opens as last saved,
  # its files not read)
  st <- .read_state("SAMPLE-01", g$home)
  st$made_by$tflspec <- "0.0.1"
  rel <- "spec/outputs/F-14-2-3.yml"
  st$files[[rel]] <- as.list(.spec_fingerprints(g$s$path)[[rel]])
  writeLines(enc2utf8(.json(st)), .state_file("SAMPLE-01", g$home), useBytes = TRUE)
  last <- suppressMessages(open_study("SAMPLE-01", home = g$home))
  expect_identical(last$spec$status, "invalid")
  last$planner <- .grid_write(last$planner, "titles", "", rbind(
    .grid_rows(last$planner, "titles", ""),
    stats::setNames(data.frame(t(c(rep(NA_character_, 2L), "no report yet",
                                   rep(NA_character_, length(sheet_columns("titles")) - 3L)))),
                    sheet_columns("titles"))))$p
  expect_error(suppressMessages(save_study(last, home = g$home)), class = "tflplanner_spec_invalid")
  expect_false(is.null(last$planner$kept))
})

# kept_study() with both bands off, saved and opened
kept_saved <- function(env = parent.frame()) {
  g <- kept_study(env)
  grid_saved(g, switch_band(switch_band(g$s$planner, g$id, "page_header", "FALSE"),
                            g$id, "page_footer", "FALSE"))
}

kept_left <- function(s, sheet, id) .kept_rows(s$planner, sheet, id)$left

kept_edit <- function(s, sheet, id, text) {
  d <- band(s$planner, sheet, id)
  d$left[1L] <- text
  s$planner <- .grid_write(s$planner, sheet, id, d)$p
  s
}

# (the files read anew: Reload, and a backup restored)
test_that("Reload and a restored backup keep the kept rows", {
  skip_on_cran()
  g <- kept_saved()
  id <- g$id
  f <- file.path(g$s$path, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c("# from outside", readLines(f)), f)
  now <- suppressMessages(reload_from_spec("SAMPLE-01", home = g$home))
  expect_identical(now$planner$kept, g$s$planner$kept)
  backup <- basename(.back_up_spec(now$path))
  writeLines(sub("^label: .*$", "label: changed since the backup", readLines(f)), f)
  now <- suppressMessages(open_study("SAMPLE-01", home = g$home))
  now <- kept_edit(now, "header", id, "today's")
  now <- suppressMessages(save_study(now, home = g$home))
  suppressMessages(restore_spec_backup("SAMPLE-01", backup, home = g$home))
  now <- suppressMessages(open_study("SAMPLE-01", home = g$home))
  expect_identical(kept_left(now, "header", id)[1L], "today's")
  expect_identical(kept_left(now, "footer", id), "Kept foot")
})

# (unsaved changes over a study another session saved since)
test_that("unsaved kept rows over another save's: each side's own stay", {
  skip_on_cran()
  g <- kept_saved()
  id <- g$id
  base <- g$s
  mine <- kept_edit(base, "footer", id, "mine, unsaved")
  theirs <- kept_edit(base, "header", id, "theirs, saved")
  m <- .merge_studies(base, mine, theirs)
  expect_identical(kept_left(m$study, "header", id)[1L], "theirs, saved")
  expect_identical(kept_left(m$study, "footer", id), "mine, unsaved")
})

test_that("a new study from a study takes the kept rows of the reports it takes", {
  skip_on_cran()
  g <- kept_saved()
  id <- g$id
  made <- function(name, p) {
    suppressMessages(create_study(name, series = "tflspec_v1", planner = p, home = g$home,
                                  root = file.path(g$home, "studies")))
    suppressMessages(open_study(name, home = g$home))
  }
  all <- made("COPY-1", g$s$planner)
  expect_identical(all$planner$kept, g$s$planner$kept)
  one <- made("COPY-2", remove_output(g$s$planner, id))
  expect_null(one$planner$kept)
})

test_that("reading the files carries the kept rows alone, of the reports still there", {
  skip_on_cran()
  g <- kept_saved()
  id <- g$id
  s <- g$s
  s$planner$style_edits <- list(`x/y` = list(a = 1))
  # as it is: the kept rows; unsaved style edits are dropped by the reading
  r <- .read_spec(s, s$path)
  expect_identical(r$planner$kept, s$planner$kept)
  expect_null(r$planner$style_edits)
  # header lines in the file: the kept header rows go, the footer's stay
  f <- file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
  y <- readLines(f)
  writeLines(sub("header: !unset ''", "header:\n    '1':\n      left: From outside", y, fixed = TRUE), f)
  r <- .read_spec(s, s$path)
  expect_identical(nrow(.kept_rows(r$planner, "header", id)), 0L)
  expect_identical(.kept_rows(r$planner, "footer", id)$left, "Kept foot")
  # the report gone from the files: its rows go
  toc <- file.path(s$path, "spec", "toc.yml")
  unlink(f)
  t <- yaml::read_yaml(toc)
  t$outputs <- Filter(function(e) !identical(e$id, id), t$outputs)
  yaml::write_yaml(t, toc)
  r <- .read_spec(s, s$path)
  expect_false(id %in% r$planner$outputs$output_id)
  expect_null(r$planner$kept)
})

# ---- the kept rows where opening and saving work on the object -------------

# kept_saved() with a note on a title line too
noted_saved <- function(env = parent.frame()) {
  g <- kept_saved(env)
  p <- rows_added(g$s$planner, "titles", g$id, list(c(line = "1", left = "A title")))$p
  d <- band(p, "titles", g$id)
  d$note[1L] <- "my note"
  grid_saved(g, .grid_write(p, "titles", g$id, d)$p)
}

expect_kept <- function(s, id, head = "Kept \"left\"", foot = "Kept foot", note = "my note") {
  expect_identical(kept_left(s, "header", id)[1L], head)
  expect_identical(kept_left(s, "footer", id), foot)
  expect_identical(band(s$planner, "titles", id)$note[1L], note)
}

# every file of the study, with when it was written
written <- function(path) {
  f <- sort(list.files(path, recursive = TRUE))
  stats::setNames(sprintf("%.6f", as.numeric(file.mtime(file.path(path, f)))), f)
}

report_file <- function(g) file.path(g$s$path, "spec", "outputs", paste0(g$id, ".yml"))
test_that("a kept line and a note: saved, opened and saved again with no change, no file is written", {
  skip_on_cran()
  g <- noted_saved()
  expect_kept(g$s, g$id)
  was <- written(g$s$path)
  state <- .read_state("SAMPLE-01", g$home)$planner$kept
  Sys.sleep(1.1)
  s <- suppressMessages(open_study("SAMPLE-01", home = g$home))
  expect_identical(s$spec$status, "same")
  expect_false(.unsaved(s, g$s))
  s <- suppressMessages(save_study(s, home = g$home, base = s))
  expect_identical(written(s$path), was)
  expect_identical(.read_state("SAMPLE-01", g$home)$planner$kept, state)
  expect_kept(s, g$id)
})

# a title line changed here and in the report's file, while another session
# saved a kept line: both answers of the question
test_that("an outside change of the report's file: each answer has the kept lines and the note", {
  skip_on_cran()
  g <- noted_saved()
  id <- g$id
  base <- g$s
  titled <- function(s, to) {
    d <- band(s$planner, "titles", id)
    d$left[1L] <- to
    s$planner <- .grid_write(s$planner, "titles", id, d)$p
    s
  }
  mine <- titled(kept_edit(base, "header", id, "mine, unsaved"), "Mine")
  # (another session: a kept line alone, then a hand edit of the report's file)
  suppressMessages(save_study(kept_edit(base, "footer", id, "theirs, saved"), home = g$home))
  f <- report_file(g)
  y <- readLines(f)
  expect_true(any(grepl("A title", y, fixed = TRUE)))
  writeLines(sub("A title", "From outside", y, fixed = TRUE), f)
  now <- suppressMessages(open_study("SAMPLE-01", home = g$home))
  m <- .merge_studies(base, mine, now, now$spec$files)
  expect_gt(length(m$conflicts), 0L)
  for (s in list(m$study, m$mine)) expect_kept(s, id, "mine, unsaved", "theirs, saved")
  expect_identical(band(m$study$planner, "titles", id)$left[1L], "From outside")
  expect_identical(band(m$mine$planner, "titles", id)$left[1L], "Mine")
})

test_that("a header switched off here and given lines outside: each answer has its own lines", {
  skip_on_cran()
  g <- kept_study()
  g <- grid_saved(g, g$s$planner)
  id <- g$id
  base <- g$s
  lines <- band(base$planner, "header", id)[, c("left", "center", "right")]
  mine <- base
  mine$planner <- switch_band(base$planner, id, "page_header", "FALSE")
  f <- report_file(g)
  y <- readLines(f)
  k <- which(y == "      left: Kept \"left\"" | grepl("Kept", y, fixed = TRUE) & grepl("left:", y))[1L]
  y[k] <- sub("left:.*$", "left: From outside", y[k])
  writeLines(y, f)
  now <- suppressMessages(open_study("SAMPLE-01", home = g$home))
  m <- .merge_studies(base, mine, now, now$spec$files)
  expect_gt(length(m$conflicts), 0L)
  # the files': its header is on, with its own lines, and none is kept beside
  expect_identical(band(m$study$planner, "header", id)$left[1L], "From outside")
  expect_identical(nrow(.kept_rows(m$study$planner, "header", id)), 0L)
  # mine: switched off, the lines as they were, back when on again
  expect_identical(band(m$mine$planner, "header", id)[, c("left", "center", "right")], lines)
  on <- switch_band(m$mine$planner, id, "page_header", NA)
  expect_identical(band(on, "header", id)[, c("left", "center", "right")], lines)
})

# a changed copy of the series: every report is read again, at an opening and
# before a save
test_that("a changed series copy: the kept lines and the note stay when the reports are read again", {
  skip_on_cran()
  g <- noted_saved()
  id <- g$id
  f <- file.path(.series_copy_root(g$s$path), "tflspec_v1", "series.yml")
  y <- readLines(f, encoding = "UTF-8")
  expect_true(any(grepl("conf_level: 0.95", y, fixed = TRUE)))
  writeLines(sub("conf_level: 0.95", "conf_level: 0.9", y, fixed = TRUE), f, useBytes = TRUE)
  s <- suppressMessages(open_study("SAMPLE-01", home = g$home))
  expect_identical(s$spec$status, "adopted")
  expect_kept(s, id)
  expect_kept(suppressMessages(save_study(s, home = g$home)), id)
  expect_kept(suppressMessages(open_study("SAMPLE-01", home = g$home)), id)
})

test_that("another session saved a value of the series copy: an unsaved kept line survives the save", {
  skip_on_cran()
  g <- noted_saved()
  id <- g$id
  base <- g$s
  other <- base
  other$planner$series_edits <- list(tflspec_v1 = list(conf_level = "0.9"))
  suppressMessages(save_study(other, home = g$home))
  mine <- kept_edit(base, "header", id, "mine, unsaved")
  s <- suppressMessages(save_study(mine, home = g$home, base = base))
  expect_kept(s, id, "mine, unsaved")
  expect_kept(suppressMessages(open_study("SAMPLE-01", home = g$home)), id, "mine, unsaved")
})

test_that("undo after a save: the grid's rows of before are written back and saved", {
  skip_on_cran()
  g <- noted_saved()
  id <- g$id
  head <- band(g$s$planner, "header", id)
  titles <- band(g$s$planner, "titles", id)
  s <- kept_edit(g$s, "header", id, "typed, then undone")
  d <- titles
  d$note[1L] <- "another note"
  s$planner <- .grid_write(s$planner, "titles", id, d)$p
  g <- grid_saved(g, s$planner)
  p <- .grid_write(g$s$planner, "header", id, head)$p
  g <- grid_saved(g, .grid_write(p, "titles", id, titles)$p)
  expect_kept(g$s, id)
  # the switch undone after it was saved
  g <- grid_saved(g, switch_band(g$s$planner, id, "page_header", NA))
  expect_identical(band(g$s$planner, "header", id)$left, head$left)
  g <- grid_saved(g, switch_band(g$s$planner, id, "page_header", "FALSE"))
  expect_kept(g$s, id)
})

test_that("copy, rename and remove of a report, saved and opened: its kept lines and note with it", {
  skip_on_cran()
  g <- noted_saved()
  id <- g$id
  g <- grid_saved(g, copy_output(g$s$planner, id, "T-COPY"))
  expect_kept(g$s, id)
  expect_kept(g$s, "T-COPY")
  g <- grid_saved(g, rename_output(g$s$planner, "T-COPY", "T-NEW"))
  expect_kept(g$s, "T-NEW")
  expect_identical(nrow(.kept_rows(g$s$planner, "header", "T-COPY")), 0L)
  g <- grid_saved(g, remove_output(g$s$planner, "T-NEW"))
  expect_kept(g$s, id)
  expect_false("T-NEW" %in% unlist(lapply(g$s$planner$kept, `[[`, "output_id")))
})

# (the files gave a switched-off header lines of their own: taken in, its kept
# lines go -- left out, the study is as before, with them)
test_that("a change of a report's file left out at opening: the lines kept for its header are there again", {
  skip_on_cran()
  g <- noted_saved()
  id <- g$id
  f <- report_file(g)
  y <- readLines(f)
  expect_true(any(grepl("header: !unset ''", y, fixed = TRUE)))
  writeLines(sub("header: !unset ''", "header:\n    '1':\n      left: From outside", y, fixed = TRUE), f)
  s <- suppressMessages(open_study("SAMPLE-01", home = g$home))
  expect_identical(s$spec$status, "adopted")
  out <- suppressMessages(.apply_adoption(s, character(), home = g$home))
  expect_kept(out, id)
  expect_kept(suppressMessages(open_study("SAMPLE-01", home = g$home)), id)
})

# (the app's save holds a refused report back and saves the rest: a kept row is
# nothing it could save beside it)
test_that("a refused report and a kept row alone: the app's save stops and says the report", {
  skip_on_cran()
  g <- grid_study()
  g <- grid_saved(g, g$s$planner)
  p <- rows_added(g$s$planner, "variables", "T-14-1-1C", list(c(label = "no variable yet")))$p
  args <- list(continuous = "AGE", value_labels = list(SEX = "Woman"))
  g$s$planner <- .spec_add_output(p, tflspec::tfl_output(
    "T-VL", "table", template = list(name = "tflspec_v1/t_dm_baseline", args = args)))
  was <- spec_bytes(g$s$path)
  e <- tryCatch(suppressMessages(.save_study(g$s, g$home, hold = TRUE)), error = identity)
  expect_s3_class(e, "error")
  expect_identical(e$refused_report, "T-VL")
  expect_identical(spec_bytes(g$s$path), was)
})
