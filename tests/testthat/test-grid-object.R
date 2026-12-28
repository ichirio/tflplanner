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
    expect_identical(nrow(w$pending), 0L)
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
      expect_identical(nrow(w$pending), 0L)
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
    expect_identical(rv$p, before)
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
