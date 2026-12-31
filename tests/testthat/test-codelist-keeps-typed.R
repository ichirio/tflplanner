# A code list or the Total column written on the screen makes the report's
# view again only where it changes it: what was typed elsewhere stays.
grid_edit2 <- function(session, output, id, row, values) {
  w <- jsonlite::fromJSON(output[[id]], simplifyVector = FALSE)$x
  hdr <- unlist(w$colHeaders)
  data <- w$data
  changes <- list()
  for (col in names(values)) {
    j <- match(col, hdr)
    changes <- c(changes, list(list(row - 1L, col, data[[row]][[j]], values[[col]])))
    data[[row]][[j]] <- values[[col]]
  }
  v <- list(list(data = data, changes = list(event = "afterChange", changes = changes),
                 params = list(planner_key = w$planner_key, rClass = "data.frame",
                               rColHeaders = as.list(hdr), rColClasses = w$rColClasses,
                               rDataDim = list(length(data), length(hdr)))))
  names(v) <- id
  do.call(session$setInputs, v)
}

# cells of the first row of a report's rows of a sheet (a new row where it has none)
typed_cells <- function(p, sheet, ...) {
  d <- sheet_rows(p, sheet, "T1")
  if (!nrow(d)) d[1L, ] <- NA_character_
  for (cn in names(list(...))) d[[cn]][1L] <- list(...)[[cn]]
  set_sheet_rows(p, sheet, "T1", d)
}

# a study of one table with a list of SEX; `typed` is done on the screen,
# then a label of the list is edited: the report's rows of `sheets` then
typed_then_code_edit <- function(typed, sheets) {
  p <- with_plan(add_output(new_planner(), "T1", type = "table", description = "one"), "T1")
  p <- set_codelist(p, "T1", data.frame(variable = "SEX", value = c("F", "M"),
                                        label = c("Female", "Male"), order = c("1", "2")))
  new_study("S1", planner = p)
  got <- NULL
  shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    session$setInputs(target = "T1", nav = "make", step = "page")
    typed(session, output, rv)
    session$setInputs(cl21_open = 1, cl21_all = TRUE)
    grid_edit2(session, output, "cl21_hot", 1L, list(label = "Woman"))
    got <<- lapply(stats::setNames(nm = c("codelists", sheets)),
                   function(s) sheet_rows(rv$p, s, "T1"))
  })
  expect_identical(got$codelists$label, c("Woman", "Male"))
  got
}

test_that("a header row with no line number stays through a code list edit, with a margin and a width", {
  local_home()
  got <- typed_then_code_edit(function(session, output, rv) {
    rv$p <- typed_cells(rv$p, "header", left = "Typed")
    rv$p <- typed_cells(rv$p, "page", margin_top_in = "1.75")
    # (a width the report's object does not have yet)
    rv$p <- .spec_set_item(rv$p, "T1", "plan_columns", list(widths = list(row_label = 3.5)))
  }, c("header", "page", "columns"))
  expect_identical(got$header$left, "Typed")
  expect_identical(got$page$margin_top_in, "1.75")
  expect_identical(got$columns$rel_width, "3.5")
})

test_that("header rows stay through a code list edit while the page header is off", {
  local_home()
  got <- typed_then_code_edit(function(session, output, rv) {
    rv$p <- typed_cells(rv$p, "header", line = "1", left = "Typed")
    rv$p <- typed_cells(rv$p, "report", page_header = "FALSE")
  }, c("header", "report"))
  expect_identical(got$header$left, "Typed")
  expect_identical(got$report$page_header, "FALSE")
})

test_that("the Total column, on and off, leaves a note typed on another sheet", {
  local_home()
  p <- with_plan(add_output(new_planner(), "T1", type = "table", description = "one"), "T1")
  p <- .spec_set_item(p, "T1", "table_plan", list(cols = "TRT01A"))
  s <- new_study("S1", planner = rows_planner(p))
  typed <- set_sheet_rows(s$planner, "columns", "T1",
                          data.frame(column = "row_label", rel_width = "3.5", note = "Typed"))
  on <- set_total_column(typed, "T1")
  off <- set_total_column(on, "T1", NULL)
  expect_identical(sheet_rows(on, "columns", "T1")$note, "Typed")
  expect_identical(sheet_rows(off, "columns", "T1")$note, "Typed")
  expect_identical(sheet_rows(on, "tables", "T1")$total, "Total")
  expect_identical(sheet_rows(off, "tables", "T1")$total, NA_character_)
})

test_that("what was typed stays through an open of a report that takes a study list by reference", {
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  id <- s$meta$study_id
  r <- "14.1.1"
  o <- .spec_output(s$planner, r)
  o$codelists$SEX <- list(list = "SEX")
  s$planner <- .spec_set_output(s$planner, r, o)
  suppressMessages(save_study(s))
  s <- suppressMessages(open_study(id))
  p <- .pgs_set_line(s$planner, r, "header", "1", left = "Typed")
  s$planner <- set_sheet_rows(p, "columns", r,
                              data.frame(column = "row_label", rel_width = "3.5", note = "Typed"))
  suppressMessages(save_study(s))
  p <- suppressMessages(open_study(id))$planner
  expect_identical(sheet_rows(p, "header", r)$left, "Typed")
  expect_identical(sheet_rows(p, "columns", r)$note, "Typed")
  expect_identical(unique(sheet_rows(p, "codelists", r)$list), "SEX")
})

test_that("the starting writes (fill, presets) leave a note typed on another sheet", {
  local_home()
  p <- with_plan(add_output(new_planner(), "T1", type = "table", description = "one"), "T1")
  s <- new_study("S1", planner = p)
  typed <- set_sheet_rows(s$planner, "columns", "T1",
                          data.frame(column = "row_label", rel_width = "3.5", note = "Typed"))
  meta <- list(keys = list(TRT01A = c("A", "B")), by = "TRT01A", hierarchy = character(),
               variables = data.frame(variable = "AGEGR1", n_levels = 2L, levels = "<65 | >=65",
                                      label = "Age group"))
  wrote <- list(fill_variables(typed, "T1", meta),
                add_preset(typed, "T1", names(cell_presets())[1L], variable = "AGE"),
                add_preset(typed, "T1", names(header_presets())[1L]))
  for (x in wrote) expect_identical(sheet_rows(x, "columns", "T1")$note, "Typed")
})

# the grids drawn again from the report, as when they are opened again (a
# test's grid does not keep what was typed into it, a browser's does)
again <- function(session, rv) {
  rv$ver <- shiny::isolate(rv$ver) + 1
  session$flushReact()
}

# a study of one table with a list of SEX, its "All code lists..." grid open
code_grid <- function(run, env = parent.frame()) {
  local_home(env)
  p <- with_plan(add_output(new_planner(), "T1", type = "table", description = "one"), "T1")
  p <- set_codelist(p, "T1", data.frame(variable = "SEX", value = c("F", "M"),
                                        label = c("Female", "Male"), order = c("1", "2")))
  new_study("S1", planner = p)
  shiny::testServer(server_for("S1"), {
    session$setInputs(target = "T1", nav = "make", step = "page")
    session$setInputs(cl21_open = 1, cl21_all = TRUE)
    run(session, output, session$userData$rv)
  })
}
saved_and_opened <- function(rv) {
  st <- rv$study
  st$planner <- rv$p
  suppressMessages(save_study(st))
  suppressMessages(open_study("S1"))$planner
}

test_that("a note typed on a code list row stays: the grid opened again, a label edit, a save", {
  code_grid(function(session, output, rv) {
    grid_edit2(session, output, "cl21_hot", 1L, list(note = "Typed"))
    expect_identical(sheet_rows(rv$p, "codelists", "T1")$note, c("Typed", NA))
    again(session, rv)
    expect_match(output$cl21_hot, "Typed", fixed = TRUE)
    grid_edit2(session, output, "cl21_hot", 2L, list(label = "Man"))
    d <- sheet_rows(saved_and_opened(rv), "codelists", "T1")
    expect_identical(d$label, c("Female", "Man"))
    expect_identical(d$note, c("Typed", NA))
    # and taken away again
    again(session, rv)
    grid_edit2(session, output, "cl21_hot", 1L, list(note = ""))
    expect_identical(sheet_rows(rv$p, "codelists", "T1")$note, c(NA_character_, NA))
  })
})

test_that("a row whose value is cleared stays on the screen, not in the list, until the value comes", {
  code_grid(function(session, output, rv) {
    grid_edit2(session, output, "cl21_hot", 1L, list(value = ""))
    d <- sheet_rows(rv$p, "codelists", "T1")
    expect_identical(d$value, c(NA, "M"))
    expect_identical(d$label, c("Female", "Male"))
    expect_identical(vapply(.spec_output(rv$p, "T1")$codelists$SEX, `[[`, "", "value"), "M")
    expect_identical(sheet_rows(saved_and_opened(rv), "codelists", "T1")$label, c("Female", "Male"))
    again(session, rv)
    grid_edit2(session, output, "cl21_hot", 1L, list(value = "F"))
    l <- .spec_output(rv$p, "T1")$codelists$SEX
    expect_identical(vapply(l, `[[`, "", "value"), c("F", "M"))
    expect_identical(vapply(l, `[[`, "", "label"), c("Female", "Male"))
    # every value cleared: no list of the variable is left in the report
    again(session, rv)
    grid_edit2(session, output, "cl21_hot", 1L, list(value = ""))
    again(session, rv)
    grid_edit2(session, output, "cl21_hot", 2L, list(value = ""))
    expect_identical(sheet_rows(rv$p, "codelists", "T1")$label, c("Female", "Male"))
    expect_length(.spec_output(rv$p, "T1")$codelists, 0L)
  })
})
