# The settings the page step's form took over from the sheets' grids
# (tflplanner#1513): pressed on the form, saved, there when the study is
# opened again; taken back, the file as before byte for byte

pf_study <- function(env = parent.frame()) {
  home <- local_home(env)
  s <- suppressMessages(sample_study_copy(home))
  list(home = home, s = s)
}
# the page step of `target`, `steps` run in it with edit() (a field) and
# save()
pf_run <- function(s, target, steps) {
  suppressWarnings(suppressMessages(shiny::testServer(
    function(input, output, session) app_server(input, output, session, s), {
      session$setInputs(target = target, nav = "make", step = "page")
      session$elapse(3000)
      invisible(output$page_form$html)
      id <- if (identical(target, .default_rows)) "" else target
      n <- 0L
      press <- function(input_name, x) {
        do.call(session$setInputs, stats::setNames(list(c(list(target = id), x)), input_name))
        session$elapse(3000)
        output$page_form$html
      }
      steps(list(
        edit = function(kind, value, fn = "", arg = "", name = "", band = "", line = "", part = "")
          press("pg_edit", list(kind = kind, fn = fn, arg = arg, name = name, band = band,
                                line = line, part = part, value = value, n = n <- n + 1L)),
        act = function(act, name = "", value = "", fn = "", arg = "", band = "", line = "")
          press("pg_act", list(act = act, name = name, value = value, fn = fn, arg = arg,
                               band = band, line = line, n = n <- n + 1L)),
        form = function() output$page_form$html,
        save = function() {
          session$setInputs(save = n <- n + 1L)
          session$elapse(3000)
        },
        planner = function() session$userData$rv$p))
    })))
}
pf_again <- function(x) suppressMessages(open_study(x$s$meta$study_id, home = x$home))$planner

test_that("the continued title of a table's later pages: written, in the program, taken back", {
  skip_on_cran()
  x <- pf_study()
  id <- "T-14-1-1"
  f <- file.path(x$s$path, "spec", "outputs", paste0(id, ".yml"))
  before <- readBin(f, "raw", 1e6)
  pf_run(x$s, id, function(do) {
    expect_match(do$form(), 'data-arg="cont_title"', fixed = TRUE)
    # (one table with none of these in its file: no field for them)
    for (a in c("page_break", "space_before", "first_rows")) {
      expect_false(grepl(paste0('data-arg="', a, '"'), do$form(), fixed = TRUE), info = a)
    }
    do$edit("arg", "(continued)", fn = "rtf_tables", arg = "cont_title")
    do$save()
  })
  p <- pf_again(x)
  expect_identical(page_arg(p, id, "rtf_tables", "cont_title"), "(continued)")
  prog <- paste(readLines(file.path(x$s$path, study_layout()[["programs_tfl"]], report_info(p, id)$program)), collapse = "\n")
  expect_match(prog, 'cont_title = "(continued)"', fixed = TRUE)
  x$s$planner <- p
  pf_run(x$s, id, function(do) {
    do$edit("arg", "", fn = "rtf_tables", arg = "cont_title")
    do$save()
  })
  expect_identical(readBin(f, "raw", 1e6), before)
})

test_that("the names of a report's RTF file and program: written, the file and program made so, taken back", {
  skip_on_cran()
  x <- pf_study()
  id <- "T-14-1-1"
  toc <- file.path(x$s$path, "spec", "toc.yml")
  before <- readBin(toc, "raw", 1e6)
  was <- report_info(x$s$planner, id)
  pf_run(x$s, id, function(do) {
    html <- do$form()
    expect_match(html, 'data-kind="toc" data-name="file"', fixed = TRUE)
    do$edit("toc", "t_demog.rtf", name = "file")
    do$edit("toc", "t_demog.R", name = "program")
    expect_identical(report_info(do$planner(), id)$program, "t_demog.R")
    do$save()
  })
  p <- pf_again(x)
  now <- report_info(p, id)
  expect_identical(basename(now$file), "t_demog.rtf")
  expect_identical(now$program, "t_demog.R")
  f <- file.path(x$s$path, study_layout()[["programs_tfl"]], "t_demog.R")
  expect_true(file.exists(f))
  expect_match(paste(readLines(f), collapse = "\n"), "t_demog.rtf", fixed = TRUE)
  x$s$planner <- p
  pf_run(x$s, id, function(do) {
    do$edit("toc", "", name = "file")
    do$edit("toc", "", name = "program")
    do$save()
  })
  expect_identical(readBin(toc, "raw", 1e6), before)
  expect_identical(report_info(pf_again(x), id), was)
})

test_that("Study standard: the study's own values to insert are added, changed and removed", {
  skip_on_cran()
  x <- pf_study()
  f <- file.path(x$s$path, .study_file())
  before <- readBin(f, "raw", 1e6)
  pf_run(x$s, .default_rows, function(do) {
    html <- do$act("token_add", name = "CUTOFF", value = "2026-01-31")
    expect_match(html, "{CUTOFF}", fixed = TRUE)
    html <- do$edit("token", "2026-02-28", name = "CUTOFF")
    expect_match(html, 'value="2026-02-28"', fixed = TRUE)
    do$save()
  })
  p <- pf_again(x)
  expect_identical(p$spec$study$study$tokens$CUTOFF, "2026-02-28")
  x$s$planner <- p
  pf_run(x$s, .default_rows, function(do) {
    expect_false(grepl("{CUTOFF}", do$act("token_reset", name = "CUTOFF"), fixed = TRUE))
    do$save()
  })
  expect_identical(readBin(f, "raw", 1e6), before)
})

test_that("keys of the file stay when the form is edited beside them", {
  skip_on_cran()
  x <- pf_study()
  id <- "T-14-1-1"
  s <- x$s
  # a line's own height, the titles' own text style, a second font, the
  # table's place on the page
  o <- s$planner$spec$outputs[[id]]
  o$page$footnotes <- list("1" = list(left = "A note", row_height_twips = 300L))
  o$page$rtf_style <- list(titles = list(bold = TRUE))
  o$page$rtf_document <- list(font_table = list(list(name = "Courier New"), list(name = "MS Mincho")))
  o$page$rtf_tables <- list(page_break = FALSE, space_before = 2L, first_rows = 12L)
  s$planner <- .spec_set_output(s$planner, id, o, page_only = TRUE)
  save_study(s)
  f <- file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
  kept <- function() {
    y <- paste(readLines(f), collapse = "\n")
    for (k in c("row_height_twips: 300", "bold: true", "MS Mincho", "page_break: false", "space_before: 2",
                "first_rows: 12")) expect_match(y, k, fixed = TRUE)
  }
  kept()
  x$s <- s
  x$s$planner <- pf_again(x)
  pf_run(x$s, id, function(do) {
    for (a in .pgs_flow_keys) expect_match(do$form(), paste0('data-arg="', a, '"'), fixed = TRUE)
    do$edit("arg", "A4", fn = "rtf_page", arg = "paper_size")
    do$edit("arg", "TRUE", fn = "rtf_tables", arg = "auto_title")
    do$save()
  })
  kept()
})

test_that("the report's remark (`note:`): written, there when opened again, taken back", {
  skip_on_cran()
  x <- pf_study()
  id <- "T-14-1-1"
  f <- file.path(x$s$path, "spec", "outputs", paste0(id, ".yml"))
  note <- function(p) p$spec$outputs[[id]]$note
  was <- note(x$s$planner)
  before <- readBin(f, "raw", 1e6)
  pf_run(x$s, id, function(do) {
    expect_match(do$form(), 'data-kind="note"', fixed = TRUE)
    do$edit("note", "Ask the statistician")
    do$save()
  })
  p <- pf_again(x)
  expect_identical(note(p), "Ask the statistician")
  x$s$planner <- p
  pf_run(x$s, id, function(do) {
    do$edit("note", was %||% "")
    do$save()
  })
  expect_identical(note(pf_again(x)), was)
  expect_identical(readBin(f, "raw", 1e6), before)
})

test_that("Study standard: the study's file names are set, in the study's file and programs, taken back", {
  skip_on_cran()
  x <- pf_study()
  id <- "T-14-1-1"
  f <- file.path(x$s$path, .study_file())
  before <- readBin(f, "raw", 1e6)
  pf_run(x$s, .default_rows, function(do) {
    expect_match(do$form(), 'data-key="toc:file"', fixed = TRUE)
    html <- do$edit("toc", "{output_id}_v2.rtf", name = "file")
    expect_match(html, 'value="{output_id}_v2.rtf"', fixed = TRUE)
    do$edit("toc", "r_{output_id}.R", name = "program")
    do$save()
  })
  p <- pf_again(x)
  expect_identical(p$spec$study$study$settings$file, "{output_id}_v2.rtf")
  expect_identical(p$spec$study$study$settings$program, "r_{output_id}.R")
  expect_identical(basename(report_info(p, id)$file), paste0(id, "_v2.rtf"))
  expect_identical(report_info(p, id)$program, paste0("r_", id, ".R"))
  expect_true(file.exists(file.path(x$s$path, study_layout()[["programs_tfl"]], paste0("r_", id, ".R"))))
  x$s$planner <- p
  pf_run(x$s, .default_rows, function(do) {
    # (what the sample says itself, typed again; the program's: none)
    do$edit("toc", "{output_id}.rtf", name = "file")
    do$edit("toc", "{output_id}.R", name = "program")
    do$save()
  })
  p <- pf_again(x)
  expect_identical(p$spec$study$study$settings$file, "{output_id}.rtf")
  expect_identical(report_info(p, id)$program, paste0(id, ".R"))
})

test_that("a report of several objects: each object's place on the page, never first_rows with a new page", {
  skip_on_cran()
  x <- pf_study()
  id <- "T-14-1-1"
  s <- x$s
  o <- s$planner$spec$outputs[[id]]
  items <- o$content
  o$content <- list(tflspec::tfl_plot("first", items, input = "ard", form = "map"),
                    tflspec::tfl_plot("again", items, input = "ard", form = "map"))
  o$page$layout <- list(list(object = "first"), list(object = "again"))
  s$planner <- .spec_set_output(s$planner, id, o)
  save_study(s)
  f <- file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
  before <- readBin(f, "raw", 1e6)
  x$s <- s
  x$s$planner <- pf_again(x)
  input_of <- function(html, object, arg) {
    m <- regmatches(html, gregexpr("<(input|select)[^>]*>", html))[[1L]]
    m[grepl(sprintf('data-arg="%s"', arg), m, fixed = TRUE) &
        grepl(sprintf('data-name="%s"', object), m, fixed = TRUE)]
  }
  row <- function(do, arg, value) do$edit("row", value, name = "again", arg = arg)
  pf_run(x$s, id, function(do) {
    html <- do$form()
    # (the first object always starts a page: nothing to set there but the title)
    for (a in .pgs_flow_keys) expect_length(input_of(html, "first", a), 0)
    expect_length(input_of(html, "first", "cont_title"), 1)
    for (a in c(.pgs_flow_keys, "cont_title")) expect_length(input_of(html, "again", a), 1)
    # (rtf_tables: cont_title is not read of a layout: no field without a value)
    expect_false(grepl('data-fn="rtf_tables" data-arg="cont_title"', html, fixed = TRUE))
    expect_match(input_of(html, "again", "first_rows"), "disabled", fixed = TRUE)
    html <- row(do, "page_break", "FALSE")
    expect_no_match(input_of(html, "again", "first_rows"), "disabled", fixed = TRUE)
    # (a number rtf_tables() refuses is not written)
    row(do, "first_rows", "0")
    expect_null(do$planner()$spec$outputs[[id]]$page$layout[[2L]]$first_rows)
    html <- row(do, "first_rows", "3")
    # ... and with it set a new page cannot be chosen
    expect_match(html, '<option value="TRUE" disabled>', fixed = TRUE)
    do$save()
  })
  p <- pf_again(x)
  expect_identical(p$spec$outputs[[id]]$page$layout[[2L]],
                   list(object = "again", page_break = FALSE, first_rows = 3L))
  prog <- paste(readLines(file.path(x$s$path, study_layout()[["programs_tfl"]], report_info(p, id)$program)), collapse = "\n")
  expect_match(prog, "page_break = FALSE", fixed = TRUE)
  expect_match(prog, "first_rows = 3", fixed = TRUE)
  x$s$planner <- p
  pf_run(x$s, id, function(do) {
    row(do, "first_rows", "")
    row(do, "page_break", "")
    do$save()
  })
  expect_identical(readBin(f, "raw", 1e6), before)
})

test_that("a table's own place on the page: its fields where the file says them, locked together", {
  skip_on_cran()
  x <- pf_study()
  id <- "T-14-1-1"
  s <- x$s
  o <- s$planner$spec$outputs[[id]]
  o$page$rtf_tables <- list(first_rows = 12L)
  s$planner <- .spec_set_output(s$planner, id, o, page_only = TRUE)
  html <- as.character(.page_form_ui(s$planner, id, identity))
  expect_match(html, 'data-arg="page_break"', fixed = TRUE)
  expect_false(grepl('data-arg="space_before"', html, fixed = TRUE))
  # (the file has the pair that stops the program: said, and only FALSE to choose)
  expect_match(html, "first_rows with a new page stops the program", fixed = TRUE)
  expect_match(html, '<option value="TRUE" disabled>', fixed = TRUE)
})

test_that("a band's lines change places with their cells and height; not with a line not written here", {
  skip_on_cran()
  x <- pf_study()
  id <- "T-14-1-1"
  s <- x$s
  p <- set_page_line(s$planner, id, "footnotes", "1", left = "one")
  p <- set_page_line(p, id, "footnotes", "2", center = "two")
  p <- .pgs_set_line_height(p, id, "footnotes", "2", 300L)
  s$planner <- p
  save_study(s)
  f <- file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
  before <- readBin(f, "raw", 1e6)
  x$s <- s
  x$s$planner <- pf_again(x)
  lines <- function(p) .pgs_lines(.pgs_spec(p), id, "footnotes")
  own <- function(p) .pgs_layers(.pgs_spec(p), id)$own$footnotes
  # (a line of the study standard: its buttons say why they do nothing)
  d <- .pgs_lines(.pgs_spec(x$s$planner), id, "header")
  expect_match(.pgs_no_move(d, 2L, -1L), "not written here", fixed = TRUE)
  expect_match(.pgs_no_move(lines(x$s$planner), 1L, -1L), "No line to change places with", fixed = TRUE)
  pf_run(x$s, id, function(do) {
    html <- do$form()
    expect_match(html, 'data-act="down" title="Move the line down" data-band="footnotes" data-line="1"', fixed = TRUE)
    expect_false(grepl('data-act="up" title="Move the line up" data-band="footnotes" data-line="1"', html, fixed = TRUE))
    expect_false(grepl('data-act="down" title="Move the line down" data-band="header"', html, fixed = TRUE))
    do$act("down", band = "footnotes", line = "1")
    expect_identical(lines(do$planner())$center, c("two", NA))
    expect_identical(lines(do$planner())$left, c(NA, "one"))
    expect_identical(own(do$planner())[["1"]]$row_height_twips, 300L)
    expect_null(own(do$planner())[["2"]]$row_height_twips)
    do$act("up", band = "footnotes", line = "2")
    do$save()
  })
  expect_identical(readBin(f, "raw", 1e6), before)
  # a line's own height: its field, in the program, taken back
  pf_run(x$s, id, function(do) {
    html <- do$edit("height", "-1", band = "footnotes", line = "1")
    expect_null(own(do$planner())[["1"]]$row_height_twips)
    do$edit("height", "400", band = "footnotes", line = "1")
    do$save()
  })
  p <- pf_again(x)
  expect_identical(own(p)[["1"]], list(left = "one", row_height_twips = 400L))
  prog <- paste(readLines(file.path(x$s$path, study_layout()[["programs_tfl"]], report_info(p, id)$program)), collapse = "\n")
  expect_match(prog, "row_height_twips = 400", fixed = TRUE)
  x$s$planner <- p
  pf_run(x$s, id, function(do) {
    do$edit("height", "", band = "footnotes", line = "1")
    do$save()
  })
  expect_identical(readBin(f, "raw", 1e6), before)
})

test_that("lines that cover the study standard's: moved, nothing of the covered line comes through", {
  skip_on_cran()
  x <- pf_study()
  id <- "T-14-1-1"
  p <- x$s$planner
  lines <- function(p) .pgs_lines(.pgs_spec(p), id, "header")
  was <- lines(p)
  # (Change here on the first two lines of the standard's header)
  for (k in 1:2) p <- .pgs_set_line(p, id, "header", was$line[k], was$left[k], was$center[k], was$right[k])
  p <- .pgs_move_line(p, id, "header", was$line[1L], 1L)
  now <- lines(p)
  cells <- c("left", "center", "right")
  expect_identical(now$line, was$line)
  expect_identical(unlist(now[1L, cells]), unlist(was[2L, cells]))
  expect_identical(unlist(now[2L, cells]), unlist(was[1L, cells]))
  expect_identical(unlist(now[-(1:2), cells]), unlist(was[-(1:2), cells]))
  # a blank line moved over a written one: blank, not the standard's text
  p <- .pgs_set_line(p, id, "header", was$line[3L])
  p <- .pgs_move_line(p, id, "header", was$line[3L], -1L)
  now <- lines(p)
  expect_true(all(is.na(unlist(now[2L, cells]))))
  expect_identical(unlist(now[3L, cells]), unlist(was[1L, cells]))
})
