# A template report's column header argument (spec tflplanner 3-9-1-1): read
# as the designer shows it, and made to fit when the other arguments change

header_study <- function(home) {
  s <- suppressMessages(sample_study_copy(home))
  # (its copy of the series: tflspec's as installed)
  file.copy(list.files(tflspec::tfl_series_dir("tflspec_v1"), full.names = TRUE),
            file.path(tflspec::.study_series_root(s$path), "tflspec_v1"), recursive = TRUE, overwrite = TRUE)
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(
    "T-HDR", "table", label = "Demographics",
    template = list(name = "tflspec_v1/t_summary",
                    args = list(population = "SAF", by = "TRT01A", continuous = "AGE", total = TRUE))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "Demographics", population = "SAF")
  suppressWarnings(suppressMessages(save_study(s, home = home)))
}

test_that("the header argument: known by its type, read as the automatic one until it is edited", {
  skip_on_cran()
  prm <- .tpl_params("tflspec_v1/t_summary")
  expect_identical(names(prm)[vapply(prm, .tpl_is_header, NA)], "col_header")
  s <- header_study(local_home())
  f <- .header_arg_read(s$planner, "T-HDR", NULL)
  expect_false(f$edited)
  expect_identical(f$keys, "TRT01A")
  # only read, it is the automatic one still
  expect_identical(.header_list(header_write(header_read(f$cells, f$keys))), f$auto)
  # the line of the column variable is needed, no other
  n <- header_line_needs(length(unique(f$cells$line)), f$names)
  expect_identical(n[!is.na(n)], "TRT01A")
})

test_that("an edited header follows the columns: a line for a new variable, none for one gone, the texts kept", {
  skip_on_cran()
  # (no page here to say that the card is drawn: `by` as it was is an edit)
  old_win <- options(tflplanner.tpl_stale_window = 0)
  on.exit(options(old_win), add = TRUE)
  home <- local_home()
  s <- header_study(home)
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    session$setInputs(target = "T-HDR", nav = "make", step = "content", content_nav = "content")
    args <- function() .tpl_of(rv$p, "T-HDR")$args
    cells <- .header_arg_read(rv$p, "T-HDR", NULL)$auto
    k <- which(vapply(cells, function(x) identical(x$text, "Characteristic"), NA))
    cells[[k]]$text <- "Variable"
    texts <- function() vapply(args()$col_header, function(x) x$text %||% "", "")
    session$setInputs(tpl_step_next = list(id = "T-HDR", n = 1L))
    a <- args()
    a$col_header <- cells
    rv$p <- .write_report_population(rv$p, "T-HDR", NULL, output = .tpl_output(rv$p, "T-HDR", a))
    session$flushReact()
    # a second column variable
    first <- args()$col_header
    session$setInputs(tpl_tflspec_v1_t_summary__by = c("TRT01A", "SEX"))
    expect_identical(unlist(args()$by), c("TRT01A", "SEX"))
    expect_true("Variable" %in% texts())
    now <- .header_arg_read(rv$p, "T-HDR", args()$col_header)
    expect_true(now$edited)
    expect_setequal(stats::na.omit(now$names$variable), c("TRT01A", "SEX"))
    # and one again
    session$setInputs(tpl_tflspec_v1_t_summary__by = "TRT01A")
    expect_true("Variable" %in% texts())
    now <- .header_arg_read(rv$p, "T-HDR", args()$col_header)
    expect_identical(unique(stats::na.omit(now$names$variable)), "TRT01A")
    # (the header it was, the arm on one line)
    expect_identical(now$cells, .header_arg_read(rv$p, "T-HDR", first)$cells)
    # back to the automatic one, which follows by itself
    session$setInputs(tpl_revert = "col_header")
    expect_null(args()$col_header)
  }))
})

test_that("a template with no automatic header (a company's own, an older copy): the plain table of cells", {
  skip_on_cran()
  home <- local_home()
  s <- header_study(home)
  f <- file.path(tflspec::.study_series_root(s$path), "tflspec_v1", "templates", "t_summary.yml")
  x <- readLines(f, encoding = "UTF-8", warn = FALSE)
  # as such a template has it: the header an argument with a default, the
  # content's cells the argument itself
  i <- grep("^  col_header:", x)
  at <- grep("^    default: ~", x)
  at <- at[at > i][1L]
  x <- append(x[-at], c("    default:", "      - {line: \"1\", cols: row_label, text: Item}",
                        "      - {line: \"1\", cols: .values, span: each, text: \"{col}\"}"), at - 1L)
  x <- gsub("\"{summary_header}\"", "\"{col_header}\"", x, fixed = TRUE)
  x <- x[!grepl("^  (col_header_(auto|keys|must|off)|summary_header): ", x)]
  writeLines(x, f, useBytes = TRUE)
  rm(list = ls(.arg_defs_cache, all.names = TRUE), envir = .arg_defs_cache)
  s <- suppressWarnings(suppressMessages(open_study(s$path, home = home)))
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    session$setInputs(target = "T-HDR", step = "content")
    prm <- .tpl_params("tflspec_v1/t_summary")$col_header
    expect_true(prm$no_auto)
    # (tpl_widget() is a function of the server's environment)
    env <- Filter(function(e) is.environment(e) && exists("tpl_widget", envir = e),
                  lapply(session$userData, function(x) if (is.function(x)) environment(x) else x))
    tpl_widget <- get("tpl_widget", envir = env[[1L]])
    expect_false(.tpl_is_header(prm))
    h <- as.character(tpl_widget("x", prm, NULL))
    expect_match(h, "rp-tbl", fixed = TRUE)
    expect_match(h, "Item", fixed = TRUE)
    expect_false(grepl("__hdr|tfl_col_header", h))
    expect_false(grepl("no automatic column header", h, fixed = TRUE))
    # none written yet: said
    prm["default"] <- list(NULL)
    h <- as.character(tpl_widget("x", prm, NULL))
    expect_match(h, "rp-tbl-addrow", fixed = TRUE)
    expect_match(h, "no automatic column header", fixed = TRUE)
    # a header written stays, whatever else of the report is changed
    cells <- list(list(line = "1", cols = "row_label", text = "Mine"))
    a <- .tpl_of(rv$p, "T-HDR")$args
    a$col_header <- cells
    fit <- .header_args_fitted(rv$p, "T-HDR", a, "tflspec_v1/t_summary")
    expect_identical(fit, list(args = a))
  }))
})
