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

test_that("a header taken away ((none), !unset) is not drawn as the automatic one, and comes back", {
  skip_on_cran()
  home <- local_home()
  s <- header_study(home)
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    session$setInputs(target = "T-HDR", nav = "make", step = "content", content_nav = "content")
    args <- function() .tpl_of(rv$p, "T-HDR")$args
    said <- function() paste(as.character(output$tpl_tflspec_v1_t_summary__col_header__hdr$html), collapse = "")
    expect_no_match(said(), "No header is written: the table prints its column names.", fixed = TRUE)
    # the "(none)" button (its script says <id>__none, R/none_unset.R)
    session$setInputs(tpl_tflspec_v1_t_summary__col_header__none = TRUE)
    expect_true(.is_unset(args()$col_header))
    f <- .header_arg_read(rv$p, "T-HDR", args()$col_header)
    expect_true(f$none)
    expect_false(f$edited)
    expect_match(said(), "No header is written: the table prints its column names.", fixed = TRUE)
    # another argument changed: still none
    session$setInputs(tpl_tflspec_v1_t_summary__by = c("TRT01A", "SEX"))
    expect_true(.is_unset(args()$col_header))
    # back to the automatic one
    session$setInputs(tpl_revert = "col_header")
    expect_null(args()$col_header)
    expect_no_match(said(), "No header is written: the table prints its column names.", fixed = TRUE)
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

test_that("a series of one's own whose template has a col_header and no automatic one: two lines for two variables", {
  skip_on_cran()
  home <- local_home()
  st <- file.path(home, "STUDY-OWN")
  dir <- file.path(tflspec::.study_series_root(st), "own_series")
  dir.create(file.path(dir, "templates"), recursive = TRUE)
  writeLines(c("spec_version: 3", "study_id: STUDY-OWN"), file.path(st, "study.yml"))
  # (its page, as a company's series has one)
  writeLines(c("name: page_standard", "label: Page", "page:", "  rtf_page: {orientation: landscape}"),
             file.path(dir, "templates", "page_standard.yml"))
  writeLines(c("name: own_series", "label: Templates of one's own", "released: 2026-12-24", "fixes: []", "values: {}"),
             file.path(dir, "series.yml"))
  writeLines(c(
    "name: t_baseline", "label: Baseline", "params:",
    "  by: {type: list<column>, input: pick, choices: vars(adsl), required: true, step: analysis, tier: required}",
    "  categorical: {type: list<column>, input: pick, choices: vars(adsl), required: true, step: analysis, tier: required}",
    "  col_header:", "    type: rows<line, cols, span, text>", "    input: table", "    default: ~",
    "    step: content", "    tier: key", "    description: The column header, a row a cell.",
    "data:", "  - {id: adsl, from: ADSL}",
    "analysis:",
    "  - {id: CAT, method: categorical, data: adsl, by: [\"{by}\"], variables: \"{categorical}\"}",
    "content:",
    "  - table_plan: {cols: \"{by}\", rows: {group: variable}}",
    "  - plan_cells: {categorical: \"{n} ({p}%)\"}",
    "  - plan_col_header: {header: \"{col_header}\"}", "    id: header"),
    file.path(dir, "templates", "t_baseline.yml"))
  # (its cells write statistics, {n} ({p}%): the part files a series has)
  file.copy(file.path(tflspec::tfl_series_dir("tflspec_v1"), c("ard_methods.yml", "ard_statistics.yml")), dir)
  id <- "own_series/t_baseline"
  dir.create(file.path(st, "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
  writeLines(c("spec_version: 3", "id: T-OWN", "kind: table", "label: Baseline", "template:", paste("  name:", id),
               "  by: [TRT01A, SEX]", "  categorical: RACE"), file.path(st, "spec", "outputs", "T-OWN.yml"))
  s <- suppressWarnings(suppressMessages(open_study(st, home = home)))
  cells <- list(list(line = "1", cols = "row_label"), list(line = "1", cols = ".values", span = "TRT01A", text = "{col1}"),
                list(line = "2", cols = "row_label", text = "Item"), list(line = "2", cols = ".values", span = "each", text = "{col2}"))
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    session$setInputs(target = "T-OWN", nav = "make", step = "content", content_nav = "content")
    prm <- .tpl_params(id)$col_header
    expect_true(prm$no_auto)
    expect_false(.tpl_is_header(prm))
    env <- Filter(function(e) is.environment(e) && exists("tpl_widget", envir = e),
                  lapply(session$userData, function(x) if (is.function(x)) environment(x) else x))
    draw <- function(v) as.character(get("tpl_widget", envir = env[[1L]])("x", prm, v))
    expect_match(draw(NULL), "rp-tbl-addrow", fixed = TRUE)
    expect_match(draw(NULL), "no automatic column header", fixed = TRUE)
    # its header written, two lines for the two variables
    a <- .tpl_of(rv$p, "T-OWN")$args
    a$col_header <- cells
    rv$p <- .write_report_population(rv$p, "T-OWN", NULL, output = .tpl_output(rv$p, "T-OWN", a))
    session$flushReact()
    h <- draw(.tpl_of(rv$p, "T-OWN")$args$col_header)
    for (x in c("{col1}", "Item", "{col2}")) expect_match(h, x, fixed = TRUE)
    expect_false(grepl("tfl_col_header", h, fixed = TRUE))
    # another argument changed: the header as written, in the report's content too
    a$categorical <- c("RACE", "ETHNIC")
    expect_identical(.header_args_fitted(rv$p, "T-OWN", a, id), list(args = a))
    r <- tflspec::tfl_resolve_output(.tpl_output(rv$p, "T-OWN", a), study = rv$p$spec$study)
    hd <- Filter(Negate(is.null), lapply(r$content, function(x) if (identical(x$fn, "plan_col_header")) x$args$header))
    expect_length(hd, 1L)
    text <- vapply(hd[[1L]], function(x) x$text %||% "", "")
    expect_identical(text, c("", "{col1}", "Item", "{col2}"))
  }))
})
