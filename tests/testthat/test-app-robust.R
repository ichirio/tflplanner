# What a person must never meet in the app: a session that stops on a bad
# edit, a tab that stays blank, an R error message instead of a sentence.
# (GUI review iter01: P0-1, P0-2, P1-4.)

# (slow: its tests write study folders or start the app -- run on CI
# and locally with NOT_CRAN=true, not in CRAN's check)
skip_on_cran()
skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

ard_study <- function() {
  p <- add_output(new_planner(), "T1", description = "a table")
  p$ard$analyses <- .normalize_ard_sheet(data.frame(
    output_id = "T1", analysis_id = "A1", method = "continuous",
    dataset = "ADSL", variables = "AGE", stringsAsFactors = FALSE),
    "analyses")
  new_study("S1", planner = p)
}

test_that("an ARD grid edit that cannot be read back leaves the session going", {
  local_home()
  ard_study()
  suppressWarnings(shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    session$setInputs(target = "T1")
    before <- rv$p
    drawn <- session$userData$grids_drawn()
    key <- paste("ard", "analyses", "T1", rv$ver, sep = "|")
    # the shape rhandsontable sends, broken: rows with no columns to be
    session$setInputs(hot_ard_analyses = list(
      data = list("not a row"),
      changes = list(event = "afterChange",
                     changes = list(list(0L, "method", "continuous", "foo"))),
      params = list(planner_key = key, rClass = "data.frame", rColHeaders = list(),
                    rColClasses = list(), rDataDim = list(1L, 0L))))
    # still here, the definition as it was, and the grids drawn again
    expect_identical(rv$p, before)
    expect_identical(session$userData$grids_drawn(), drawn + 1L)
  }))
})

test_that("closed choice columns refuse other values; open ones take them", {
  d <- data.frame(dataset = "ADSL", method = "continuous",
                  stringsAsFactors = FALSE)
  h <- .grid(d, "analyses", "k",
             choices = list(dataset = c("ADSL", "ADAE"), method = "continuous"),
             closed = "dataset")
  cols <- h$x$columns
  by_name <- stats::setNames(cols, unlist(h$x$colHeaders))
  expect_true(isTRUE(by_name$dataset$strict))
  expect_false(isTRUE(by_name$dataset$allowInvalid))
  expect_false(isTRUE(by_name$method$strict))
  expect_identical(.ard_closed_columns,
                   c("data", "dataset", "population_id", "denominator", "from",
                     "subjects_in"))
  # an analyses row's `from` (tflspec B-5): the analysis data, the named
  # items, the datasets
  ard <- list(analysis_data = data.frame(data_id = "adsl_saf"),
              analyses = data.frame(analysis_id = c("a", "b", "c"),
                                    name = c("ae_soc", NA, "")),
              datasets = data.frame(dataset = c("ADSL", "ADAE")))
  expect_identical(.ard_from_choices(ard), c("adsl_saf", "ae_soc", "ADSL", "ADAE"))
  # a sheet without the column (a study saved before B-5)
  ard$analyses$name <- NULL
  expect_identical(.ard_from_choices(ard), c("adsl_saf", "ADSL", "ADAE"))
})

test_that("the SPEC | Code | Result tabs are not a card around the sheets' card", {
  html <- as.character(app_ui())
  at <- regexpr('id="table_right"', html, fixed = TRUE)
  expect_gt(at, 0L)
  # a card navset puts its nav inside a card-header; a plain one does not
  before <- substr(html, max(1L, at - 200L), at)
  expect_false(grepl("card-header", before, fixed = TRUE))
})

test_that("a dialog's open list closes with Esc and with the dialog, not left floating (#869)", {
  js <- .modal_scroll_js
  # (every selectize in a dialog draws its list in <body>)
  expect_match(js, "opts.dropdownParent = 'body'", fixed = TRUE)
  # Esc with a list open: the list closes, the dialog stays
  expect_match(js, "if (s && s.isOpen) { s.close(); e.preventDefault(); e.stopPropagation(); }",
               fixed = TRUE)
  # a dialog closing closes its lists
  expect_match(js, "on('hide.bs.modal'", fixed = TRUE)
  expect_match(as.character(app_ui()), "hide.bs.modal", fixed = TRUE)
})

test_that("R's error output becomes one line and, when known, the next step", {
  out <- c("Loading ...",
           "Error in library(rtfreporter) : there is no package called 'rtfreporter'",
           "Calls: suppressPackageStartupMessages -> withCallingHandlers -> library",
           "Execution halted")
  why <- .first_error(out)
  expect_identical(why, "there is no package called 'rtfreporter'")
  expect_match(.problem_hint(why), "install.packages\\(\"rtfreporter\"\\)")
  expect_identical(.first_error("Error: object 'x' not found"), "object 'x' not found")
  expect_identical(.first_error(c("Error in some_long_call(a, b) :", "  the message")),
                   "the message")
  expect_true(is.na(.first_error("all went well")))
  expect_identical(.first_error("all went well", none = "It did not run."), "It did not run.")
  # R's Japanese lines, and the marked line before them (#1299)
  expect_identical(.first_error(c("f(x) \u3067\u30a8\u30e9\u30fc: object 'x' not found", "Execution halted")),
                   "object 'x' not found")
  expect_identical(.first_error("\u30a8\u30e9\u30fc: boom"), "boom")
  expect_identical(.first_error(c("some_long_call(a, b) \u3067\u30a8\u30e9\u30fc: ", "  the message")),
                   "the message")
  expect_identical(.first_error(c(paste0(.error_marker, "the reason"), "f() \u3067\u30a8\u30e9\u30fc: the")),
                   "the reason")
  expect_identical(.first_error("Error in f(): boom"), "boom")
  # the marked line's class and package; R's Japanese text without one
  marked <- c(paste0(.error_marker, "[packageNotFoundError package=dummypkg] any text"), "Execution halted")
  expect_identical(.first_error(marked), "any text")
  expect_match(.problem_hint("any text", marked), "install.packages(\"dummypkg\")", fixed = TRUE)
  expect_identical(.problem_hint("x", paste0(.error_marker, "[simpleError] x")), "")
  ja <- "\u2018dummypkg\u2019 \u3068\u3044\u3046\u540d\u524d\u306e\u30d1\u30c3\u30b1\u30fc\u30b8\u306f\u3042\u308a\u307e\u305b\u3093"
  expect_match(.problem_hint(ja), "install.packages(\"dummypkg\")", fixed = TRUE)
  expect_identical(.problem_hint(NA_character_), "")
})

test_that("a failed ARD run is one sentence on screen and the output in the detail", {
  local_home()
  p <- set_step_code(add_output(new_planner(), "T1"), "T1", "data",
                     "stop(\"no ADSL here\")")
  s <- new_study("S1", planner = p)
  e <- tryCatch(fetch_ard(s, "T1"), error = function(e) e)
  expect_s3_class(e, "tflplanner_problem")
  expect_match(conditionMessage(e), "^The ARD code of 'T1' did not run: no ADSL here\\.")
  expect_false(grepl("Execution halted", conditionMessage(e), fixed = TRUE))
  expect_true(any(grepl("Execution halted", e$detail, fixed = TRUE)))
})

test_that("a data preview reads one file, and says so otherwise", {
  expect_error(read_data_head(character()), "`path` is one file")
  expect_error(read_data_head(c("a.rds", "b.rds")), "`path` is one file")
})

test_that("a new study's ID is checked where it is typed", {
  local_home()
  two_studies()
  suppressWarnings(shiny::testServer(server_for("S1"), {
    session$setInputs(new_study = 1L)
    session$setInputs(ns_id = "", ns_from = "empty",
                      ns_root = studies_root())
    expect_match(as.character(output$ns_id_check$html), "Give the study an ID")
    session$setInputs(ns_id = "bad id!")
    expect_match(as.character(output$ns_id_check$html), "letters, digits")
    session$setInputs(ns_id = "S2")
    expect_match(as.character(output$ns_id_check$html), "already registered")
    session$setInputs(ns_id = "", ns_ok = 1L)
    expect_false("" %in% list_studies()$study_id)
    session$setInputs(ns_id = "S3")
    expect_null(output$ns_id_check)
  }))
})

test_that("every sentence the app shows has its Japanese", {
  # (app.R and its parts since the split: app_ui.R, app_helpers.R, srv_*.R)
  r_dir <- test_path("..", "..", "R")
  skip_if_not(file.exists(file.path(r_dir, "app.R")), "source not available (installed package)")
  src <- c(file.path(r_dir, c("app.R", "app_ui.R", "app_helpers.R")),
           list.files(r_dir, "^srv_.*[.]R$", full.names = TRUE))
  expect_gt(length(src), 10L)
  code <- unlist(lapply(src, readLines, encoding = "UTF-8", warn = FALSE))
  lits <- unlist(regmatches(code, gregexpr('\\bt\\("((?:[^"\\\\]|\\\\.)*)"\\)', code, perl = TRUE)))
  lits <- unique(eval(parse(text = paste0("c(", paste(sub("^t", "", lits), collapse = ","), ")"))))
  have <- .strings()$en
  expect_identical(setdiff(lits, have), character(0))
})

# the analyses grid as the app shows it for one report (no output_id column)
analyses_payload <- function(rows, key, event = "afterChange") {
  cols <- setdiff(.ard_sheets()$analyses, "output_id")
  list(data = rows,
       changes = list(event = event,
                      changes = list(list(length(rows) - 1L, "method", NULL,
                                          "continuous"))),
       params = list(planner_key = key, rClass = "data.frame",
                     rColHeaders = as.list(cols),
                     rColClasses = stats::setNames(as.list(rep("character", length(cols))),
                                                   cols),
                     rDataDim = list(length(rows), length(cols))))
}

test_that("a row typed into the spare row from a dropdown column is a new row", {
  local_home()
  ard_study()
  suppressWarnings(shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    session$setInputs(target = "T1")
    cols <- setdiff(.ard_sheets()$analyses, "output_id")
    full <- as.list(stats::setNames(rep(NA, length(cols)), cols))
    full[c("analysis_id", "method", "dataset", "variables")] <-
      list("A1", "continuous", "ADSL", "AGE")
    # the new row arrives with fewer cells than the grid has columns
    short <- as.list(rep(NA, match("method", cols)))
    short[[match("method", cols)]] <- "categorical"
    key <- paste("ard", "analyses", "T1", rv$ver, sep = "|")
    session$setInputs(hot_ard_analyses = analyses_payload(
      list(unname(full), short), key))
    a <- ard_rows(rv$p, "analyses", "T1")
    expect_identical(nrow(a), 2L)
    expect_identical(a$method, c("continuous", "categorical"))
  }))
})

test_that("the analyses grid keeps an analysis's optional (tflspec's skip-missing-variables)", {
  skip_if_not("optional" %in% .ard_sheets()$analyses)
  local_home()
  ard_study()
  suppressWarnings(shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    session$setInputs(target = "T1")
    cols <- setdiff(.ard_sheets()$analyses, "output_id")
    # right after variables, as tflspec has it
    expect_identical(match("optional", cols), match("variables", cols) + 1L)
    row <- as.list(stats::setNames(rep(NA, length(cols)), cols))
    row[c("analysis_id", "method", "dataset", "variables", "optional")] <-
      list("A1", "continuous", "ADSL", "AGE | HEIGHTBL", "yes")
    key <- paste("ard", "analyses", "T1", rv$ver, sep = "|")
    session$setInputs(hot_ard_analyses = analyses_payload(list(unname(row)), key))
    a <- ard_rows(rv$p, "analyses", "T1")
    expect_identical(a$optional, "yes")
  }))
})

test_that("grid rows are padded or cut to the grid's width", {
  rows <- .grid_rows_full(list(list("a"), list("a", "b", "c", "d")), 3L)
  expect_identical(lengths(rows), c(3L, 3L))
  expect_identical(rows[[1L]], list("a", NA, NA))
  expect_identical(rows[[2L]], list("a", "b", "c"))
  expect_identical(.grid_rows_full("x", 0L), "x")
})

test_that("unsaved changes are kept as a draft and offered back", {
  home <- local_home()
  two_studies()
  draft <- .draft_file("S1", home)
  suppressWarnings(shiny::testServer(server_for("S1"), {
    # the editor echoes what the server put there, then the edit comes
    session$setInputs(target = "A", description = "first")
    session$setInputs(description = "first, edited")
    expect_true(session$userData$dirty())
    session$elapse(2500)
    expect_true(file.exists(draft))
  }))
  # the next session on S1 offers it back; taking it restores the edit,
  # still unsaved
  suppressWarnings(shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    expect_false(is.null(rv$draft))
    session$setInputs(draft_restore = 1L)
    expect_identical(rv$p$outputs$description, "first, edited")
    expect_true(session$userData$dirty())
  }))
  # discarding drops it
  suppressWarnings(shiny::testServer(server_for("S1"), {
    session$setInputs(draft_discard = 1L)
    expect_false(file.exists(draft))
  }))
})

test_that("a draft identical to the saved study is dropped, not offered", {
  home <- local_home()
  two_studies()
  .write_draft(open_study("S1"))
  suppressWarnings(shiny::testServer(server_for("S1"), {
    expect_null(session$userData$rv$draft)
  }))
  expect_false(file.exists(.draft_file("S1", home)))
})

test_that("a draft gives back what only the spec holds (#415)", {
  home <- local_home()
  suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  id <- "T-14-3-1"
  o <- s$planner$spec$outputs[[id]]
  o$page$rtf_figures$render_dpi <- 300L
  s$planner <- .spec_set_output(s$planner, id, o)
  .write_draft(s, home)
  suppressWarnings(shiny::testServer(server_for("SAMPLE-01"), {
    rv <- session$userData$rv
    # offered though the sheets are the saved ones
    expect_false(is.null(rv$draft))
    session$setInputs(draft_restore = 1L)
    expect_identical(.spec_output(rv$p, id)$page$rtf_figures$render_dpi, 300L)
  }))
})

test_that("a builder statistic the ARD cannot fill is named with what it lacks", {
  expect_identical(.template_stats("{mean} ({sd:.2f})"), c("mean", "sd"))
  expect_identical(.builder_stats_lacking(c("{mean}", "{p25}, {p75}"), c("mean", "sd")),
                   c("", "p25, p75"))
  # nothing known about the ARD: nothing is said to be missing
  expect_identical(.builder_stats_lacking(c("{p25}"), character()), "")
})

test_that("a figure's group is chosen among short text columns, with labels", {
  lab <- function(x, l) { attr(x, "label") <- l; x }
  cols <- list(TRT01A = lab(c("A", "B"), "Actual Treatment"),
               TRTSDT = as.Date(c("2020-01-01", "2020-02-01")),
               ARMCD = factor(c("X", "Y")),
               TRTDUR = c(10, 20),
               USUBJID = as.character(1:2))
  g <- .group_choices(cols)
  expect_identical(unname(g), c("TRT01A", "ARMCD"))
  expect_identical(names(g)[1L], "TRT01A \u2014 Actual Treatment")
  expect_identical(names(g)[2L], "ARMCD")
})

test_that("the builder of a table with no definition yet writes one, and keeps the session", {
  local_home()
  p <- add_output(new_planner(), "T-DM", type = "table")
  s <- new_study("B1", planner = p)
  ard <- cards::ard_stack(cards::ADSL, .by = TRT01A,
                          cards::ard_continuous(variables = AGE))
  data <- rtfreporter::normalize_ard(ard)
  m <- ard_meta(ard, data)
  m$variables$label <- NA  # no label: the case that ended the session
  f <- .meta_file(s, "T-DM")
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  saveRDS(m, f)
  saveRDS(data, sub("[.]rds$", "_data.rds", f))

  shiny::testServer(server_for("B1"), {
    rv <- session$userData$rv
    bform <- session$userData$bform
    session$setInputs(target = "T-DM", nav = "make", step = "content", table_nav = "builder")
    b <- function(x) paste0("b", bform$n, "_", x)
    v <- list(TRT01A = NULL)
    v[[b("key")]] <- "TRT01A"
    v[[b("vars")]] <- "AGE"
    v[[b("arms_TRT01A")]] <- m$keys$TRT01A
    v[[b("rows")]] <- c("n", "Mean (SD)")
    v[[b("cat")]] <- "npct"
    v[[b("pct")]] <- 1
    v[[b("header")]] <- "keep"
    v[[b("lab1")]] <- ""
    do.call(session$setInputs, v[-1L])
    session$elapse(1000)
    expect_false(session$isClosed())
    expect_identical(sheet_rows(rv$p, "tables", "T-DM")$cols, "TRT01A")
    expect_match(output$builder_preview$html, "Mean")
  })
})

test_that("a table with no ARD says so, and offers the one Preview", {
  local_home()
  new_study("P1", planner = add_output(new_planner(), "T1", type = "table"))
  shiny::testServer(server_for("P1"), {
    session$setInputs(target = "T1", nav = "make", step = "content", table_nav = "builder")
    expect_match(output$assist$html, "Not made")
    expect_match(output$builder_note$html, "no ARD yet")
    expect_false(grepl('id="fetch3"', output$builder_note$html, fixed = TRUE))
  })
})

test_that("analyses of an output that is not a report are pointed out", {
  local_home()
  p <- new_planner()
  p <- set_ard_rows(p, "analyses", "T-X", data.frame(
    analysis_id = "AGE", method = "continuous", variables = "AGE"))
  new_study("O1", planner = p)
  shiny::testServer(server_for("O1"), {
    expect_match(output$ard_check$html, "T-X: analyses of no report yet")
  })
})

test_that("a new study's ID is checked against the folders already there", {
  local_home()
  two_studies()
  root <- withr_tempdir()
  dir.create(file.path(root, "TAKEN"))
  shiny::testServer(server_for("S1"), {
    session$setInputs(ns_root = root, ns_id = "TAKEN")
    expect_match(output$ns_id_check$html, "already there")
    session$setInputs(ns_id = "FREE")
    expect_null(output$ns_id_check$html)
  })
})

test_that("a step's right is SPEC | Code | Result, the form on its left", {
  ui <- htmltools::tagQuery(app_ui())
  vals <- function(id) {
    links <- ui$find(paste0("#", id))$find("a")$selectedTags()
    v <- vapply(links, function(x) x$attribs[["data-value"]] %||% "", "")
    unname(v[nzchar(v)])
  }
  for (id in c("ard_right", "table_right", "lf_right", "fig_right", "dc_right", "cc_right", "page_right")) {
    # (a template report's too: each step's part in each tab -- #1290)
    expect_identical(vals(id), c("spec", "code", "result"), info = id)
  }
  # the table: what the ARD says in SPEC, the preview in Result, the builder beside
  panes <- ui$find("#table_right")$parent()$find(".tab-pane")$selectedTags()
  pane <- function(v) as.character(Filter(function(x) identical(x$attribs[["data-value"]], v),
                                          panes)[[1L]])
  expect_true(grepl('id="assist"', pane("spec"), fixed = TRUE))
  # (a table's definition is the builder's cards alone: no sheet's grid)
  expect_false(grepl("rhandsontable|table_sheet", pane("spec")))
  expect_true(grepl("builder_preview", pane("result"), fixed = TRUE))
  expect_true(grepl("program_table", pane("code"), fixed = TRUE))
  expect_false(grepl("builder_form", pane("spec"), fixed = TRUE))
  # code to read: no field to edit it in
  expect_false(grepl("textarea", pane("code"), fixed = TRUE))
  # the page: its program is its Code (no sub-tab of its own)
  expect_identical(length(ui$find("#page_nav")$selectedTags()), 0L)
})

test_that("every step of making a report has the one preview column beside it, outside the steps (#1234)", {
  ui <- htmltools::tagQuery(app_ui())
  make <- ui$find("#rp_make")
  expect_length(make$selectedTags(), 1L)
  # its two parts: the steps on the left, the preview column on the right
  kids <- make$children()$selectedTags()
  expect_identical(unname(vapply(kids, function(x) x$attribs$class %||% "", "")), c("rp-make-left", "rp-preview-col"))
  left <- as.character(kids[[1L]])
  col <- as.character(kids[[2L]])
  # the steps are on the left, each kind's preview (and the page's) in the column only
  steps <- make$find(".rp-make-left")$find(".tab-pane")$selectedTags()
  v <- vapply(steps, function(x) x$attribs[["data-value"]] %||% "", "")
  expect_true(all(c("data", "ard", "content", "page") %in% v))
  for (id in c("table_right", "lf_right", "fig_right", "page_right", "builder_preview", "tpl_fig_out",
               "lf_preview_out", "page_sample", "tpl_data_code", "tpl_data_sets_fig")) {
    expect_true(grepl(sprintf('id="%s"', id), col, fixed = TRUE), info = id)
    expect_false(grepl(sprintf('id="%s"', id), left, fixed = TRUE), info = id)
  }
  # the column is shown in every step of a template report: a rule that
  # hides it by the step is a code report's only (its data and analysis
  # steps have panes of their own)
  css <- strsplit(.preview_col_css, "\n", fixed = FALSE)[[1L]]
  hide <- grep("rp-preview-col \\{ display: none", css, value = TRUE)
  by_step <- grep("data-step", hide, value = TRUE, fixed = TRUE)
  expect_gt(length(by_step), 0L)
  expect_true(all(startsWith(trimws(by_step), "body:not(.rp-tpl)")))
  # in it: each kind's tabs in the data, analysis and content steps, the page's in the page step
  conds <- regmatches(col, gregexpr('data-display-if="[^"]*"', col))[[1L]]
  conds <- gsub("&#39;", "'", conds, fixed = TRUE)
  expect_identical(sum(grepl("input.step != 'page'", conds, fixed = TRUE)), 3L)
  expect_identical(sum(grepl("input.step == 'page'", conds, fixed = TRUE)), 1L)
  # wide: side by side, the divider dragged, folded by a button and open by default
  expect_true(grepl("rp-preview-grip", col, fixed = TRUE))
  expect_true(grepl('id="rp_preview_fold"', col, fixed = TRUE))
  expect_true(grepl("fold(read(KEY_OPEN) !== '0')", .preview_col_js, fixed = TRUE))
  expect_true(grepl("@media (max-width: 991.98px)", .preview_col_css, fixed = TRUE))
})

test_that("the top tabs are the flow, and a report is made in its steps", {
  ui <- htmltools::tagQuery(app_ui())
  vals <- function(id) {
    links <- ui$find(paste0("#", id))$find("a")$selectedTags()
    v <- vapply(links, function(x) x$attribs[["data-value"]] %||% "", "")
    unname(v[nzchar(v)])
  }
  expect_identical(vals("nav"), c("study", "study_data", "ai", "outputs", "make", "review", "results"))
  expect_identical(vals("step"), c("data", "ard", "content", "page"))
  # (the Content step has no tabs of its own)
  expect_identical(vals("content_nav"), character())
  expect_identical(vals("page_right"), c("spec", "code", "result"))
  # the steps' names are in one place
  expect_identical(names(.step_labels), c("data", "ard", "content", "page"))
  html <- as.character(app_ui())
  # each kind's content shows for its kind only
  for (k in c("table", "listing", "figure")) {
    expect_true(grepl(sprintf("output.report_kind == &#39;%s&#39;", k), html, fixed = TRUE) ||
                  grepl(sprintf("output.report_kind == '%s'", k), html, fixed = TRUE))
  }
})

test_that("the page sample puts a report's lines over the study defaults", {
  # (the study's defaults are its series' standard page)
  p <- add_output(new_planner(), "T1")
  p <- .pgs_set_line(p, "T1", "header", "3", center = "A line of T1")
  h <- as.character(.page_sample_html(p, "T1", "S-01", htmltools::div("BODY")))
  expect_match(h, "PROTOCOL: S-01")
  expect_match(h, "Page 1 of N")
  expect_match(h, "A line of T1")
  expect_true(regexpr("Sample Pharma", h) > 0L)
  expect_true(regexpr("Sample Pharma", h) < regexpr("A line of T1", h))
  expect_match(h, "BODY")
})

test_that("the page sample leaves out a title line that is only {PAGE_HEADING}", {
  p <- new_planner()
  p <- add_output(p, "T1")
  p <- .pgs_set_line(p, "T1", "titles", "1", center = "Table 1")
  p <- .pgs_set_line(p, "T1", "titles", "2", left = "{PAGE_HEADING}")
  p <- .pgs_set_line(p, "T1", "titles", "3", center = "Pop")
  h <- as.character(.page_sample_html(p, "T1", "S-01", htmltools::div("BODY")))
  expect_false(grepl("PAGE_HEADING", h, fixed = TRUE))
  expect_equal(lengths(regmatches(h, gregexpr("rp-page-line title", h, fixed = TRUE))), 2L)
})

test_that("with no study, the app offers the ways to start, the sample first", {
  skip_on_cran()
  local_home()
  shiny::testServer(function(input, output, session)
    app_server(input, output, session, NULL), {
    expect_match(output$welcome$html, 'id="try_sample"')
    expect_match(output$welcome$html, 'id="start_empty"')
    expect_match(output$welcome$html, "New study...", fixed = TRUE)
    expect_null(output$save_btn$html)
    expect_identical(output$n_studies, "0")
  })
})

test_that("with no study, both ways to start open the New study dialog", {
  skip_on_cran()
  local_home()
  shiny::testServer(function(input, output, session)
    app_server(input, output, session, NULL), {
    # the sample: the dialog opens with the sample chosen and its ID
    # suggested, to be changed there
    session$setInputs(try_sample = 1L)
    session$setInputs(ns_from = "sample", ns_id = "TRAIN-01",
                      ns_root = studies_root())
    expect_null(output$ns_id_check)
    session$setInputs(ns_id = "bad id!")
    expect_match(as.character(output$ns_id_check$html), "letters, digits")
    # New study...: the same dialog, an empty study made under its ID
    session$setInputs(start_empty = 1L)
    session$setInputs(ns_from = "empty", ns_id = "E-01",
                      ns_root = studies_root(), ns_series = test_series, ns_ok = 1L)
    expect_identical(list_studies()$study_id, "E-01")
  })
})

test_that("the next steps in Japanese name the tabs as the Japanese app does", {
  st <- .strings()
  ja <- function(en) st$ja[match(en, st$en)]
  steps <- ja(c("Open %s: 3 content builds the table in words, with the table as it will print beside it.",
                "Runs: make the ARD and the reports in an official run.", "Go to Runs"))
  expect_false(any(grepl("Runs|Content", steps)))
  expect_true(all(grepl(ja("Runs"), steps[2:3], fixed = TRUE)))
  # (a stage tab keeps its English name)
  expect_match(steps[1], ja("3 content"), fixed = TRUE)
})

test_that("New study and Register a folder show with no study; the rest waits for one", {
  skip_if_not_installed("xml2")
  doc <- xml2::read_html(as.character(app_ui()))
  # the buttons inside a panel shown only when there is a study
  cond <- xml2::xml_find_all(
    doc, "//*[@data-display-if='output.n_studies > 0']//button")
  waits <- xml2::xml_attr(cond, "id")
  expect_false(any(c("new_study", "register") %in% waits))
  expect_true(all(c("open_study", "unregister", "refresh_studies") %in% waits))
  all_ids <- xml2::xml_attr(xml2::xml_find_all(doc, "//button"), "id")
  expect_true(all(c("new_study", "register") %in% all_ids))
  # a panel that hides itself has no Bootstrap display class to override it
  hide <- xml2::xml_find_all(doc, "//*[@data-display-if]")
  cls <- xml2::xml_attr(hide, "class")
  expect_false(any(grepl("(^| )d-(flex|inline|block|grid)", cls[!is.na(cls)])))
})

test_that("the next steps show once after the sample, and stay closed", {
  local_home()
  two_studies()
  shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    expect_null(output$next_steps$html)
    rv$next_steps <- TRUE
    session$flushReact()
    expect_match(output$next_steps$html, 'id="steps_ard"')
    session$setInputs(steps_close = 1)
    expect_null(output$next_steps$html)
    expect_true(file.exists(file.path(tflplanner_home(), "next_steps_seen")))
    rv$next_steps <- TRUE
    session$flushReact()
    expect_null(output$next_steps$html)
  })
})

test_that("every ARD method has its name and note in Japanese, else English", {
  m <- tflspec::tfl_ard_methods()
  for (x in m$method) {
    expect_false(identical(tr(paste0("method:", x), "ja"), paste0("method:", x)), info = x)
    expect_false(identical(tr(paste0("method-note:", x), "ja"), paste0("method-note:", x)), info = x)
  }
  expect_identical(tr("method:continuous", "ja"), "\u8981\u7d04\u7d71\u8a08\u91cf")
})

test_that("a new session opens the study opened last", {
  skip_on_cran()
  local_home()
  two_studies()
  .set_config("last_study", "S1")
  shiny::testServer(function(input, output, session)
    app_server(input, output, session, NULL), {
    expect_identical(session$userData$rv$study$meta$study_id, "S1")
    expect_null(output$welcome$html)
  })
})

test_that("a preview's spanning header cells span their columns", {
  pg <- list(data = data.frame(a = "x", b = "1", c = "2", d = "3"),
             col_header = list(
               list(list(from = 1, to = 1, label = "SOC\nPT"),
                    list(from = 3, to = 4, label = "Active")),
               c("", "Placebo", "Low", "High")))
  h <- as.character(preview_html(list(pg)))
  expect_false(grepl("list(from", h, fixed = TRUE))
  expect_match(h, 'colspan="2"[^>]*>Active')
  expect_match(h, "SOC<br>PT")
  expect_match(h, "Placebo")
})

test_that("a preview's pages share one column layout", {
  mk <- function(a, ...) structure(list(
    data = data.frame(a = a, b = c("1", "2"), stringsAsFactors = FALSE),
    col_header = list(c("Name", "N")), ...), class = "rtftable")
  # the report's widths, as the RTF lays out: the same on each page
  h <- as.character(preview_html(
    list(mk(c("x", "y"), col_rel_width = c(3, 1)), mk(c("long text here", "z"), col_rel_width = c(3, 1))),
    align = "left"))
  expect_equal(lengths(regmatches(h, gregexpr("width: 75.000%", h, fixed = TRUE))), 2L)
  expect_equal(lengths(regmatches(h, gregexpr("width: 25.000%", h, fixed = TRUE))), 2L)
  # no widths: the longest line over the pages shown, on each of them
  h <- as.character(preview_html(list(mk(c("x", "y")), mk(c("long text here", "z")))))
  expect_equal(lengths(regmatches(h, gregexpr("calc(14ch + 12px)", h, fixed = TRUE))), 2L)
  # a table too wide for the card scrolls in its own box
  expect_match(h, "rp-pv-wrap", fixed = TRUE)
})

test_that("tflspec's column help (English) is shown in the app's language", {
  d <- tflspec::tfl_spec_columns()
  ja <- tr(unique(d$description), lang = "ja")
  # every description has its translation
  expect_identical(sum(ja == unique(d$description)), 0L)
  expect_identical(tr("The variable's name.", lang = "ja"), "変数名。")
})

test_that("a report's kind says where it is made, and the tabs it has nothing on", {
  expect_identical(names(.type_moves), c("table", "figure", "listing"))
  expect_identical(names(.type_moves$table), c("ard", "tables"))
  expect_true(all(unlist(lapply(.type_moves, names)) %in%
                    c("ard", "tables", "content", "lf", "usercode")))
  # (a figure's step 1 is its data: never idle)
  expect_length(.type_idle_tabs$figure, 0L)
  expect_identical(.type_idle_tabs$listing, "ard")
  expect_length(.type_idle_tabs$table, 0L)
  # every kind of report has its moves and its idle tabs
  expect_setequal(names(.type_moves), report_types())
  expect_setequal(names(.type_idle_tabs), report_types())
})

test_that("the report list's buttons are above the list, the marks have a legend", {
  html <- as.character(app_ui())
  # Add and Take in a TOC before the table (below 200 rows no one found them)
  at <- function(x) regexpr(x, html, fixed = TRUE)[[1L]]
  expect_lt(at('id="add"'), at('id="outputs"'))
  expect_lt(at('id="toc_new"'), at('id="outputs"'))
  # the runs table says it is being read until it is drawn
  expect_lt(at('id="status_loading"'), at('id="status"'))
  # what the marks after a report's title mean
  for (m in .report_state_marks) expect_true(grepl(m, html, fixed = TRUE))
  expect_match(html, "The marks", fixed = TRUE)
})

test_that("a copy of the sample is listed at once with its results; no run is started", {
  skip_on_cran()
  local_home()
  started <- FALSE
  local_mocked_bindings(run_batch = function(...) {
    started <<- TRUE
    stop("the copy of the sample must not start a run")
  })
  shiny::testServer(function(input, output, session)
    app_server(input, output, session, NULL), {
    rv <- session$userData$rv
    session$setInputs(try_sample = 1L)
    session$setInputs(ns_from = "sample", ns_id = "TRAIN-01",
                      ns_root = studies_root(), ns_ok = 1L)
    # copied and listed, its results already in place: nothing runs
    expect_identical(list_studies()$study_id, "TRAIN-01")
    expect_false(started)
    expect_null(rv$job_study)
    ids <- function() .study_list_ids(list_studies(), "TRAIN-01",
                                      if (!is.null(rv$job)) rv$job_study)
    expect_identical(ids(), "TRAIN-01 \u25cf")
    expect_setequal(study_status(open_study("TRAIN-01"))$status, "ok")
    # the list's mark of a run going on (a run started from the Runs tab), and its end
    rv$job <- structure(list(), class = "process")
    rv$job_study <- "TRAIN-01"
    expect_identical(ids(), "TRAIN-01 \u25cf (running)")
    rv$job <- NULL
    expect_identical(ids(), "TRAIN-01 \u25cf")
  })
})

test_that("step 3: the page's form on the left, Result first, SPEC read only", {
  ui <- as.character(app_ui())
  # the form is the input (left), with no sheet's grid under it
  i_form <- regexpr('id="page_form"', ui, fixed = TRUE)
  i_tabs <- regexpr('id="page_right"', ui, fixed = TRUE)
  expect_true(i_form > 0 && i_tabs > i_form)
  expect_no_match(ui, "page_sheet", fixed = TRUE)
  # Result shown first; the page at its actual size with a fit toggle
  expect_match(ui, "page_fit", fixed = TRUE)
  expect_match(ui, "rp-page-wrap", fixed = TRUE)
  expect_match(ui, "page_spec_view", fixed = TRUE)
})

test_that("an input left by an earlier session is not read as this form's (the Total switch, #331)", {
  local_home()
  p <- add_output(new_planner(), "T-DM", type = "table")
  s <- new_study("B2", planner = p)
  ard <- cards::ard_stack(cards::ADSL, .by = TRT01A,
                          cards::ard_continuous(variables = AGE))
  data <- rtfreporter::normalize_ard(ard)
  m <- ard_meta(ard, data)
  f <- .meta_file(s, "T-DM")
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  saveRDS(m, f)
  saveRDS(data, sub("[.]rds$", "_data.rds", f))
  shiny::testServer(server_for("B2"), {
    rv <- session$userData$rv
    bform <- session$userData$bform
    session$setInputs(target = "T-DM", nav = "make", step = "content",
                      content_nav = "content", table_nav = "builder")
    # the numbers start apart from a session's before (1, 2, 3 ...)
    expect_gt(bform$n, 100L)
    b <- function(x) paste0("b", bform$n, "_", x)
    v <- list()
    v[[b("key")]] <- "TRT01A"
    v[[b("vars")]] <- "AGE"
    do.call(session$setInputs, v)
    session$elapse(1000)
    total <- function() sheet_rows(rv$p, "tables", "T-DM")$total
    expect_true(is.na(total()))
    # a reconnecting browser sends the inputs of the session before: an
    # earlier form's switch, on -- not this form's, nothing changes
    old <- list(TRUE, TRUE, TRUE)
    names(old) <- paste0("b", 1:3, "_card_plan_total__on")
    do.call(session$setInputs, old)
    session$elapse(1000)
    expect_true(is.na(total()))
    # this form's own switch does
    on <- list(TRUE)
    names(on) <- b("card_plan_total__on")
    do.call(session$setInputs, on)
    session$elapse(1000)
    expect_identical(total(), "Total")
  })
})
test_that("each step's preview keeps its head in view: only the tab shown scrolls, and a preview keeps the tab (#1234)", {
  css <- .preview_col_css
  panes <- ":is(.rp-b-right, .rp-tpl-right, .rp-page-right)"
  # (the boxes around the tab row clip -- not hidden: a hidden box can be
  # scrolled, which takes the tab row out of view)
  for (box in c(paste0(".rp-preview-col ", panes, " {"),
                paste0(".rp-preview-col ", panes, " > .rp-tabs {"),
                paste0(".rp-preview-col ", panes, " > .rp-tabs > .tabbable {"),
                paste0(".rp-preview-col ", panes, " > .rp-tabs > .tabbable > .tab-content {"))) {
    at <- regexpr(box, css, fixed = TRUE)
    expect_true(at > 0, info = box)
    rule <- substr(css, at, at + attr(at, "match.length") + 200L)
    expect_match(sub("}.*", "", rule), "overflow: clip", fixed = TRUE, info = box)
  }
  at <- regexpr(paste0(panes, " > .rp-tabs > .tabbable > .tab-content > .tab-pane.active {"), css, fixed = TRUE)
  expect_true(at > 0)
  expect_match(sub("}.*", "", substr(css, at, at + 300L)), "overflow-y: auto", fixed = TRUE)
  # every step's Trial run above its tabs, not in a tab
  ui <- paste(as.character(app_ui()), collapse = "\n")
  pr <- regmatches(ui, regexpr('<div class="rp-page-right">[\\s\\S]*?class="rp-tabs', ui, perl = TRUE))
  # (one button, above the steps: none in the panes)
  expect_false(grepl("<button", pr, fixed = TRUE))
  # a report's preview never moves its tabs: only the user's click or a step opened
  src <- paste(deparse(.srv_add_report), collapse = "\n")
  for (nav in c("table_right", "lf_right", "fig_right")) {
    expect_false(grepl(paste0("nav_select(\"", nav), src, fixed = TRUE), info = nav)
  }
  expect_false(grepl("tpl_show_result", src, fixed = TRUE))
})
test_that("making a report at a narrow width: the report list starts folded, the steps on one line (#1234)", {
  js <- .preview_col_js
  # (below 1280 px the list beside the steps starts folded; the user's open
  # or fold is kept in the browser and wins)
  expect_match(js, "var KEY_SIDE = 'tflplanner.side_open';", fixed = TRUE)
  expect_match(js, "mine === '1' ? true : mine === '0' ? false : window.innerWidth >= 1280", fixed = TRUE)
  expect_match(js, "store(KEY_SIDE, l.classList.contains('sidebar-collapsed') ? '0' : '1')", fixed = TRUE)
  ui <- paste(as.character(app_ui()), collapse = "\n")
  expect_match(ui, 'id="side"', fixed = TRUE)
  # (the step pills never wrap)
  expect_match(.preview_col_css, "#step { flex-wrap: nowrap;", fixed = TRUE)
  # (a card's parts placed on a condition: folded to one line with their count)
  d <- data.frame(kind = "card", fn = "plan_total", position = 1L, id = NA_character_, placed = FALSE,
                  param = "total", stringsAsFactors = FALSE)
  d$value <- list(NULL)
  d$expect <- list(TRUE)
  h <- as.character(.tpl_conditions_ui(d))
  expect_match(h, "<details class=\"rp-tpl-when", fixed = TRUE)
  expect_match(h, "<summary class=\"text-muted mb-1\">Parts placed on a condition (1)</summary>", fixed = TRUE)
})

test_that("Create report at 992 px and wider (mode c): the cards scroll in their box, the preview has one bar, the page does not scroll", {
  # (one switch: the body's class, from .rp_scroll_mode)
  expect_identical(.rp_scroll_mode, "c")
  ui <- paste(as.character(app_ui()), collapse = "\n")
  expect_match(ui, "document.body.classList.add('rp-scroll-c')", fixed = TRUE)
  css <- .scroll_c_css
  # every rule is under the class and the wide media: "a" and narrow windows scroll the page
  rules <- grep("\\{", strsplit(css, "\n", fixed = TRUE)[[1L]], value = TRUE)
  rules <- rules[!grepl("@media", rules, fixed = TRUE) & grepl("^\\s+body", rules)]
  expect_true(length(rules) >= 6L)
  expect_true(all(startsWith(trimws(rules), "body.rp-scroll-c ")))
  expect_match(css, "@media (min-width: 992px)", fixed = TRUE)
  # the box fits the window; the cards scroll in it; the column fills it
  expect_match(css, "body.rp-scroll-c .rp-make { height: var(--rp-make-h", fixed = TRUE)
  expect_match(css, "body.rp-scroll-c .rp-make-left { height: 100%; overflow-y: auto;", fixed = TRUE)
  expect_match(css, "body.rp-scroll-c .rp-preview-col { position: relative; top: auto; height: 100%; }", fixed = TRUE)
  # no bar inside a tab: code and tables grow
  expect_match(css, ".rp-preview-col .tab-pane pre { max-height: none; resize: none; }", fixed = TRUE)
  expect_match(css, ".rp-preview-col .tab-pane .dataTables_scrollBody { max-height: none !important; }", fixed = TRUE)
  # the box's head stays at its top: the steps' row, the step's fold bar under it
  expect_match(css, "body.rp-scroll-c .rp-make-left #step { position: sticky; top: 0;", fixed = TRUE)
  expect_match(css, "body.rp-scroll-c .rp-make-left .rp-fold-bar { position: sticky; top: var(--rp-step-h", fixed = TRUE)
  expect_match(css, "scroll-padding-top: var(--rp-left-head", fixed = TRUE)
  # the room under the last card: computed (mode a keeps its 45vh), none when the step fits
  expect_match(.tpl_css, ".rp-builder-cards { padding-bottom: 45vh; }", fixed = TRUE)
  expect_match(css, "body.rp-scroll-c .rp-make-left .rp-builder-cards { padding-bottom: var(--rp-cards-room, 0px); }", fixed = TRUE)
  expect_match(.scroll_c_js, "if (cards.length && l.scrollHeight - pad > l.clientHeight) {", fixed = TRUE)
  expect_match(.scroll_c_js, "l.clientHeight - hd - (end - lastTop) - 12", fixed = TRUE)
  # a jump brings a card under the head, not behind it
  expect_match(.scroll_c_js, "s.getBoundingClientRect().top - head() - pad", fixed = TRUE)
  # the cards' scroll, whichever box has it: no window scroll of the cards left
  js <- .scroll_c_js
  for (f in c("window.rpScrollY", "window.rpScrollTo", "window.rpScrollBy", "window.rpScrollToEl",
              "--rp-make-h", "--rp-bar-h", '{"strategy":"fixed"}')) {
    expect_true(grepl(f, js, fixed = TRUE), info = f)
  }
  for (code in list(.tpl_js, .page_form_js, .updating_js)) {
    expect_false(grepl("window.scrollTo(", code, fixed = TRUE))
    expect_false(grepl("window.scrollY", code, fixed = TRUE))
  }
})

test_that("a grid's edit that is refused: the grid is drawn again from the study at once", {
  local_home()
  ard_study()
  testthat::local_mocked_bindings(set_ard_rows = function(...) stop("not taken"))
  suppressMessages(shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "ard", target = "T1")
    before <- rv$p
    grid <- function() jsonlite::fromJSON(output$hot_ard_analyses, simplifyVector = FALSE)$x
    w <- grid()
    hdr <- unlist(w$colHeaders)
    data <- w$data
    data[[1L]][[match("label", hdr)]] <- "Changed by hand"
    drawn <- session$userData$grids_drawn()
    session$setInputs(hot_ard_analyses = list(
      data = data,
      changes = list(event = "afterChange", changes = list(list(0L, "label", NULL, "Changed by hand"))),
      params = list(planner_key = w$planner_key, rClass = "data.frame", rColHeaders = as.list(hdr),
                    rColClasses = w$rColClasses, rDataDim = list(length(data), length(hdr)))))
    expect_identical(rv$p, before)
    expect_identical(session$userData$grids_drawn(), drawn + 1L)
    expect_identical(grid()$data, w$data)
  }))
})

test_that("the tabs hidden while no study is open share their value with no tab set inside them", {
  # (Shiny hides every pane of that value, of the tab sets inside too, and
  # takes its `active` off: a step shown again was empty, 8-7-7)
  html <- as.character(app_ui())
  for (v in .study_tabs) {
    n <- lengths(regmatches(html, gregexpr(sprintf('<div class="tab-pane[^>]*data-value="%s"', v), html)))
    expect_identical(n, 1L, info = v)
  }
})

test_that("a study opened has its first report open at once, before the page's chooser has it", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  s <- suppressMessages(save_study(s))
  first <- output_ids(s$planner)[1L]
  suppressWarnings(suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, NULL), {
    now <- session$userData$current
    # (the page as it starts, its chooser not filled yet: no choice)
    session$setInputs(target = .no_rows, nav = "study", step = "data")
    expect_identical(now(), first)
    # (the study standard chosen: no report)
    session$setInputs(target = .default_rows)
    expect_null(now())
    expect_identical(output$report_kind, "")
    session$setInputs(studies_rows_selected = 1L)
    session$setInputs(open_study = 1L)
    expect_identical(now(), first)
    expect_identical(output$report_kind, "table")
    session$setInputs(nav = "make")
    session$elapse(5000)
    expect_identical(now(), first)
    expect_match(output$report_head$html, first, fixed = TRUE)
    # a chooser still empty is no choice
    session$setInputs(target = "")
    expect_identical(now(), first)
    # what the page says after that is one: the report, then the study standard
    session$setInputs(target = first)
    expect_identical(now(), first)
    session$setInputs(target = .default_rows)
    expect_null(now())
    # the open report gone from the study: the first one, at once
    second <- output_ids(s$planner)[2L]
    session$setInputs(target = second)
    expect_identical(now(), second)
    session$userData$rv$p <- remove_output(session$userData$rv$p, second)
    session$flushReact()
    expect_identical(now(), first)
    # another one chosen with that not saved: asked, and the page step behind
    # the question stays the open report's
    session$setInputs(step = "page")
    form <- output$page_form$html
    expect_match(form, "pg-", fixed = TRUE)
    session$setInputs(target = output_ids(s$planner)[3L])
    expect_identical(now(), first)
    expect_identical(output$page_form$html, form)
  })))
})

test_that("a study without reports opens with none, and nothing chosen", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  for (id in output_ids(s$planner)) s$planner <- remove_output(s$planner, id)
  suppressMessages(save_study(s))
  suppressWarnings(suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, NULL), {
    session$setInputs(target = .no_rows, nav = "study", step = "data")
    session$setInputs(studies_rows_selected = 1L)
    session$setInputs(open_study = 1L)
    expect_identical(nrow(session$userData$rv$p$outputs), 0L)
    session$setInputs(nav = "make")
    expect_null(session$userData$current())
    # (the page's "No reports yet")
    expect_identical(output$report_kind, "")
    expect_identical(output$no_reports, "yes")
  })))
})
