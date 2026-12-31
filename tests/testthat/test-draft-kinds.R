# Unsaved changes of every kind, each alone: left, taken back in a new session, saved

test_that("each kind of unsaved change alone, and all of them: left, offered, taken back whole and saved", {
  skip_on_cran()
  home <- local_home()
  suppressMessages(sample_study_copy(home))
  suppressMessages(save_study(suppressMessages(open_study("SAMPLE-01", home = home)), home = home))
  tpl <- function(p) Filter(function(i) !is.null(.tpl_of(p, i)), p$outputs$output_id)[[1L]]
  footnote <- function(p, text) {
    .pgs_set_line(p, "T-14-3-1", "footer", "1", left = text)
  }
  described <- function(p, text) .set_report_label(p, p$outputs$output_id[2], text)
  as_said <- function(p, meta) {
    u <- .study_units(list(planner = .study_spec_keys(p), meta = meta))
    list(parts = u[order(names(u))], order = attr(u, "ids"), style = p$style_edits, series = p$series_edits,
         rounding = .forced_rounding(p), reports = p$outputs,
         margin = page_arg(p, "T-14-3-1", "rtf_page", "margin_left_in"))
  }
  sectioned <- function(p, v) .set_toc_key(p, "section", stats::setNames(list(v), output_ids(p)[1L]))
  kinds <- list(
    `a footnote` = function(session, rv) rv$p <- footnote(rv$p, "A footnote left unsaved"),
    `report list` = function(session, rv) rv$p <- described(rv$p, "A description left unsaved"),
    `TOC: a section` = function(session, rv) rv$p <- sectioned(rv$p, "A section left unsaved"),
    `TOC: the order` = function(session, rv) rv$p <- .set_list_order(rv$p, rev(rv$p$outputs$output_id)),
    `the study's title` = function(session, rv) rv$meta[[2L]] <- "A study field left unsaved",
    rounding = function(session, rv) session$setInputs(rounding = setdiff(c("r", "sas"), .forced_rounding(rv$p))[[1L]]),
    treatment = function(session, rv) session$setInputs(study_treatment = "TRT02A"),
    token = function(session, rv) session$setInputs(tok_ANALYSIS_TYPE = "Left unsaved"),
    `a report's spec` = function(session, rv) {
      id <- tpl(rv$p)
      a <- .tpl_of(rv$p, id)$args
      a$x_label <- paste(c(a$x_label, "(left unsaved)"), collapse = " ")
      rv$p <- .write_report_population(rv$p, id, NULL, output = .tpl_output(rv$p, id, a))
    },
    `a new report` = function(session, rv) {
      tp <- .tpl_of(rv$p, tpl(rv$p))
      rv$p <- .spec_add_output(rv$p, tflspec::tfl_output("T-NEW", rv$p$spec$outputs[[tpl(rv$p)]]$kind,
                                                         template = list(name = tp$name, args = tp$args)))
    },
    `a report taken out` = function(session, rv) rv$p <- .spec_set_output(rv$p, "T-NEW", NULL),
    `all the study's fields` = function(session, rv) {
      for (f in setdiff(.study_fields(), c("study_id", "tflplanner"))) rv$meta[[f]] <- paste("Left unsaved:", f)
    },
    `a field and a report's footnote` = function(session, rv) {
      rv$meta$title <- "A field left with a footnote"
      rv$p <- footnote(rv$p, "A footnote left with a field")
    },
    `a report renamed` = function(session, rv) rv$p <- rename_output(rv$p, tpl(rv$p), "T-RENAMED"),
    `a code list` = function(session, rv) {
      rv$p <- set_study_codelist(rv$p, "SEX", data.frame(value = c("M", "F"), label = c("Men", "Women")))
    },
    `a population` = function(session, rv) rv$p <- .spec_study_edit(rv$p, function(st) {
      st$data$populations[[1L]]$label <- "A set left unsaved"
      st
    }),
    `a dataset` = function(session, rv) rv$p <- .spec_study_edit(rv$p, function(st) {
      st$data$datasets[[1L]]$path <- "data/adam/left-unsaved.rds"
      st
    }),
    `a report's page` = function(session, rv) rv$p <- set_page_arg(rv$p, "T-14-3-1", "rtf_page", "margin_left_in", "0.7"),
    `the study's page` = function(session, rv) rv$p <- .pgs_set_arg(rv$p, "@tflspec_v1/page_standard", "rtf_page", "margin_right_in", 0.7))
  # (the mix: all but the last two, which undo each other)
  kinds$mix <- function(session, rv) for (k in names(kinds)[1:9]) {
    if (k %in% c("rounding", "treatment", "token")) {
      if (k == "treatment") rv$p <- .spec_set_study_value(rv$p, c("settings", "treatment"), "TRT03A")
      if (k == "rounding") rv$p <- .spec_set_rounding(rv$p, setdiff(c("r", "sas"), .forced_rounding(rv$p))[[1L]])
    } else {
      kinds[[k]](session, rv)
      if (k == "a footnote") rv$p <- footnote(rv$p, "A footnote of the mix")
      if (k == "report list") rv$p <- described(rv$p, "A description of the mix")
      if (k == "TOC: a section") rv$p <- sectioned(rv$p, "A section of the mix")
    }
  }
  for (k in names(kinds)) {
    left <- NULL
    shiny::testServer(server_for("SAMPLE-01"), {
      session$flushReact()
      rv <- session$userData$rv
      expect_null(rv$draft, info = k)
      expect_no_warning(kinds[[k]](session, rv))
      session$flushReact()
      expect_true(session$userData$dirty(), info = k)
      session$elapse(2100)
      left <<- as_said(rv$p, rv$meta)
    })
    expect_true(file.exists(.draft_file("SAMPLE-01", home)), info = k)
    d <- .read_draft("SAMPLE-01", home)
    expect_null(attr(d, "unread"), info = k)
    # (its text and its fields say the same)
    expect_equal(d$planner$spec$study$study[["title"]], d$meta$title, info = k)
    shiny::testServer(server_for("SAMPLE-01"), {
      session$flushReact()
      rv <- session$userData$rv
      expect_false(is.null(rv$draft), info = k)
      expect_no_warning(session$setInputs(draft_restore = 1))
      back <- as_said(rv$p, rv$meta)
      for (w in names(left)) expect_identical(back[[w]], left[[w]], info = paste(k, "|", w))
      session$setInputs(save = 1)
      expect_false(session$userData$dirty(), info = k)
    })
    expect_length(list.files(dirname(.draft_file("SAMPLE-01", home)), "^draft"), 0L)
    s <- suppressMessages(open_study("SAMPLE-01", home = home))
    now <- as_said(s$planner, s$meta[.study_fields()])
    expect_identical(now$rounding, left$rounding, info = k)
    # (every part as it was left: in the files, not in the session alone)
    not_saved <- names(left$parts)[!vapply(names(left$parts), function(n) isTRUE(all.equal(now$parts[[n]], left$parts[[n]])), NA)]
    expect_identical(not_saved, character(), info = k)
    expect_identical(setdiff(names(now$parts), names(left$parts)), character(), info = k)
    expect_equal(now$reports$description, left$reports$description, info = k)
    expect_identical(now$margin, left$margin, info = k)
    f <- list.files(file.path(s$path, "programs", "tfl"), "[.]R$", full.names = TRUE)
    bad <- vapply(f, function(x) any(grepl("does not hold|has no value", readLines(x, warn = FALSE))), NA)
    expect_identical(basename(f)[bad], character(), info = k)
  }
})

test_that("a new figure or listing takes no rework: said, not dropped by the save", {
  for (ty in c("figure", "listing")) {
    expect_error(add_output(new_planner(), "X-1", type = ty, process_code = "x <- 1"), "Write the R in", info = ty)
  }
  expect_identical(add_output(new_planner(), "X-1", process_code = "x <- 1")$outputs$process_code, "x <- 1")
})

test_that("a draft of a study field and a report's text together bridges no whole study", {
  skip_on_cran()
  home <- local_home()
  suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  s$meta$title <- "A title left unsaved"
  s$planner <- .set_report_label(s$planner, output_ids(s$planner)[2L], "A description left unsaved")
  whole <- 0L
  bridge <- .spec_bridge
  local_mocked_bindings(.spec_bridge = function(..., only = NULL) {
    if (is.null(only)) whole <<- whole + 1L
    bridge(..., only = only)
  })
  .write_draft(s, home)
  expect_identical(whole, 0L)
  d <- .read_draft("SAMPLE-01", home)
  expect_identical(d$planner$spec$study$study$title, "A title left unsaved")
  expect_identical(d$planner$outputs$description[2], "A description left unsaved")
})
