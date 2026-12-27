# Unsaved changes of every kind, each alone: left, taken back in a new session, saved

test_that("each kind of unsaved change alone, and all of them: left, offered, taken back whole and saved", {
  skip_on_cran()
  home <- local_home()
  suppressMessages(sample_study_copy(home))
  suppressMessages(save_study(suppressMessages(open_study("SAMPLE-01", home = home)), home = home))
  tpl <- function(p) Filter(function(i) !is.null(.tpl_of(p, i)), p$outputs$output_id)[[1L]]
  footnote <- function(p, text) {
    f <- sheet_rows(p, "footer", "T-14-3-1")
    f$output_id <- NULL
    f$left[1] <- text
    set_sheet_rows(p, "footer", "T-14-3-1", f)
  }
  as_said <- function(p, meta) list(parts = .study_parts(list(planner = .study_spec_keys(p), meta = meta)),
                                    style = p$style_edits, series = p$series_edits, rounding = .forced_rounding(p),
                                    specs = p$spec$outputs)
  kinds <- list(
    `a footnote` = function(session, rv) rv$p <- footnote(rv$p, "A footnote left unsaved"),
    `report list` = function(session, rv) rv$p$outputs$description[2] <- "A description left unsaved",
    `TOC: a section` = function(session, rv) rv$p$outputs$section[1] <- "A section left unsaved",
    `TOC: the order` = function(session, rv) rv$p$outputs <- `rownames<-`(rv$p$outputs[rev(seq_len(nrow(rv$p$outputs))), , drop = FALSE], NULL),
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
    `a report taken out` = function(session, rv) rv$p <- .spec_set_output(rv$p, "T-NEW", NULL))
  # (the mix: all but the last two, which undo each other)
  kinds$mix <- function(session, rv) for (k in names(kinds)[1:9]) {
    if (k %in% c("rounding", "treatment", "token")) {
      if (k == "treatment") rv$p$study[["treatment"]] <- "TRT03A"
      if (k == "rounding") rv$p <- .spec_set_rounding(rv$p, setdiff(c("r", "sas"), .forced_rounding(rv$p))[[1L]])
    } else {
      kinds[[k]](session, rv)
      if (k == "a footnote") rv$p <- footnote(rv$p, "A footnote of the mix")
      if (k == "report list") rv$p$outputs$description[2] <- "A description of the mix"
      if (k == "TOC: a section") rv$p$outputs$section[1] <- "A section of the mix"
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
    expect_equal(now$parts[["report list"]]$description, left$parts[["report list"]]$description, info = k)
    f <- list.files(file.path(s$path, "programs", "tfl"), "[.]R$", full.names = TRUE)
    bad <- vapply(f, function(x) any(grepl("does not hold|has no value", readLines(x, warn = FALSE))), NA)
    expect_identical(basename(f)[bad], character(), info = k)
  }
})
