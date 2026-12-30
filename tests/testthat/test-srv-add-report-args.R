# Adding from a template: its arguments, its set and population, the study's
# copy (on the whole app, as test-srv-add-report-gaps.R).

skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

# ---- a template figure ------------------------------------------------------------------------

test_that("a template figure's preview draws the picture, says when the definition has changed, and waits for a required argument", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "figure", modal_how = "template", modal_tpl_figure = "tflspec_v1/f_km",
                      modal_id = "F-ZZ-8", modal_desc = "Own title", modal_section = "")
    suppressWarnings(session$setInputs(add_ok = 1))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, "F-ZZ-8", list(by = "TRT01A", param = "TTSKIN", population = "SAF"))
    expect_identical(.tpl_of(rv$p, "F-ZZ-8")$name, "tflspec_v1/f_km")
    session$setInputs(target = "F-ZZ-8", nav = "make", step = "content", content_nav = "content",
                      fig_right = "code")
    expect_match(add_html(output$tpl_fig_out$html), "Trial run draws the figure", fixed = TRUE)
    # (the code tab is what is looked at: the result tab is not put in front)
    suppressWarnings(press_preview(session))
    expect_match(add_html(output$tpl_fig_out$html), "data:image/png;base64,", fixed = TRUE)
    expect_false(grepl("Changed since this preview", add_html(output$tpl_fig_out$html), fixed = TRUE))
    expect_true(is.na(add_nav(shown, "fig_right")))
    # a definition changed since: said above the picture
    session$setInputs(tpl_tflspec_v1_f_km__conf_level = 0.9)
    expect_match(add_html(output$tpl_fig_out$html), "Changed since this preview", fixed = TRUE)
    # a required argument emptied: the preview waits for it; the tab shown stays (#1234)
    suppressWarnings(session$setInputs(fig_right = "code", tpl_tflspec_v1_f_km__by = ""))
    expect_null(add_args(rv$p, "F-ZZ-8")$by)
    suppressWarnings(press_preview(session))
    expect_match(add_text(output$tpl_fig_out$html), "Required arguments are empty (the preview waits for them): by (", fixed = TRUE)
    expect_true(is.na(add_nav(shown, "fig_right")))
  })
})

test_that("a template figure with a set: its preview and its expanded code are the set's subjects; a set tflspec cannot make them for is the pane's message, no R error (canon 11-15)", {
  skip_if_not("study" %in% names(formals(tflspec::tfl_content_run)),
              "this tflspec's tfl_content_run() takes no study (tflspec A2-2)")
  id <- sample_for_add()
  shown <- watch_add()
  # (tflspec's own call, watched: the study it is given, and a set it
  # cannot make the subjects of, as it stops then -- class tfl_fig_subjects)
  run <- tflspec::tfl_content_run
  seen <- new.env()
  local_mocked_bindings(
    tfl_content_run = function(output, data, study = NULL) {
      seen$output <- output
      seen$study <- study
      if (isTRUE(seen$refuse)) {
        stop(structure(class = c("tfl_fig_subjects", "error", "condition"),
                       list(message = paste0(output$id, ": the report's analysis set: 'NOSUCH' is ",
                                             "not an analysis set; the figure would draw every subject."),
                            call = NULL)))
      }
      run(output, data, study = study)
    },
    .package = "tflspec")
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "figure", modal_how = "template", modal_tpl_figure = "tflspec_v1/f_km",
                      modal_id = "F-SJ-1", modal_desc = "Own title", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, "F-SJ-1", list(param = "TTSKIN", population = "SAF", by = "TRT01A"))
    rid <- "F-SJ-1"
    expect_identical(.o_population(rv$p$spec$outputs[[rid]]), "SAF")
    # (the result tabs as the browser has them: Report result selected)
    session$setInputs(target = rid, nav = "make", step = "content", content_nav = "content",
                      fig_right = "result")
    # the preview: tflspec is given the study the program writer has, so the
    # figure is drawn from the set's subjects (its code makes them first)
    suppressWarnings(suppressMessages(press_preview(session)))
    expect_match(add_html(output$tpl_fig_out$html), "data:image/png;base64,", fixed = TRUE)
    expect_s3_class(seen$study, "tfl_study_spec")
    expect_identical(seen$study$dir, rv$p$spec$study$dir)
    code <- tflspec::tfl_content_code(seen$output, study = seen$study)
    expect_false(any(grepl("^stop\\(", code)))
    # a set tflspec cannot make the subjects of: said in the pane, no picture
    # and no R error
    seen$refuse <- TRUE
    suppressWarnings(suppressMessages(press_preview(session)))
    pane <- add_text(output$tpl_fig_out$html)
    expect_match(pane, "The figure could not be drawn:", fixed = TRUE)
    expect_match(pane, "the figure would draw every subject", fixed = TRUE)
    expect_false(grepl("data:image/png;base64,", add_html(output$tpl_fig_out$html), fixed = TRUE))
  })
})

# ---- demog: the dialog's untouched fields, the switch, the population ---------------------

test_that("Add writes no argument from the dialog: minimal, none; full, the samples of those with no default, shown in the builder (2-4-1-7)", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    nm <- "tflspec_v1/t_summary"
    own <- function(rid) setdiff(names(.tpl_args_of(rv$p$spec$outputs[[rid]]$template)),
                                 c("from", "subject_from", "population"))
    # (the tests' reports are minimal, helper-app.R: nothing written)
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_tpl_table = nm,
                      modal_id = "T-ZD-1", modal_desc = "Own title", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    expect_false(any(c("continuous", "categorical") %in% own("T-ZD-1")))
    # (full: the samples of the arguments with no default, in the fields)
    suppressMessages(setup_tflplanner(report_params = "full"))
    session$setInputs(add = 2, modal_type = "table", modal_how = "template", modal_tpl_table = nm,
                      modal_id = "T-ZD-2", modal_desc = "Own title", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 2)))
    args <- add_args(rv$p, "T-ZD-2")
    smp <- Filter(function(x) is.null(x$default) && length(x$sample), .tpl_params(nm))
    expect_true(length(smp) > 0L)
    for (a in names(smp)) expect_identical(as.character(unlist(args[[a]])), as.character(smp[[a]]$sample))
    session$setInputs(target = "T-ZD-2", nav = "make", step = "content", content_nav = "content")
    card <- paste0(add_html(output$tpl_card$html), add_html(output$tpl_card_ard$html),
                   add_html(output$tpl_card_data$html))
    expect_match(card, as.character(smp[[1L]]$sample[[1L]]), fixed = TRUE)
    suppressMessages(setup_tflplanner(report_params = "minimal"))
    # (a field changed in the builder is written: FALSE as the flag, not "false")
    session$setInputs(add = 3, modal_type = "table", modal_how = "template", modal_tpl_table = nm,
                      modal_id = "T-ZD-3")
    suppressMessages(session$setInputs(add_ok = 3))
    tpl_fill(session, output, "T-ZD-3", list(population = "SAF", by = "TRT01A", continuous = "AGE",
                                              total_label = "All", missing_row = FALSE))
    args <- add_args(rv$p, "T-ZD-3")
    expect_identical(args$total_label, "All")
    expect_identical(args$missing_row, FALSE)
  })
})

test_that("a switch to t_summary and back keeps the report's set by one rule, as the template's argument (A2-T; review M12)", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_tpl_table = "tflspec_v1/t_shift",
                      modal_id = "T-ZZ-7", modal_desc = "Own title", modal_section = "")
    suppressMessages(session$setInputs(add_ok = 1))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, "T-ZZ-7", list(population = "SAF", by = "TRT01A"))
    session$setInputs(target = "T-ZZ-7", nav = "make", step = "content", content_nav = "content")
    invisible(suppressMessages(output$tpl_card$html))
    session$setInputs(tpl_switch = "tflspec_v1/t_summary")
    dlg <- add_text(add_modal(shown))
    expect_match(dlg, "Analysis set SAF: the report's, kept", fixed = TRUE)
    expect_false(grepl("To the report's population", dlg, fixed = TRUE))
    expect_false(grepl("Arguments dropped:[^.]*population", dlg))
    suppressWarnings(suppressMessages(session$setInputs(tpl_switch_ok = 1)))
    expect_identical(.tpl_of(rv$p, "T-ZZ-7")$name, "tflspec_v1/t_summary")
    expect_identical(add_args(rv$p, "T-ZZ-7")$population, "SAF")
    expect_null(rv$p$spec$outputs[["T-ZZ-7"]]$common)
    # (back: the argument kept as it is)
    session$setInputs(tpl_switch = "tflspec_v1/t_shift")
    dlg <- add_text(add_modal(shown))
    expect_match(dlg, "Analysis set SAF: the report's, kept", fixed = TRUE)
    expect_false(grepl("From the report's population", dlg, fixed = TRUE))
    suppressWarnings(suppressMessages(session$setInputs(tpl_switch_ok = 2)))
    expect_identical(.tpl_of(rv$p, "T-ZZ-7")$name, "tflspec_v1/t_shift")
    expect_identical(.tpl_of(rv$p, "T-ZZ-7")$args$population, "SAF")
    # (never `common:` -- A2-T)
    expect_null(rv$p$spec$outputs[["T-ZZ-7"]]$common)
  })
})

test_that("a template with no population: no ARD run and no error note, the preview waits; its field's tip is the usual one", {
  # (t_summary: its analysis set an argument with no default, A2-T)
  id <- sample_for_add()
  # (the set is taken out right after it was put in: a person takes longer than
  # .tpl_stale_say()'s seconds, this test does not since the preview is made behind)
  withr::local_options(tflplanner.tpl_stale_window = 0)
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_tpl_table = "tflspec_v1/t_summary",
                      modal_id = "T-ZZ-8", modal_desc = "Own title", modal_section = "")
    # (the dialog's population field: the analysis set's tip, not tflspec's note)
    dlg <- add_html(add_modal(shown))
    expect_false(grepl("not a template parameter", dlg, fixed = TRUE))
    suppressMessages(session$setInputs(add_ok = 1))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, "T-ZZ-8", list(population = "SAF", by = "TRT01A", categorical = "EOSSTT"))
    session$setInputs(target = "T-ZZ-8", nav = "make", step = "data", content_nav = "content")
    expect_false(grepl("not a template parameter", add_html(output$tpl_card_data$html), fixed = TRUE))
    session$setInputs(tpl_tflspec_v1_t_summary__population = "")
    expect_identical(.tpl_missing_report(rv$p, "T-ZZ-8"), "population")
    n0 <- length(shown$notes)
    suppressWarnings(press_preview(session))
    new <- shown$notes[-seq_len(n0)]
    expect_length(new, 1L)
    expect_identical(new[[1L]]$type, "warning")
    expect_match(new[[1L]]$text, "Required arguments are empty: population", fixed = TRUE)
  })
})

test_that("a summary's preview (demog's arguments) reads the study standard the report resolves with: its count cells and arm headings", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  # (a report names <series>/<template>: the study holds its copy)
  invisible(tfl_copy_templates(s$path, series = test_series))
  # (the values' text from the study's code list, as demog's default said it)
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output("T-DM", "table", label = "Demog",
                           template = list(name = "tflspec_v1/t_summary",
                                           args = list(by = "TRT01A", continuous = "AGE", categorical = "SEX",
                                                       value_labels = list(
                                                         SEX = tflspec::tfl_r("study$codelists$SEX"))))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "Demog", population = "SAF")
  s <- suppressMessages(save_study(s, home = home))
  suppressMessages(fetch_ard(s, "T-DM", home = home))
  ard <- ard_raw(s, "T-DM", home = home)
  skip_if(is.null(ard), "the report's ARD was not made")
  # (a study standard as tflspec's spec-yaml study says it: its copy's
  # style_table, plan_cells' categorical and plan_col_header's lines -- the
  # template's study references)
  f <- file.path(s$path, "spec", "series", "tflspec_v1", "templates", "style_table.yml")
  x <- readLines(system.file("extdata", "spec-yaml", "series", "tflspec_v1", "templates",
                             "style_table.yml", package = "tflspec"), encoding = "UTF-8")
  writeLines(x, f, useBytes = TRUE)
  r <- tflspec::tfl_resolve_output(.code_spec(s$planner)$outputs[["T-DM"]], .code_spec(s$planner)$study)
  cells <- Filter(function(it) identical(it$fn, "plan_cells"), r$content)[[1L]]$args
  expect_false(is.null(cells$categorical))
  expect_true(any(vapply(r$content, function(it) identical(it$fn, "plan_col_header"), NA)))
  pages <- .preview_content_pages(s$planner, "T-DM", list(ard = ard))
  hdr <- unlist(pages[[1L]]$col_header)
  expect_true(any(grepl("^[(]N=[0-9]+[)]$", hdr)))
  expect_true("Characteristic" %in% hdr)
  # (the categorical rows' values, indented: hard spaces taken away)
  txt <- trimws(gsub(" ", " ", unlist(lapply(pages[[1L]]$data, as.character)), fixed = TRUE))
  expect_true(all(c("Female", "Male") %in% txt))
})

# ---- Add from a series template: the study's copy only (canon 11-24) ------------------------

test_that("Add from a series template reads the study's copy; one the study has not copied is not added", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    dir <- rv$study$path
    nm <- "tflspec_v1/t_summary"
    # (the study's copy is made with the study, or by the series screen: here
    # by hand, nothing on adding the report)
    invisible(tfl_copy_templates(dir, nm))
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_id = "T-TC-1",
                      modal_desc = "Own title", modal_tpl_table = nm)
    session$setInputs(add_ok = 1)
    expect_true("T-TC-1" %in% rv$p$outputs$output_id)
    expect_false(any(grepl("Copied the template", add_notes(shown), fixed = TRUE)))
    # a series template the study has no copy of: not added, said
    unlink(.tpl_copy_file(dir, nm))
    n <- length(shown$notes)
    session$setInputs(add = 2, modal_type = "table", modal_how = "template", modal_id = "T-TC-2",
                      modal_desc = "Own title", modal_tpl_table = nm)
    session$setInputs(add_ok = 2)
    expect_false("T-TC-2" %in% rv$p$outputs$output_id)
    new <- add_notes(shown)[seq_len(length(shown$notes) - n) + n]
    expect_true(any(grepl("has no copy of the template tflspec_v1/t_summary", new, fixed = TRUE)))
    expect_false(file.exists(.tpl_copy_file(dir, nm)))
  })
})

# ---- a template's argument of role population (canon 12-21) ----------------------------------

test_that("a template with no argument of role population: no population field, Create works, no set (canon 12-21)", {
  id <- sample_for_add()
  shown <- watch_add()
  # (t_summary as a template with no such argument: a best practice of a
  # template, no feature of the package -- nothing asks for a set)
  orig <- .tpl_params
  local_mocked_bindings(.tpl_params = function(name) {
    p <- orig(name)
    if (identical(name, "tflspec_v1/t_summary")) p$population <- NULL
    p
  })
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "table", modal_how = "template",
                      modal_tpl_table = "tflspec_v1/t_summary", modal_id = "T-NR-1", modal_desc = "Own title")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    # (its arguments in the builder, spec 2-4-1: no field of a set)
    # (read before the value: an edit leaves the card as it is drawn)
    h <- paste0(add_html(output$tpl_card_data$html), add_html(output$tpl_card_ard$html),
                add_html(output$tpl_card$html))
    tpl_fill(session, output, "T-NR-1", list(by = "TRT01A"))
    expect_false(grepl("tpl_tflspec_v1_t_summary__population", h, fixed = TRUE))
    expect_match(h, 'id="tpl_tflspec_v1_t_summary__by"', fixed = TRUE)
    expect_identical(.tpl_of(rv$p, "T-NR-1")$args$by, "TRT01A")
    expect_false(any(grepl("Fill in the required", add_notes(shown), fixed = TRUE)))
    expect_true("T-NR-1" %in% rv$p$outputs$output_id)
    expect_null(.tpl_of(rv$p, "T-NR-1")$args$population)
    # (the report list: a dash, no set)
    rows <- .report_rows(rv$p)
    expect_identical(rows$population[rows$output_id == "T-NR-1"], "\u2014")
  })
})

test_that("the argument of role population is a pick of the study's populations; choosing it writes the report's set (canon 12-21)", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "table", modal_how = "template",
                      modal_tpl_table = "tflspec_v1/t_summary", modal_id = "T-RP-1", modal_desc = "Own title")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    # (its field in the builder's data step, spec 2-4-1)
    tpl_fill(session, output, "T-RP-1")
    h <- add_html(output$tpl_card_data$html)
    at <- regexpr('<select [^>]*id="tpl_tflspec_v1_t_summary__population"', h)
    expect_true(at > 0)
    fld <- substr(h, at, at + 3000L)
    pops <- as.character(stats::na.omit(rv$p$ard$populations$population_id))
    expect_gt(length(pops), 0L)
    for (pid in pops) expect_match(fld, sprintf('value="%s"', pid), fixed = TRUE)
    # (a pick, as its definition says: a selectize, its options in the
    # script after it -- not the native select the set control was)
    expect_match(fld, 'data-for="tpl_tflspec_v1_t_summary__population"', fixed = TRUE)
    # (chosen: the argument written, and the report's set with it)
    tpl_fill(session, output, "T-RP-1", list(population = pops[[1L]], by = "TRT01A"))
    expect_identical(.tpl_of(rv$p, "T-RP-1")$args$population, pops[[1L]])
    expect_identical(.o_population(rv$p$spec$outputs[["T-RP-1"]]), pops[[1L]])
    rows <- .report_rows(rv$p)
    expect_identical(rows$population[rows$output_id == "T-RP-1"], pops[[1L]])
  })
})

test_that("the builder's fields follow the template's dataset pick: a field's columns are its def's data row's (12-21)", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    nm <- "tflspec_v1/f_box"
    skip_if(!nm %in% .tpl_list("figure")$name, "no f_box in the sample's series")
    data <- .tpl_data_cols(rv$study$path, rv$p)
    # (two record datasets: `a` has a column neither `b` nor ADSL has)
    recs <- setdiff(names(data), "ADSL")
    skip_if(!"ADSL" %in% names(data) || length(recs) < 2L, "the sample has no two record datasets")
    a <- recs[[1L]]
    b <- recs[[2L]]
    only_ae <- setdiff(names(data[[a]]), c(names(data[[b]]), names(data$ADSL)))
    skip_if(!length(only_ae), "no column of the first dataset's own")
    b_col <- setdiff(names(data[[b]]), names(data$ADSL))[1L]
    skip_if(is.na(b_col), "no column of the second dataset's own")
    box <- function() {
      session$flushReact()
      paste(vapply(c("tpl_card_data", "tpl_card_ard", "tpl_card", "tpl_card_fig"), function(o) {
        add_html(tryCatch(output[[o]]$html, error = function(e) NULL))
      }, ""), collapse = "")
    }
    fld <- function(h, a) {
      at <- regexpr(sprintf('<select [^>]*id="tpl_tflspec_v1_f_box__%s"', a), h)
      expect_true(at > 0, info = a)
      sub("</select>.*$", "", substr(h, at, nchar(h)))
    }
    session$setInputs(add = 1, modal_type = "figure", modal_how = "template",
                      modal_tpl_figure = nm, modal_id = "F-BX-1", modal_desc = "Own title", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    tpl_fill(session, output, "F-BX-1")
    # (`value` reads vars(rec_sub), the row its `from` fills: no dataset
    # chosen yet, every dataset's columns)
    h <- box()
    expect_match(fld(h, "value"), sprintf('value="%s"', only_ae[[1L]]), fixed = TRUE)
    # (the dataset picked: the card drawn again, `value` offers its columns
    # only, the pick shows the choice)
    tpl_fill(session, output, "F-BX-1", list(from = b))
    h <- box()
    v <- fld(h, "value")
    expect_false(grepl(sprintf('value="%s"', only_ae[[1L]]), v, fixed = TRUE))
    expect_match(v, sprintf('value="%s"', b_col), fixed = TRUE)
    expect_match(fld(h, "from"), sprintf('<option value="%s" selected>', b), fixed = TRUE)
    # (`by` reads adsl_sub, whose row reads `subject_from`: ADSL's columns still)
    expect_false(grepl(sprintf('value="%s"', only_ae[[1L]]), fld(h, "by"), fixed = TRUE))
  })
})
