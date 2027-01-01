# A report the TOC brings has style templates only: its template is chosen in
# the template's box of Make a report (2-4-8-2), and the TOC's title,
# footnotes and analysis set stay (2-4-8-3)

# the planner with a TOC taken in: one report of each kind (its set matched),
# and one whose population is no set of the study
toc_reports <- function(p) {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  writeLines(c("No.,Kind,Title,Population,Footnotes,Datasets",
               "T-91,Table,TOC table,Safety Analysis Set,TOC footnote,ADSL",
               "F-91,Figure,TOC figure,Safety Analysis Set,TOC footnote,",
               "L-91,Listing,TOC listing,Safety Analysis Set,TOC footnote,ADVS",
               "T-92,Table,Screen failures,All Screen Failures,,"), f)
  sp <- tflspec::tfl_read_toc(f, map = c(
    output_id = "No.", type = "Kind", title = "Title", population = "Population",
    footnote = "Footnotes", datasets = "Datasets"))
  suppressMessages(toc_apply(p, sp, toc_changes(p, sp),
                             populations = c("T-91" = "SAF", "F-91" = "SAF", "L-91" = "SAF")))
}
kinds_tpl <- c("T-91" = "tflspec_v1/t_disposition", "F-91" = "tflspec_v1/f_km", "L-91" = "tflspec_v1/l_records")
set_of <- function(p, id) tflspec::tfl_report_set(p$spec$outputs[[id]], p$spec$study)

test_that("a template chosen for a report of the TOC: title, footnotes, set and dataset kept, the import's rows gone", {
  p0 <- toc_reports(open_study(sample_for_add())$planner)
  for (id in names(kinds_tpl)) {
    expect_true(.report_empty(p0, id), info = id)
    was <- p0$spec$outputs[[id]]
    p <- .spec_choose_template(p0, id, kinds_tpl[[id]])
    o <- p$spec$outputs[[id]]
    expect_identical(.tpl_of(p, id)$name, kinds_tpl[[id]], info = id)
    expect_false(.report_empty(p, id))
    expect_identical(o[c("label", "tokens")], was[c("label", "tokens")], info = id)
    expect_identical(o$page$titles, was$page$titles, info = id)
    expect_identical(set_of(p, id), "SAF", info = id)
    # (the rows of the import would stand over the template's)
    expect_length(o$data, 0L)
    expect_length(o$ard, 0L)
    fn <- .pgs_lines(.pgs_spec(p), id, "footnotes")
    expect_identical(fn$left[!fn$omitted & !is.na(fn$left)], "TOC footnote", info = id)
  }
  # (the last of them, the listing: the dataset the TOC names)
  expect_identical(.tpl_of(p, "L-91")$args$from, "ADVS")
  # no set in the report: the template's default is not written as its own
  q <- .spec_choose_template(p0, "T-92", "tflspec_v1/t_dm_baseline")
  new <- .new_template_output("T-93", "table", list(name = "tflspec_v1/t_dm_baseline"), p0$spec$study)
  expect_identical(q$spec$outputs[["T-92"]]$template, new$template)
})

test_that("a page style picked instead of the usual one: said before the template's page replaces it", {
  p <- .spec_add_template(open_study(sample_for_add())$planner, tflspec::tfl_output(
    "T-94", "table", template = list(name = c("tflspec_v1/page_small", "tflspec_v1/style_table"))), label = "x")
  expect_identical(.styles_picked(p$spec$outputs[["T-94"]]), "tflspec_v1/page_small")
  expect_length(.styles_picked(toc_reports(p)$spec$outputs[["T-91"]]), 0L)
  shown <- watch_add()
  shiny::testServer(server_for(sample_for_add()), {
    rv <- session$userData$rv
    rv$p <- p
    session$setInputs(target = "T-94", nav = "make", step = "content", content_nav = "content")
    suppressWarnings(suppressMessages(session$setInputs(tpl_switch = "tflspec_v1/t_summary")))
    expect_match(add_text(add_modal(shown)), "page_small", fixed = TRUE)
    expect_null(.tpl_from(rv$p, "T-94")$name)
    suppressWarnings(suppressMessages(session$setInputs(tpl_switch_ok = 1)))
    expect_identical(.tpl_of(rv$p, "T-94")$name, "tflspec_v1/t_summary")
  })
})

test_that("rows a person put in the report are its own: kept", {
  p <- toc_reports(open_study(sample_for_add())$planner)
  o <- p$spec$outputs[["F-91"]]
  o$data[[1L]]$where <- "AGE > 70"
  p <- .spec_set_output(p, "F-91", o)
  expect_false(.report_empty(p, "F-91"))
  p2 <- .spec_choose_template(p, "F-91", "tflspec_v1/f_km")
  expect_identical(p2$spec$outputs[["F-91"]]$data, p$spec$outputs[["F-91"]]$data)
  # a card of its own that reads the import's row: the row stays with it
  p <- toc_reports(open_study(sample_for_add())$planner)
  o <- p$spec$outputs[["F-91"]]
  o$content <- list(list(fn = "ggplot", args = list(data = o$data[[1L]]$id)))
  p$spec$outputs[["F-91"]] <- o
  expect_false(.report_empty(p, "F-91"))
  expect_identical(.spec_choose_template(p, "F-91", "tflspec_v1/f_km")$spec$outputs[["F-91"]]$data, o$data)
})

test_that("on the screen: the box offers the templates, the choice makes a template report, saved and opened again the same", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    rv$p <- toc_reports(rv$p)
    session$setInputs(target = "T-91", nav = "make", step = "content", content_nav = "content")
    head <- output$tpl_card_head$html
    expect_match(head, "Choose a template", fixed = TRUE)
    offered <- regmatches(head, gregexpr('(?<=option value=")[^"]+', head, perl = TRUE))[[1L]]
    expect_setequal(offered, .tpl_list("table", rv$study$path)$name)
    # a trial run says what to do first, and runs nothing
    session$setInputs(trial_run = 1)
    expect_identical(shown$notes[[length(shown$notes)]]$text, "Choose a template first.")
    # chosen: no question, nothing is dropped
    asked <- length(shown$modals)
    suppressWarnings(suppressMessages(session$setInputs(tpl_switch = "tflspec_v1/t_disposition")))
    expect_length(shown$modals, asked)
    expect_identical(.tpl_of(rv$p, "T-91")$name, "tflspec_v1/t_disposition")
    expect_match(output$tpl_card_head$html, "Change the template", fixed = TRUE)
    keep <- rv$p$spec$outputs[["T-91"]]
    # (saved before another report is opened)
    suppressWarnings(suppressMessages(open_report(session, "T-92")))
    again <- open_study(rv$study$path)$planner$spec$outputs[["T-91"]]
    suppressWarnings(suppressMessages(session$setInputs(tpl_switch = "tflspec_v1/t_dm_baseline")))
    said <- vapply(shown$notes, `[[`, "", "text")
    expect_true(any(grepl("All Screen Failures", said, fixed = TRUE)))
    expect_identical(rv$p$spec$outputs[["T-92"]]$tokens$OUTPUT_POPULATION, "All Screen Failures")
    expect_identical(again$template, keep$template)
    expect_identical(again$tokens, keep$tokens)
    expect_identical(again$page, keep$page)
  })
})

test_that("a report nothing was defined in never ran: no question at a save; one that ran and loses its columns is asked about", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    asked <- function() sum(grepl("save_stops_ok", vapply(shown$modals, function(m) paste(as.character(m), collapse = ""), ""),
                                  fixed = TRUE))
    save <- function(n) suppressWarnings(suppressMessages(session$setInputs(save = n)))
    rv$p <- toc_reports(rv$p)
    session$setInputs(target = "L-91", nav = "make", step = "content", content_nav = "content")
    save(1)
    suppressWarnings(suppressMessages(session$setInputs(tpl_switch = "tflspec_v1/l_records")))
    save(2)
    expect_identical(asked(), 0L)
    expect_false(session$userData$dirty())
    expect_identical(.tpl_of(open_study(rv$study$path)$planner, "L-91")$name, "tflspec_v1/l_records")
    # its columns given, then taken away again: now it ran before
    none <- rv$p
    rv$p$spec$outputs[["L-91"]]$template$args$columns <- list(list(vars = "USUBJID"), list(vars = "AVAL"))
    save(3)
    prog <- file.path(rv$study$path, study_layout()[["programs_tfl"]], report_info(rv$p, "L-91")$program)
    expect_identical(.program_stop(readLines(prog, encoding = "UTF-8")), NA_character_)
    rv$p <- none
    save(4)
    expect_identical(asked(), 1L)
  })
})

test_that("a report with cards of its own: asked first, the cards stay", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    expect_null(.tpl_of(rv$p, "T-14-1-1"))
    own <- rv$p$spec$outputs[["T-14-1-1"]]$content
    session$setInputs(target = "T-14-1-1", nav = "make", step = "content", content_nav = "content")
    suppressWarnings(suppressMessages(session$setInputs(tpl_switch = "tflspec_v1/t_summary")))
    expect_null(.tpl_of(rv$p, "T-14-1-1"))
    expect_match(add_text(add_modal(shown)), "own cards are kept", fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(tpl_switch_ok = 1)))
    expect_identical(.tpl_of(rv$p, "T-14-1-1")$name, "tflspec_v1/t_summary")
    expect_identical(rv$p$spec$outputs[["T-14-1-1"]]$content, own)
  })
})
