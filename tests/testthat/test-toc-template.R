# A report the TOC brings has style templates only: its template is chosen in
# the template's box of Make a report (2-4-8-2), and the TOC's title,
# footnotes and analysis set stay (2-4-8-3)

# the planner with one report of each kind as toc_apply() writes them
# (`pop`: the set the TOC's population was matched to)
toc_reports <- function(p, pop = "SAF") {
  toc <- list(outputs = data.frame(
    output_id = c("T-91", "F-91", "L-91"), type = c("table", "figure", "listing"),
    title = c("TOC table", "TOC figure", "TOC listing")))
  for (i in 1:3) {
    id <- toc$outputs$output_id[i]
    p <- add_output(p, id, type = toc$outputs$type[i], description = toc$outputs$title[i], population = pop)
    p <- .pgs_set_token(p, id, "OUTPUT_TITLE", toc$outputs$title[i])
    p <- .pgs_set_line(p, id, "footnotes", "5", left = "TOC footnote")
  }
  p
}
kinds_tpl <- c("T-91" = "tflspec_v1/t_disposition", "F-91" = "tflspec_v1/f_km", "L-91" = "tflspec_v1/l_records")

test_that("a template chosen for a report of styles only: title, footnotes and set kept, the set's own rows gone", {
  p0 <- toc_reports(open_study(sample_for_add())$planner)
  for (id in names(kinds_tpl)) {
    expect_true(.report_empty(p0, id), info = id)
    was <- p0$spec$outputs[[id]]
    p <- .spec_choose_template(p0, id, kinds_tpl[[id]])
    o <- p$spec$outputs[[id]]
    expect_identical(.tpl_of(p, id)$name, kinds_tpl[[id]], info = id)
    expect_false(.report_empty(p, id))
    expect_identical(o[c("label", "tokens")], was[c("label", "tokens")], info = id)
    expect_identical(report_population(p, id), "SAF", info = id)
    # (the rows that only carried the set would stand over the template's)
    expect_length(o$data, 0L)
    expect_length(o$ard, 0L)
    fn <- .pgs_lines(.pgs_spec(p), id, "footnotes")
    fn <- fn[!fn$omitted, , drop = FALSE]
    expect_identical(fn$left[!is.na(fn$left)], "TOC footnote", info = id)
  }
})

test_that("rows a person put in the report are its own: kept", {
  p <- toc_reports(open_study(sample_for_add())$planner)
  o <- p$spec$outputs[["F-91"]]
  o$data[[1L]]$where <- "AGE > 70"
  p <- .spec_set_output(p, "F-91", o)
  expect_false(.report_empty(p, "F-91"))
  p2 <- .spec_choose_template(p, "F-91", "tflspec_v1/f_km")
  expect_identical(p2$spec$outputs[["F-91"]]$data, p$spec$outputs[["F-91"]]$data)
})

test_that("on the screen: the box offers the templates, the choice makes a template report, saved and opened again the same", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    p <- toc_reports(rv$p)
    # (a TOC's text that is no set of the study, no set matched)
    p <- .pgs_set_token(add_output(p, "T-92", description = "Screen failures"), "T-92", "OUTPUT_POPULATION", "All Screen Failures")
    rv$p <- p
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
    n <- length(shown$notes)
    suppressWarnings(suppressMessages(open_report(session, "T-92")))
    suppressWarnings(suppressMessages(session$setInputs(tpl_switch = "tflspec_v1/t_dm_baseline")))
    said <- vapply(shown$notes, `[[`, "", "text")
    expect_true(any(grepl("All Screen Failures", said, fixed = TRUE)))
    expect_identical(rv$p$spec$outputs[["T-92"]]$tokens$OUTPUT_POPULATION, "All Screen Failures")
    keep <- rv$p$spec$outputs[["T-91"]]
    s <- suppressWarnings(suppressMessages(save_study(session$userData$rv$study |> utils::modifyList(list(planner = rv$p)))))
    again <- open_study(s$path)$planner$spec$outputs[["T-91"]]
    expect_identical(again$template, keep$template)
    expect_identical(again$tokens, keep$tokens)
    expect_identical(again$page, keep$page)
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
