# The branches of R/srv_add_report.R the other tests leave out: the Add
# dialog's two ways (code and template) with what they refuse, the template
# report's cards (edit, revert, switch, data, convert to code) and its panes
# -- driven through shiny::testServer() on the whole app, as the other server
# tests do.

skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

# (a server takes long to start: the cases of one dialog run on one)

# ---- Add, as code ------------------------------------------------------------------------

test_that("Add as code: prefix, section and description are kept, blanks are left empty, an ID that exists is refused, and the new report's tab opens", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    # a report with all its fields
    rv <- session$userData$rv
    session$setInputs(add = 1)
    expect_match(add_modal(shown), "Add a report", fixed = TRUE)
    session$setInputs(modal_type = "listing", modal_tpl_listing = "tflspec_v1/page_standard", modal_id = "L-ZZ-1",
                      modal_desc = "  Zebra listing ", modal_section = " Zebras ")
    session$setInputs(add_ok = 1)
    row <- add_row(rv$p, "L-ZZ-1")
    expect_identical(nrow(row), 1L)
    expect_identical(row$description, "Zebra listing")
    expect_identical(row$section, "Zebras")
    expect_identical(add_nav(shown, "nav"), "make")
    expect_identical(add_nav(shown, "step"), "content")
    expect_gte(shown$removed, 1L)
    # a blank description: nothing is made (the description is the report's title); a blank section is left empty
    rv <- session$userData$rv
    n0 <- nrow(rv$p$outputs)
    session$setInputs(add = 1, modal_type = "figure", modal_tpl_figure = c("tflspec_v1/page_standard", "tflspec_v1/style_figure"), modal_id = "F-ZZ-2",
                      modal_desc = "   ", modal_section = "")
    session$setInputs(add_ok = 2)
    expect_identical(nrow(rv$p$outputs), n0)
    session$setInputs(modal_desc = "Own title")
    session$setInputs(add_ok = 3)
    row <- add_row(rv$p, "F-ZZ-2")
    expect_identical(nrow(row), 1L)
    expect_true(is.na(row$section))
    expect_identical(report_info(rv$p, "F-ZZ-2")$type, "figure")
    # an ID that exists
    rv <- session$userData$rv
    before <- rv$p$outputs$output_id
    session$setInputs(add = 1, modal_type = "listing", modal_tpl_listing = "tflspec_v1/page_standard", modal_id = "L-16-2-7",
                      modal_desc = "Own title")
    suppressMessages(session$setInputs(add_ok = 4))
    expect_identical(rv$p$outputs$output_id, before)
    expect_match(add_notes(shown)[length(shown$notes)], "L-16-2-7' is already on the list", fixed = TRUE)
    expect_identical(shown$notes[[length(shown$notes)]]$type, "error")
  })
})

test_that("2-4-7, 2-4-7-2, 2-4-7-3: a page style and a look style make a report of its own cards over them; templates whose steps overlap make none", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    # styles only: the report's own cards over the styles, in the order picked
    session$setInputs(add = 1, modal_type = "table", modal_id = "T-ZZ-5", modal_desc = "Own title", modal_section = "",
                      modal_tpl_table = c("tflspec_v1/page_small", "tflspec_v1/style_table"))
    session$setInputs(add_ok = 1)
    expect_identical(nrow(add_row(rv$p, "T-ZZ-5")), 1L)
    nm <- unlist(rv$p$spec$outputs[["T-ZZ-5"]]$template$name)
    expect_true(identical(nm, "tflspec_v1/page_small+style_table") ||
                  identical(nm, c("tflspec_v1/page_small", "tflspec_v1/style_table")))
    expect_null(.tpl_of(rv$p, "T-ZZ-5"))
    # a template with its own page and a page style: tflspec's error under
    # the list and when pressed; nothing made
    before <- rv$p$outputs$output_id
    session$setInputs(add = 2, modal_type = "table", modal_id = "T-ZZ-6",
                      modal_tpl_table = c("tflspec_v1/t_summary", "tflspec_v1/page_small"))
    expect_match(add_html(output$modal_tpl_error$html), "both set the page step", fixed = TRUE)
    suppressMessages(session$setInputs(add_ok = 2))
    expect_identical(rv$p$outputs$output_id, before)
    expect_match(add_notes(shown)[length(shown$notes)], "t_summary and page_small", fixed = TRUE)
    expect_identical(shown$notes[[length(shown$notes)]]$type, "error")
  })
})

# ---- Add, from a template: what it refuses ------------------------------------------------

test_that("Add from a template refuses with no template chosen or an ID that exists, and adds nothing; a required argument empty is the builder's (2-4-1)", {
  id <- sample_for_add()
  local_cols_listing()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    # no template chosen
    rv <- session$userData$rv
    before <- rv$p$outputs$output_id
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_id = "T-ZZ-3",
                      modal_desc = "Own title", modal_tpl_table = "")
    session$setInputs(add_ok = 1)
    expect_identical(add_notes(shown), "Fill in the required field: Template.")
    expect_identical(shown$notes[[1L]]$type, "warning")
    expect_identical(rv$p$outputs$output_id, before)
    # a required argument empty: no field of the dialog, the report is added
    # (its arguments are put in the builder, 2-4-1)
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_id = "T-ZZ-4",
                      modal_desc = "Own title", modal_tpl_table = "tflspec_v1/t_hierarchy")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 2)))
    expect_true("T-ZZ-4" %in% rv$p$outputs$output_id)
    expect_identical(add_notes(shown)[length(shown$notes)], "Added T-ZZ-4: it is open in Make a report.")
    # an ID that exists
    rv <- session$userData$rv
    before <- rv$p$outputs$output_id
    session$setInputs(add = 1, modal_type = "listing", modal_how = "template", modal_tpl_listing = "tflspec_v1/l_records",
                      modal_id = "L-16-2-7", modal_desc = "Own title", modal_section = "")
    suppressMessages(session$setInputs(add_ok = 3))
    expect_identical(rv$p$outputs$output_id, before)
    expect_match(add_notes(shown)[length(shown$notes)], "L-16-2-7' is already on the list", fixed = TRUE)
    expect_identical(shown$notes[[length(shown$notes)]]$type, "error")
  })
})

# ---- the dialog ------------------------------------------------------------------------------

test_that("the dialog asks no argument; the builder's head says the required ones empty, to check, each a link to its marked field (2-4-1)", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "table", modal_how = "template",
                      modal_tpl_table = "tflspec_v1/t_summary", modal_id = "")
    # (each kind has its template list; no argument's field)
    dlg <- add_modal(shown)
    for (k in c("table", "listing", "figure")) expect_match(dlg, sprintf('id="modal_tpl_%s"', k), fixed = TRUE)
    expect_false(grepl('id="mtpl_', dlg, fixed = TRUE))
    expect_false(grepl("Required arguments", dlg, fixed = TRUE))
    # (Create is never disabled: an empty ID is refused when pressed)
    session$setInputs(add_ok = 1)
    expect_match(add_notes(shown)[length(shown$notes)], "Fill in the required", fixed = TRUE)
    # an ID and a template: the report is made, open in the builder
    session$setInputs(modal_id = "T-ZZ-5", modal_desc = "Own title")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 2)))
    expect_true("T-ZZ-5" %in% rv$p$outputs$output_id)
    # (opened on the step of its first required value still empty, 2-4-1)
    expect_identical(add_nav(shown, "step"), "data")
    session$setInputs(target = "T-ZZ-5", nav = "make", step = "data", content_nav = "content")
    req <- .tpl_missing_report(rv$p, "T-ZZ-5")
    expect_true(length(req) > 0L)
    head <- add_html(output$tpl_card_head$html)
    expect_match(add_text(head), "to check", fixed = TRUE)
    for (a in req) {
      expect_match(head, sprintf("tpl_tflspec_v1_t_summary__%s", a), fixed = TRUE)
    }
    expect_match(head, "tpl_goto_missing", fixed = TRUE)
    # each one's field marked in its step
    cards <- paste0(add_html(output$tpl_card_data$html), add_html(output$tpl_card$html),
                    add_html(output$tpl_card_ard$html))
    expect_match(cards, "rp-tpl-missing", fixed = TRUE)
    # a link goes to the step its argument is in
    session$setInputs(tpl_goto_missing = list(step = "content", field = "tpl_x"))
    expect_identical(add_nav(shown, "step"), "content")
    # put in the builder: no longer said
    expect_true("by" %in% req)
    tpl_fill(session, output, "T-ZZ-5", list(by = "TRT01A"))
    expect_false("by" %in% .tpl_missing_report(rv$p, "T-ZZ-5"))
  })
})

# ---- a template table: Add, its cards, its panes ------------------------------------------

test_that("Add from a template writes the report with its template, the arguments changed and the section; the panes show it", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_tpl_table = "tflspec_v1/t_summary",
                      modal_id = "T-ZZ-5", modal_desc = " Demography ", modal_section = "Sec A")
    session$setInputs(add_ok = 1)
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, "T-ZZ-5", list(population = "SAF", by = "TRT01A", missing_row = TRUE, continuous = "AGE"))
    row <- add_row(rv$p, "T-ZZ-5")
    expect_identical(row$description, "Demography")
    expect_identical(row$section, "Sec A")
    expect_identical(row$population, "SAF")
    tp <- .tpl_of(rv$p, "T-ZZ-5")
    expect_identical(tp$name, "tflspec_v1/t_summary")
    expect_identical(tp$args$continuous, "AGE")
    expect_identical(tp$args$by, "TRT01A")
    # (the analysis set: its argument of role population, a field as any
    # other, and the report's set written with it -- canon 12-21)
    expect_identical(tp$args$population, "SAF")
    expect_false("missing_row" %in% names(tp$args))
    # (opened on the step of its first required value still empty, 2-4-1)
    expect_identical(add_nav(shown, "step"), "data")
    # the panes of a template table
    session$setInputs(target = "T-ZZ-5", nav = "make", step = "content", content_nav = "content")
    tpl_reopen(session, "T-ZZ-5")
    expect_match(add_html(output$tpl_card_ard$html), 'id="tpl_tflspec_v1_t_summary__missing_row"', fixed = TRUE)
    # the template itself: one card above the steps
    expect_match(add_text(output$tpl_card_head$html), "Write the processing into the report", fixed = TRUE)
    expect_false(grepl("Write the processing into the report", add_text(output$tpl_card$html), fixed = TRUE))
    expect_match(add_text(output$tpl_card_data$html), "Subject-level row", fixed = TRUE)
    expect_match(add_text(output$tpl_card_data$html), "Analysis set (population)", fixed = TRUE)
    expect_false(grepl("Template arguments: page", add_text(output$tpl_card_page$html), fixed = TRUE))
    # its SPEC tab: the step's part, as written and expanded; the whole on a link (#1290)
    sp <- add_html(output$tpl_step_spec$html)
    expect_match(sp, "spec/outputs/T-ZZ-5.yml", fixed = TRUE)
    expect_match(sp, "tflspec_v1/t_summary", fixed = TRUE)
    expect_match(sp, "Expanded (read only)", fixed = TRUE)
    expect_match(sp, "plan_cells", fixed = TRUE)
    expect_match(sp, "tpl_spec_show", fixed = TRUE)
    session$setInputs(step = "data")
    expect_false(grepl("plan_cells", add_html(output$tpl_step_spec$html), fixed = TRUE))
    session$setInputs(step = "content", tpl_spec_show = 1)
    expect_match(add_text(output$tpl_code_expanded$html), "The content's code expanded", fixed = TRUE)
    expect_match(add_text(output$tpl_code_expanded$html), "plan_cells(", fixed = TRUE)
    # (the new table's first preview has made its ARD: the pane shows it, not "Update preview")
    pane <- add_text(output$tpl_ard_pane$html)
    expect_false(grepl("Update preview to see the ARD", pane, fixed = TRUE))
    expect_match(pane, "A run saves it in the study's ARD", fixed = TRUE)
    expect_match(output$tpl_ard_code, "programs/ard/T-ZZ-5.R", fixed = TRUE)
    expect_match(add_text(output$tpl_ard_code_head$html), "programs/ard/T-ZZ-5.R", fixed = TRUE)
    # the analysis set: the data step's field, the template's argument (A2-T,
    # tflspec#984), never `common:`; the report list follows it
    other <- setdiff(stats::na.omit(rv$p$ard$populations$population_id), "SAF")[1L]
    skip_if(is.na(other), "the sample study has one population")
    session$setInputs(tpl_tflspec_v1_t_summary__population = other)
    expect_identical(.tpl_of(rv$p, "T-ZZ-5")$args$population, other)
    expect_null(rv$p$spec$outputs[["T-ZZ-5"]]$common)
    expect_identical(add_row(rv$p, "T-ZZ-5")$population, other)
  })
})

test_that("a template card: an edit is written, a value just replaced is not an edit, a report's own value can be reverted, a header is warned about, and another template asks first", {
  # On a slow machine a write and its say-back are far apart: the 15 s
  # window of .tpl_stale_say() is widened so the test does not depend on it.
  withr::local_options(tflplanner.tpl_stale_window = 3600)
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_tpl_table = "tflspec_v1/t_shift",
                      modal_id = "T-ZZ-6", modal_desc = "Own title", modal_section = "")
    suppressMessages(session$setInputs(add_ok = 1))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, "T-ZZ-6", list(population = "SAF", by = "TRT01A"))
    session$setInputs(target = "T-ZZ-6", nav = "make", step = "content", content_nav = "content")
    invisible(suppressMessages(output$tpl_card$html))
    expect_identical(own_args(rv$p, "T-ZZ-6"), list(by = "TRT01A"))
    # a flag: written when it differs from the template's default (FALSE)
    session$setInputs(tpl_tflspec_v1_t_shift__post_total = TRUE)
    expect_identical(add_args(rv$p, "T-ZZ-6")$post_total, TRUE)
    # (the value the write just replaced, said again by a card drawn before it: not an edit)
    session$setInputs(tpl_tflspec_v1_t_shift__post_total = FALSE)
    expect_identical(add_args(rv$p, "T-ZZ-6")$post_total, TRUE)
    session$setInputs(tpl_revert = "post_total")
    expect_null(add_args(rv$p, "T-ZZ-6")$post_total)
    # a text, written; Revert takes it out
    session$setInputs(tpl_tflspec_v1_t_shift__missing_label = "A1")
    expect_identical(add_args(rv$p, "T-ZZ-6")$missing_label, "A1")
    session$setInputs(tpl_revert = "missing_label")
    expect_identical(own_args(rv$p, "T-ZZ-6"), list(by = "TRT01A"))
    # Revert of an argument the report does not give, an empty field for one it does not give: nothing
    session$setInputs(tpl_revert = "total", tpl_tflspec_v1_t_shift__missing_label = "")
    expect_identical(own_args(rv$p, "T-ZZ-6"), list(by = "TRT01A"))
    # another template: asked first, with what is kept and what is dropped
    session$setInputs(tpl_tflspec_v1_t_shift__baseline_total_label = "A1")
    to <- "tflspec_v1/t_hierarchy"
    stopifnot(!"baseline_total_label" %in% names(.tpl_shown(.tpl_params(to))))
    nm <- length(shown$modals)
    # (the same template again: nothing to ask)
    session$setInputs(tpl_switch = "tflspec_v1/t_shift")
    expect_length(shown$modals, nm)
    session$setInputs(tpl_switch = to)
    dlg <- add_text(add_modal(shown))
    expect_match(dlg, "Change the template to tflspec_v1/t_hierarchy", fixed = TRUE)
    # (the set is no argument kept or dropped: the report's, kept -- review M12)
    expect_match(dlg, "Analysis set SAF: the report's, kept", fixed = TRUE)
    expect_false(grepl("Arguments kept:[^.]*population", dlg))
    expect_match(dlg, "Arguments kept: [^.]*by")
    expect_match(dlg, "Arguments dropped: [^.]*baseline_total_label")
    # (nothing is written before OK)
    expect_identical(.tpl_of(rv$p, "T-ZZ-6")$name, "tflspec_v1/t_shift")
    session$setInputs(tpl_switch_cancel = 1)
    expect_identical(.tpl_of(rv$p, "T-ZZ-6")$name, "tflspec_v1/t_shift")
    suppressWarnings(session$setInputs(tpl_switch_ok = 1))
    expect_identical(.tpl_of(rv$p, "T-ZZ-6")$name, to)
    expect_identical(.tpl_of(rv$p, "T-ZZ-6")$args$population, "SAF")
    expect_identical(.tpl_of(rv$p, "T-ZZ-6")$args$by, "TRT01A")
    expect_identical(.o_population(rv$p$spec$outputs[["T-ZZ-6"]]), "SAF")
    expect_null(add_args(rv$p, "T-ZZ-6")$baseline_total_label)
  })
})

# ---- a template report writes no `extends` (tflspec: the template's own) -----------------------

test_that("a template report made in the dialog writes no extends", {
  id <- sample_for_add()
  local_cols_listing()
  watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "listing", modal_how = "template", modal_tpl_listing = "tflspec_v1/l_records",
                      modal_id = "L-ZZ-8", modal_desc = "Own title", modal_section = "")
    session$setInputs(add_ok = 1)
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, "L-ZZ-8", list(from = "ADAE", columns = "USUBJID | Subject"))
    expect_identical(.tpl_of(rv$p, "L-ZZ-8")$name, "tflspec_v1/l_records")
    expect_null(rv$p$spec$outputs[["L-ZZ-8"]]$extends)
    txt <- paste(rv$p$spec$text[["spec/outputs/L-ZZ-8.yml"]], collapse = "
")
    expect_false(grepl("extends", txt, fixed = TRUE))
  })
})

# ---- a template listing: its data, its conversion to code --------------------------------------

test_that("a template listing: its preview, then its processing written into the report asks first", {
  id <- sample_for_add()
  local_cols_listing()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "listing", modal_how = "template", modal_tpl_listing = "tflspec_v1/l_records",
                      modal_id = "L-ZZ-7", modal_desc = "Own title", modal_section = "")
    session$setInputs(add_ok = 1)
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, "L-ZZ-7", list(from = "ADAE", columns = "USUBJID | Subject"))
    expect_identical(.tpl_of(rv$p, "L-ZZ-7")$name, "tflspec_v1/l_records")
    session$setInputs(target = "L-ZZ-7", nav = "make", step = "content", content_nav = "content",
                      lf_right = "code")
    # the preview button of the listing: it refreshes, the tab shown stays (#1234)
    session$setInputs(lf_preview_tpl = 1)
    expect_true(is.na(add_nav(shown, "lf_right")))
    # Go to the card, then its processing written into the report
    session$setInputs(nav = "make")
    session$setInputs(tpl_goto_card = 1)
    expect_identical(add_nav(shown, "step"), "content")
    session$setInputs(tpl_to_code = 1)
    expect_match(add_text(add_modal(shown)), "Write the processing of L-ZZ-7 into the report? ", fixed = TRUE)
    expect_match(add_text(add_modal(shown)), "This cannot be undone", fixed = TRUE)
    expect_false(is.null(.tpl_of(rv$p, "L-ZZ-7")))
    session$setInputs(tpl_to_code_ok = 1)
    expect_null(.tpl_of(rv$p, "L-ZZ-7"))
    expect_identical(add_notes(shown)[length(shown$notes)],
                     "The processing of L-ZZ-7 is written in the report now: its items are on the usual cards (save to keep it).")
  })
})

test_that("OK pressed twice adds and copies once; a refused OK leaves a code report's steps", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    # (what the page is told: the mode of the report shown)
    sent <- character()
    unlockBinding("sendCustomMessage", session)
    session$sendCustomMessage <- function(type, message) sent <<- c(sent, type)
    # refused (no ID): the steps of the report shown are sent again
    session$setInputs(add = 1, modal_type = "table", modal_id = "", modal_desc = "Own title", modal_section = "")
    sent <- character()
    session$setInputs(add_ok = 1)
    expect_true("rp-tpl-mode" %in% sent)
    session$setInputs(modal_type = "listing", modal_tpl_listing = "tflspec_v1/page_standard", modal_id = "L-ZZ-9")
    session$setInputs(add_ok = 2)
    n <- length(shown$notes)
    before <- rv$p$outputs$output_id
    session$setInputs(add_ok = 3)
    expect_identical(rv$p$outputs$output_id, before)
    expect_identical(length(shown$notes), n)
    session$setInputs(copy = 1, modal_id = "ZZ-COPY")
    session$setInputs(copy_ok = 1)
    expect_true("ZZ-COPY" %in% rv$p$outputs$output_id)
    n <- length(shown$notes)
    session$setInputs(copy_ok = 2)
    expect_identical(length(shown$notes), n)
  })
})

test_that("Add: the ID is taken as typed (no letter put before it); an ID the list has is refused, naming it, whatever its case or kind (2-3-1)", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    # a plain ID, a figure: the ID stays as typed, spaces around cut
    session$setInputs(add = 1, modal_type = "figure", modal_how = "template", modal_tpl_figure = "tflspec_v1/f_trend", modal_id = " 14.2.9 ", modal_desc = "A figure", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    expect_true("14.2.9" %in% rv$p$outputs$output_id)
    expect_false(any(c("F-14.2.9", "T-14.2.9") %in% rv$p$outputs$output_id))
    expect_identical(report_info(rv$p, "14.2.9")$type, "figure")
    # the same ID as a table: refused, the report named with its kind
    n <- nrow(rv$p$outputs)
    session$setInputs(add = 2, modal_type = "table", modal_how = "template", modal_tpl_table = "tflspec_v1/t_summary", modal_id = "14.2.9", modal_desc = "A table", modal_section = "")
    session$setInputs(add_ok = 2)
    expect_identical(nrow(rv$p$outputs), n)
    expect_match(add_notes(shown)[length(shown$notes)], "'14.2.9' is already on the list (Figure)", fixed = TRUE)
    # the same ID in other letters (one file on Windows): refused too
    session$setInputs(add = 3, modal_type = "table", modal_how = "template", modal_tpl_table = "tflspec_v1/t_summary", modal_id = "T-14-1-1", modal_desc = "A table", modal_section = "")
    session$setInputs(add_ok = 3)
    expect_identical(nrow(rv$p$outputs), n)
    expect_match(add_notes(shown)[length(shown$notes)], "'T-14-1-1' is already on the list", fixed = TRUE)
    session$setInputs(add = 4, modal_type = "table", modal_how = "template", modal_tpl_table = "tflspec_v1/t_summary", modal_id = "t-14-1-1", modal_desc = "A table", modal_section = "")
    session$setInputs(add_ok = 4)
    expect_identical(nrow(rv$p$outputs), n)
    expect_match(add_notes(shown)[length(shown$notes)], "'t-14-1-1' is already on the list as 'T-14-1-1'", fixed = TRUE)
  })
})
