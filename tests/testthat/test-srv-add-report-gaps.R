# The branches of R/srv_add_report.R the other tests leave out: the Add
# dialog's two ways (code and template) with what they refuse, the template
# report's cards (edit, revert, switch, data, convert to code) and its panes
# -- driven through shiny::testServer() on the whole app, as the other server
# tests do.

skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

# what the server showed and where it went, instead of the screen: the notes,
# the dialogs (as text) and the tabs chosen
watch_add <- function(env = parent.frame()) {
  shown <- new.env()
  shown$notes <- list()
  shown$modals <- list()
  shown$removed <- 0L
  shown$navs <- list()
  local_mocked_bindings(
    showNotification = function(ui, ..., type = "default") {
      shown$notes[[length(shown$notes) + 1L]] <- list(text = paste(as.character(ui), collapse = " "),
                                                      type = type)
      invisible("id")
    },
    showModal = function(ui, session = NULL) {
      shown$modals[[length(shown$modals) + 1L]] <- as.character(ui)
      invisible()
    },
    removeModal = function(session = NULL) {
      shown$removed <- shown$removed + 1L
      invisible()
    },
    .package = "shiny", .env = env)
  local_mocked_bindings(
    nav_select = function(id, selected = NULL, ...) {
      shown$navs[[length(shown$navs) + 1L]] <- c(id = id, selected = selected)
      invisible()
    },
    .package = "bslib", .env = env)
  # (a dialog's required-field message: said inside the dialog, #1203 G8)
  local_mocked_bindings(
    .dlg_say = function(session, mark = character(), all = mark, msg = NULL) {
      if (!is.null(msg)) shown$notes[[length(shown$notes) + 1L]] <- list(text = msg, type = "warning")
      invisible()
    },
    .env = env)
  shown
}

add_notes <- function(shown) vapply(shown$notes, function(n) n$text, "")
add_modal <- function(shown) shown$modals[[length(shown$modals)]]
add_nav <- function(shown, id) {
  v <- vapply(shown$navs, function(x) if (identical(x[["id"]], id)) x[["selected"]] else NA_character_, "")
  v <- v[!is.na(v)]
  if (length(v)) v[length(v)] else NA_character_
}
# an output's HTML as one string (NULL: ""), and as its text
add_html <- function(x) paste(as.character(x), collapse = "")
add_text <- function(x) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", add_html(x)))
add_row <- function(p, id) p$outputs[p$outputs$output_id == id, , drop = FALSE]
add_args <- function(p, id) .tpl_of(p, id)$args
# the arguments but the datasets the dialog writes and the set (the report's)
own_args <- function(p, id) {
  a <- add_args(p, id)
  a[setdiff(names(a), c("from", "subject_from", "population"))]
}

# the sample study (not run), its ID
sample_for_add <- function(id = "ADDG") {
  home <- local_home(parent.frame())
  s <- suppressMessages(create_sample_study(run = FALSE, home = home, study_id = id))
  # (the study's copy of the whole series, as create_study() makes one: the
  # add dialog lists the study's copies only)
  invisible(tfl_copy_templates(s$path, series = test_series))
  id
}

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
    session$setInputs(modal_type = "listing", modal_tpl_listing = "tflspec_v1/page_standard", modal_id = "ZZ-1",
                      modal_desc = "  Zebra listing ", modal_section = " Zebras ")
    session$setInputs(add_ok = 1)
    row <- add_row(rv$p, "L-ZZ-1")
    expect_identical(nrow(row), 1L)
    expect_identical(row$description, "Zebra listing")
    expect_identical(row$section, "Zebras")
    expect_identical(add_nav(shown, "nav"), "make")
    expect_identical(add_nav(shown, "step"), "content")
    expect_gte(shown$removed, 1L)
    # a blank description and section
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "figure", modal_tpl_figure = c("tflspec_v1/page_standard", "tflspec_v1/style_figure"), modal_id = "ZZ-2",
                      modal_desc = "   ", modal_section = "")
    session$setInputs(add_ok = 2)
    row <- add_row(rv$p, "F-ZZ-2")
    expect_identical(nrow(row), 1L)
    expect_true(is.na(row$description))
    expect_true(is.na(row$section))
    expect_identical(report_info(rv$p, "F-ZZ-2")$type, "figure")
    # an ID that exists
    rv <- session$userData$rv
    before <- rv$p$outputs$output_id
    session$setInputs(add = 1, modal_type = "listing", modal_tpl_listing = "tflspec_v1/page_standard", modal_id = "L-16-2-7",
                      modal_desc = "")
    suppressMessages(session$setInputs(add_ok = 3))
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
    session$setInputs(add = 1, modal_type = "table", modal_id = "ZZ-5", modal_desc = "", modal_section = "",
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
    session$setInputs(add = 2, modal_type = "table", modal_id = "ZZ-6",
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
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_id = "ZZ-3",
                      modal_desc = "", modal_tpl_table = "")
    session$setInputs(add_ok = 1)
    expect_identical(add_notes(shown), "Fill in the required field: Template.")
    expect_identical(shown$notes[[1L]]$type, "warning")
    expect_identical(rv$p$outputs$output_id, before)
    # a required argument empty: no field of the dialog, the report is added
    # (its arguments are put in the builder, 2-4-1)
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_id = "ZZ-4",
                      modal_desc = "", modal_tpl_table = "tflspec_v1/t_hierarchy")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 2)))
    expect_true("T-ZZ-4" %in% rv$p$outputs$output_id)
    expect_identical(add_notes(shown)[length(shown$notes)], "Added T-ZZ-4: it is open in Make a report.")
    # an ID that exists
    rv <- session$userData$rv
    before <- rv$p$outputs$output_id
    session$setInputs(add = 1, modal_type = "listing", modal_how = "template", modal_tpl_listing = "tflspec_v1/l_records",
                      modal_id = "L-16-2-7", modal_desc = "", modal_section = "")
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
    session$setInputs(modal_id = "ZZ-5", modal_desc = "")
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
                      modal_id = "ZZ-5", modal_desc = " Demography ", modal_section = "Sec A")
    session$setInputs(add_ok = 1)
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, .id_with_prefix("ZZ-5", "table"), list(population = "SAF", by = "TRT01A", missing_row = TRUE, continuous = "AGE"))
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
    expect_match(add_text(output$tpl_card_head$html), "Convert to code", fixed = TRUE)
    expect_false(grepl("Convert to code", add_text(output$tpl_card$html), fixed = TRUE))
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
                      modal_id = "ZZ-6", modal_desc = "", modal_section = "")
    suppressMessages(session$setInputs(add_ok = 1))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, .id_with_prefix("ZZ-6", "table"), list(population = "SAF", by = "TRT01A"))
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
    session$setInputs(tpl_revert = "total", tpl_tflspec_v1_t_shift__post_header = "")
    expect_identical(own_args(rv$p, "T-ZZ-6"), list(by = "TRT01A"))
    # a header text with no {col}, or with braces that do not match: kept, and warned about
    n0 <- length(shown$notes)
    session$setInputs(tpl_tflspec_v1_t_shift__post_header = "no col here")
    expect_identical(add_args(rv$p, "T-ZZ-6")$post_header, "no col here")
    expect_identical(add_notes(shown)[-seq_len(n0)],
                     "The header has no {col}: each category's column gets the same text.")
    expect_identical(shown$notes[[length(shown$notes)]]$type, "warning")
    session$setInputs(tpl_tflspec_v1_t_shift__post_header = "{col (x")
    expect_identical(add_args(rv$p, "T-ZZ-6")$post_header, "{col (x")
    expect_identical(add_notes(shown)[length(shown$notes)],
                     "The header's braces don't match: it prints as typed.")
    # another template: asked first, with what is kept and what is dropped
    session$setInputs(tpl_tflspec_v1_t_shift__post_header = "{col}", tpl_tflspec_v1_t_shift__missing_label = "A1")
    to <- "tflspec_v1/t_hierarchy"
    stopifnot(!"missing_label" %in% names(.tpl_shown(.tpl_params(to))))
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
    expect_match(dlg, "Arguments dropped: [^.]*missing_label")
    # (nothing is written before OK)
    expect_identical(.tpl_of(rv$p, "T-ZZ-6")$name, "tflspec_v1/t_shift")
    session$setInputs(tpl_switch_cancel = 1)
    expect_identical(.tpl_of(rv$p, "T-ZZ-6")$name, "tflspec_v1/t_shift")
    suppressWarnings(session$setInputs(tpl_switch_ok = 1))
    expect_identical(.tpl_of(rv$p, "T-ZZ-6")$name, to)
    expect_identical(.tpl_of(rv$p, "T-ZZ-6")$args$population, "SAF")
    expect_identical(.tpl_of(rv$p, "T-ZZ-6")$args$by, "TRT01A")
    expect_identical(.o_population(rv$p$spec$outputs[["T-ZZ-6"]]), "SAF")
    expect_null(add_args(rv$p, "T-ZZ-6")$missing_label)
  })
})

# ---- a template report writes no `extends` (tflspec: the template's own) -----------------------

test_that("a template report made in the dialog writes no extends", {
  skip_if_not("tfl_output_extends" %in% getNamespaceExports("tflspec"), "tflspec's extends per step (#778)")
  id <- sample_for_add()
  local_cols_listing()
  watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "listing", modal_how = "template", modal_tpl_listing = "tflspec_v1/l_records",
                      modal_id = "ZZ-8", modal_desc = "", modal_section = "")
    session$setInputs(add_ok = 1)
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, .id_with_prefix("ZZ-8", "listing"), list(from = "ADAE", columns = "USUBJID | Subject"))
    expect_identical(.tpl_of(rv$p, "L-ZZ-8")$name, "tflspec_v1/l_records")
    expect_null(rv$p$spec$outputs[["L-ZZ-8"]]$extends)
    txt <- paste(rv$p$spec$text[["spec/outputs/L-ZZ-8.yml"]], collapse = "
")
    expect_false(grepl("extends", txt, fixed = TRUE))
  })
})

# ---- a template listing: its data, its conversion to code --------------------------------------

test_that("a template listing: its preview, then Convert to code asks first", {
  id <- sample_for_add()
  local_cols_listing()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "listing", modal_how = "template", modal_tpl_listing = "tflspec_v1/l_records",
                      modal_id = "ZZ-7", modal_desc = "", modal_section = "")
    session$setInputs(add_ok = 1)
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, .id_with_prefix("ZZ-7", "listing"), list(from = "ADAE", columns = "USUBJID | Subject"))
    expect_identical(.tpl_of(rv$p, "L-ZZ-7")$name, "tflspec_v1/l_records")
    session$setInputs(target = "L-ZZ-7", nav = "make", step = "content", content_nav = "content",
                      lf_right = "code")
    # the preview button of the listing: it refreshes, the tab shown stays (#1234)
    session$setInputs(lf_preview_tpl = 1)
    expect_true(is.na(add_nav(shown, "lf_right")))
    # Go to the card, then Convert to code
    session$setInputs(nav = "make")
    session$setInputs(tpl_goto_card = 1)
    expect_identical(add_nav(shown, "step"), "content")
    session$setInputs(tpl_to_code = 1)
    expect_match(add_text(add_modal(shown)), "Convert L-ZZ-7 to code? ", fixed = TRUE)
    expect_match(add_text(add_modal(shown)), "This cannot be undone", fixed = TRUE)
    expect_false(is.null(.tpl_of(rv$p, "L-ZZ-7")))
    session$setInputs(tpl_to_code_ok = 1)
    expect_null(.tpl_of(rv$p, "L-ZZ-7"))
    expect_identical(add_notes(shown)[length(shown$notes)],
                     "L-ZZ-7 is a code report now: its items are on the usual cards (save to keep it).")
  })
})

# ---- a template figure ------------------------------------------------------------------------

test_that("a template figure's preview draws the picture, says when the definition has changed, and waits for a required argument", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "figure", modal_how = "template", modal_tpl_figure = "tflspec_v1/f_km",
                      modal_id = "ZZ-8", modal_desc = "", modal_section = "")
    suppressWarnings(session$setInputs(add_ok = 1))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, .id_with_prefix("ZZ-8", "figure"), list(by = "TRT01A", param = "TTSKIN", population = "SAF"))
    expect_identical(.tpl_of(rv$p, "F-ZZ-8")$name, "tflspec_v1/f_km")
    session$setInputs(target = "F-ZZ-8", nav = "make", step = "content", content_nav = "content",
                      fig_right = "code")
    expect_match(add_html(output$tpl_fig_out$html), "Update preview draws the figure", fixed = TRUE)
    # (the code tab is what is looked at: the result tab is not put in front)
    suppressWarnings(session$setInputs(tpl_fig_preview = 1))
    expect_match(add_html(output$tpl_fig_out$html), "data:image/png;base64,", fixed = TRUE)
    expect_false(grepl("Changed: preview again", add_html(output$tpl_fig_out$html), fixed = TRUE))
    expect_true(is.na(add_nav(shown, "fig_right")))
    # a definition changed since: said above the picture
    session$setInputs(tpl_tflspec_v1_f_km__conf_level = 0.9)
    expect_match(add_html(output$tpl_fig_out$html), "Changed: preview again", fixed = TRUE)
    # a required argument emptied: the preview waits for it; the tab shown stays (#1234)
    suppressWarnings(session$setInputs(fig_right = "code", tpl_tflspec_v1_f_km__by = ""))
    expect_null(add_args(rv$p, "F-ZZ-8")$by)
    suppressWarnings(session$setInputs(tpl_fig_preview = 2))
    expect_match(add_text(output$tpl_fig_out$html), "Required arguments are empty (the preview waits for them): by (", fixed = TRUE)
    expect_true(is.na(add_nav(shown, "fig_right")))
  })
})

test_that("a template figure with a set: its preview and its expanded code are the set's subjects; a set tflspec cannot make them for is the pane's message, no R error (canon 11-15)", {
  skip_if_not("study" %in% names(formals(tflspec::tfl_content_run)),
              "this tflspec's tfl_content_run() takes no study (tflspec A2-2)")
  id <- sample_for_add("FSJ")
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
                      modal_id = "SJ-1", modal_desc = "", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, .id_with_prefix("SJ-1", "figure"), list(param = "TTSKIN", population = "SAF", by = "TRT01A"))
    rid <- "F-SJ-1"
    expect_identical(.o_population(rv$p$spec$outputs[[rid]]), "SAF")
    # (the result tabs as the browser has them: Report result selected)
    session$setInputs(target = rid, nav = "make", step = "content", content_nav = "content",
                      fig_right = "result")
    # the preview: tflspec is given the study the program writer has, so the
    # figure is drawn from the set's subjects (its code makes them first)
    suppressWarnings(suppressMessages(session$setInputs(tpl_fig_preview = 1)))
    expect_match(add_html(output$tpl_fig_out$html), "data:image/png;base64,", fixed = TRUE)
    expect_s3_class(seen$study, "tfl_study_spec")
    expect_identical(seen$study$dir, rv$p$spec$study$dir)
    code <- tflspec::tfl_content_code(seen$output, study = seen$study)
    expect_false(any(grepl("^stop\\(", code)))
    # a set tflspec cannot make the subjects of: said in the pane, no picture
    # and no R error
    seen$refuse <- TRUE
    suppressWarnings(suppressMessages(session$setInputs(tpl_fig_preview = 2)))
    pane <- add_text(output$tpl_fig_out$html)
    expect_match(pane, "The figure could not be drawn:", fixed = TRUE)
    expect_match(pane, "the figure would draw every subject", fixed = TRUE)
    expect_false(grepl("data:image/png;base64,", add_html(output$tpl_fig_out$html), fixed = TRUE))
  })
})

test_that("a template figure with no group (it has no default, PRINCIPLES 1.14): its preview waits for it, its code pane says why, no R error", {
  # (emptied right after it is put in: no stale window, .tpl_stale_say())
  old_win <- options(tflplanner.tpl_stale_window = 0)
  on.exit(options(old_win), add = TRUE)
  id <- sample_for_add("FNG")
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    # (made without one: the builder says it, 2-4-1)
    session$setInputs(add = 1, modal_type = "figure", modal_how = "template", modal_tpl_figure = "tflspec_v1/f_trend",
                      modal_id = "NG-1", modal_desc = "", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    tpl_fill(session, output, "F-NG-1", list(from = "ADVS", param = "SYSBP", value = "AVAL", population = "SAF"))
    expect_true("by" %in% .tpl_missing_report(rv$p, "F-NG-1"))
    expect_match(add_text(output$tpl_card_head$html), "to check", fixed = TRUE)
    tpl_fill(session, output, "F-NG-1", list(by = "TRT01A"))
    rid <- "F-NG-1"
    expect_identical(as.character(unlist(add_args(rv$p, rid)$by)), "TRT01A")
    # emptied on its card: the preview waits, saying which (the result tabs
    # as the browser has them: Report result selected)
    session$setInputs(target = rid, nav = "make", step = "content", content_nav = "content",
                      fig_right = "result")
    suppressWarnings(session$setInputs(tpl_tflspec_v1_f_trend__by = ""))
    expect_null(add_args(rv$p, rid)$by)
    suppressWarnings(session$setInputs(tpl_fig_preview = 1))
    expect_match(add_text(output$tpl_fig_out$html), "Required arguments are empty (the preview waits for them): by (", fixed = TRUE)
    # (Report code: tflspec's message, not an R error)
    expect_match(add_text(output$tpl_code_expanded_fig$html), "by", fixed = TRUE)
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
                      modal_id = "ZD-1", modal_desc = "", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    expect_false(any(c("continuous", "categorical") %in% own("T-ZD-1")))
    # (full: the samples of the arguments with no default, in the fields)
    suppressMessages(setup_tflplanner(report_params = "full"))
    session$setInputs(add = 2, modal_type = "table", modal_how = "template", modal_tpl_table = nm,
                      modal_id = "ZD-2", modal_desc = "", modal_section = "")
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
                      modal_id = "ZD-3")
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
                      modal_id = "ZZ-7", modal_desc = "", modal_section = "")
    suppressMessages(session$setInputs(add_ok = 1))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, .id_with_prefix("ZZ-7", "table"), list(population = "SAF", by = "TRT01A"))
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
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_tpl_table = "tflspec_v1/t_summary",
                      modal_id = "ZZ-8", modal_desc = "", modal_section = "")
    # (the dialog's population field: the analysis set's tip, not tflspec's note)
    dlg <- add_html(add_modal(shown))
    expect_false(grepl("not a template parameter", dlg, fixed = TRUE))
    suppressMessages(session$setInputs(add_ok = 1))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, .id_with_prefix("ZZ-8", "table"), list(population = "SAF", by = "TRT01A", categorical = "EOSSTT"))
    session$setInputs(target = "T-ZZ-8", nav = "make", step = "data", content_nav = "content")
    expect_false(grepl("not a template parameter", add_html(output$tpl_card_data$html), fixed = TRUE))
    session$setInputs(tpl_tflspec_v1_t_summary__population = "")
    expect_identical(.tpl_missing_report(rv$p, "T-ZZ-8"), "population")
    n0 <- length(shown$notes)
    suppressWarnings(session$setInputs(tpl_preview = 1))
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
  id <- sample_for_add("TCOPY")
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    dir <- rv$study$path
    nm <- "tflspec_v1/t_summary"
    # (the study's copy is made with the study, or by the series screen: here
    # by hand, nothing on adding the report)
    invisible(tfl_copy_templates(dir, nm))
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_id = "TC-1",
                      modal_desc = "", modal_tpl_table = nm)
    session$setInputs(add_ok = 1)
    expect_true("T-TC-1" %in% rv$p$outputs$output_id)
    expect_false(any(grepl("Copied the template", add_notes(shown), fixed = TRUE)))
    # a series template the study has no copy of: not added, said
    unlink(.tpl_copy_file(dir, nm))
    n <- length(shown$notes)
    session$setInputs(add = 2, modal_type = "table", modal_how = "template", modal_id = "TC-2",
                      modal_desc = "", modal_tpl_table = nm)
    session$setInputs(add_ok = 2)
    expect_false("T-TC-2" %in% rv$p$outputs$output_id)
    new <- add_notes(shown)[seq_len(length(shown$notes) - n) + n]
    expect_true(any(grepl("has no copy of the template tflspec_v1/t_summary", new, fixed = TRUE)))
    expect_false(file.exists(.tpl_copy_file(dir, nm)))
  })
})

test_that("Create for a figure template with a shown `population`: the set on the report's data, not in common: (canon 11-15)", {
  id <- sample_for_add("FGP")
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "figure", modal_how = "template", modal_tpl_figure = "tflspec_v1/f_trend",
                      modal_id = "FP-1", modal_desc = "", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, .id_with_prefix("FP-1", "figure"), list(from = "ADVS", param = "SYSBP", value = "AVAL", population = "SAF", by = "TRT01A"))
    o <- rv$p$spec$outputs[["F-FP-1"]]
    expect_false(is.null(o))
    expect_identical(.o_population(o), "SAF")
    expect_null(o$common$population)
    expect_identical(.o_population(o), "SAF")
    txt <- paste(rv$p$spec$text[["spec/outputs/F-FP-1.yml"]], collapse = "\n")
    expect_false(grepl("common:", txt, fixed = TRUE))
    expect_false(grepl("join", txt, fixed = TRUE))
    toc <- Filter(function(e) identical(e$id, "F-FP-1"), rv$p$spec$study$toc$outputs)
    expect_identical(toc[[1L]]$population, "SAF")
    # (a table's set: its template's argument, never `common:` -- A2-T;
    # the toc line says it)
    session$setInputs(add = 2, modal_type = "table", modal_how = "template", modal_tpl_table = "tflspec_v1/t_summary",
                      modal_id = "FP-2", modal_desc = "", modal_section = "")
    suppressMessages(session$setInputs(add_ok = 2))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, .id_with_prefix("FP-2", "table"), list(population = "SAF", by = "TRT01A", continuous = "AGE"))
    o2 <- rv$p$spec$outputs[["T-FP-2"]]
    expect_null(o2$common$population)
    expect_identical(tflspec::tfl_report_set(o2, rv$p$spec$study), "SAF")
    toc2 <- Filter(function(e) identical(e$id, "T-FP-2"), rv$p$spec$study$toc$outputs)
    expect_identical(toc2[[1L]]$population, "SAF")
  })
})

test_that("a switch from f_km to f_forest_hr: the report's set stays on its data and is f_forest_hr's `population` argument too, its card has it (review M12)", {
  id <- sample_for_add("KMF")
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "figure", modal_how = "template", modal_tpl_figure = "tflspec_v1/f_km",
                      modal_id = "KF-1", modal_desc = "", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, .id_with_prefix("KF-1", "figure"), list(param = "TTSKIN", population = "SAF", by = "TRT01A"))
    rid <- "F-KF-1"
    expect_identical(.o_population(rv$p$spec$outputs[[rid]]), "SAF")
    # (f_km shows its set as an argument, as f_forest_hr does)
    expect_identical(.tpl_of(rv$p, rid)$args$population, "SAF")
    session$setInputs(target = rid, nav = "make", step = "content", content_nav = "content")
    session$setInputs(tpl_switch = "tflspec_v1/f_forest_hr")
    dlg <- add_text(add_modal(shown))
    expect_match(dlg, "Analysis set SAF: the report's, kept", fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(tpl_switch_ok = 1)))
    expect_identical(.tpl_of(rv$p, rid)$name, "tflspec_v1/f_forest_hr")
    o <- rv$p$spec$outputs[[rid]]
    expect_identical(.o_population(o), "SAF")
    expect_null(o$common$population)
    expect_identical(.tpl_of(rv$p, rid)$args$population, "SAF")
    toc <- Filter(function(e) identical(e$id, rid), rv$p$spec$study$toc$outputs)
    expect_identical(toc[[1L]]$population, "SAF")
  })
})

test_that("a card's `population` argument write of a figure template: the report's data, the toc line and the report list all say the new set", {
  id <- sample_for_add("FGW")
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    other <- setdiff(as.character(stats::na.omit(rv$p$ard$populations$population_id)), "SAF")[1L]
    skip_if(is.na(other), "the sample study has one population")
    session$setInputs(add = 1, modal_type = "figure", modal_how = "template", modal_tpl_figure = "tflspec_v1/f_trend",
                      modal_id = "FW-1", modal_desc = "", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, .id_with_prefix("FW-1", "figure"), list(from = "ADVS", param = "SYSBP", value = "AVAL", population = "SAF", by = "TRT01A"))
    toc_pop <- function() {
      Filter(function(e) identical(e$id, "F-FW-1"), rv$p$spec$study$toc$outputs)[[1L]]$population
    }
    expect_identical(toc_pop(), "SAF")
    # (the argument changed in its card: tpl_write() is reached with no `population =`, the
    # set moves on the report's data, and the toc line follows it, not stays at the old set)
    session$setInputs(target = "F-FW-1", nav = "make", step = "data")
    session$flushReact()
    suppressWarnings(suppressMessages(do.call(session$setInputs,
      stats::setNames(list(other), paste0("tpl_tflspec_v1_f_trend__", "population")))))
    o <- rv$p$spec$outputs[["F-FW-1"]]
    expect_identical(.o_population(o), other)
    expect_null(o$common$population)
    expect_identical(.o_population(o), other)
    expect_identical(toc_pop(), other)
    expect_identical(add_row(rv$p, "F-FW-1")$population, other)
  })
})

test_that("the code dialog's set control has its (?), the flags note behind it (#868)", {
  id <- sample_for_add("KMP")
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    # (the code dialog's control has its (?) too)
    session$setInputs(add = 1, modal_type = "figure", modal_tpl_figure = c("tflspec_v1/page_standard", "tflspec_v1/style_figure"))
    session$flushReact()
    code <- add_html(add_modal(shown))
    at <- regexpr('for="modal_pop"', code, fixed = TRUE)
    if (at > 0L) expect_match(substr(code, at, at + 600L), "rp-tip", fixed = TRUE)
  })
})

test_that("the dialog's argument of role population is an argument as any other: the setter writes the report's set from it (canon 12-21, review H5)", {
  # (tflspec_v1/f_forest_hr: its `population` of role population, optional)
  v1 <- "tflspec_v1/f_forest_hr"
  skip_if_not(v1 %in% .tpl_list("figure")$name)
  p1 <- .tpl_params(v1)
  expect_identical(.tpl_role_arg(p1), "population")
  expect_false(isTRUE(p1$population$required))
  c1 <- .tpl_dialog_args(p1, list(population = "SAF", param = "PFS", by = "TRT01A", ref = "Control"))
  expect_null(attr(c1, "missing"))
  expect_null(attr(c1, "population"))
  expect_identical(c1$population, "SAF")
  d1 <- .tpl_dialog_args(p1, list(population = "", param = "PFS", by = "TRT01A", ref = "Control"))
  expect_null(attr(d1, "missing"))
  expect_null(d1$population)
})

test_that("tflspec_v1's forest_hr, km_simple and f_km added, its set put in the builder: the set on the report's data, and its `population` argument where the template declares one; the report resolves on that set (review H4)", {
  skip_on_cran()
  id <- sample_for_add("H4V")
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    want <- c(`H4-1` = "tflspec_v1/f_forest_hr", `H4-2` = "tflspec_v1/f_km_fn", `H4-3` = "tflspec_v1/f_km")
    want <- want[want %in% .tpl_list("figure")$name]
    skip_if(!length(want), "this tflspec has no tflspec_v1 figure template")
    for (i in seq_along(want)) {
      nm <- want[[i]]
      ins <- list(add = i, modal_type = "figure", modal_how = "template", modal_tpl_figure = nm,
                  modal_id = names(want)[i], modal_desc = "", modal_section = "")
      do.call(session$setInputs, ins)
      suppressWarnings(suppressMessages(session$setInputs(add_ok = i)))
      rid <- paste0("F-", names(want)[i])
      # (its arguments put in the builder, 2-4-1)
      tpl_fill(session, output, rid, c(list(by = "TRT01A"),
                                       if (!is.null(.tpl_params(nm)$param)) list(param = "TTSKIN"),
                                       list(population = "SAF")))
      o <- rv$p$spec$outputs[[rid]]
      expect_false(is.null(o), info = nm)
      # (the report's set: the data's `population:`, no common:, no join step)
      expect_identical(.o_population(o), "SAF", info = nm)
      expect_null(o$common$population, info = nm)
      txt <- paste(rv$p$spec$text[[sprintf("spec/outputs/%s.yml", rid)]], collapse = "\n")
      expect_false(grepl("common:", txt, fixed = TRUE), info = nm)
      expect_false(grepl("join", txt, fixed = TRUE), info = nm)
      # (the template's `population` argument, the same set, where it declares one)
      if (!is.null(.tpl_role_arg(.tpl_params(nm)))) {
        expect_identical(.tpl_of(rv$p, rid)$args$population, "SAF", info = nm)
      } else {
        expect_null(.tpl_of(rv$p, rid)$args$population, info = nm)
      }
      toc <- Filter(function(e) identical(e$id, rid), rv$p$spec$study$toc$outputs)
      expect_identical(toc[[1L]]$population, "SAF", info = nm)
      expect_identical(add_row(rv$p, rid)$population, "SAF", info = nm)
    }
    # the resolve is tflspec's: a tflspec whose tflspec_v1 figures declare
    # `population` (A2-2) builds them on the report's set
    skip_if_not(all(vapply(want, function(nm) !is.null(.tpl_params(nm)$population), NA)),
                "this tflspec's tflspec_v1 figures declare no `population` (tflspec A2-2): the resolve is not checked")
    pops_in <- function(x) {
      if (!is.list(x)) return(character())
      own <- if (!is.null(names(x)) && is.character(x[["population"]])) x[["population"]] else character()
      c(own, unlist(lapply(unname(x), pops_in)))
    }
    sp <- .code_spec(rv$p)
    for (i in seq_along(want)) {
      rid <- paste0("F-", names(want)[i])
      r <- tflspec::tfl_resolve_output(sp$outputs[[rid]], sp$study)
      got <- unique(pops_in(r))
      expect_true("SAF" %in% got, info = want[[i]])
      expect_identical(setdiff(got, "SAF"), character(), info = want[[i]])
    }
  })
})

test_that("f_forest_hr made in the dialog, then its set changed in step 1: its data's set and its `population` argument agree after each (review H5)", {
  id <- sample_for_add("H5D")
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    other <- setdiff(as.character(stats::na.omit(rv$p$ard$populations$population_id)), "SAF")[1L]
    skip_if(is.na(other), "the sample study has one population")
    rid <- "F-H5-1"
    agree <- function(want) {
      o <- rv$p$spec$outputs[[rid]]
      expect_false(is.null(o))
      expect_identical(.o_population(o), want)
      expect_null(o$common$population)
      expect_identical(.tpl_of(rv$p, rid)$args$population, want)
      expect_identical(add_row(rv$p, rid)$population, want)
      toc <- Filter(function(e) identical(e$id, rid), rv$p$spec$study$toc$outputs)
      expect_identical(toc[[1L]]$population, want)
    }
    # the dialog's set control: the set on the report's data, and the argument
    session$setInputs(add = 1, modal_type = "figure", modal_how = "template", modal_tpl_figure = "tflspec_v1/f_forest_hr",
                      modal_id = "H5-1", modal_desc = "", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, rid, list(param = "TTSKIN", population = "SAF", by = "TRT01A", ref = "Control"))
    agree("SAF")
    # the population control (set_report_population()): both move
    session$setInputs(target = rid, nav = "make", step = "content", content_nav = "content")
    suppressWarnings(suppressMessages(session$setInputs(ard_report_pop_pick_by = list(report = rid, value = other))))
    agree(other)
  })
})

test_that("one set of labels for the same meaning in the figures: group, reference, compared, subgroup (#868)", {
  head_of <- function(nm, a) .tpl_arg_heading(.tpl_params(nm)[[a]], identity)
  ja <- function(en) tr(en, "ja")
  expect_identical(ja("Group"), "群")
  expect_identical(ja("Reference treatment group"), "基準群")
  expect_identical(ja("Group compared with reference"), "基準群に対して示す群")
  expect_identical(ja("Subgroup variables"), "部分集団")
  expect_identical(.tpl_arg_labels[["group"]], "Group")
  expect_identical(.tpl_arg_labels[["ref"]], "Reference treatment group")
  expect_identical(.tpl_arg_labels[["comparison"]], "Group compared with reference")
  expect_identical(.tpl_arg_labels[["subgroups"]], "Subgroup variables")
  expect_identical(.tpl_arg_labels[["subgroup_vars"]], "Subgroup variables")
  v1 <- "tflspec_v1/f_forest_hr"
  if (v1 %in% .tpl_list("figure")$name) {
    expect_identical(head_of(v1, "by"), "Group (by)")
    expect_identical(head_of(v1, "ref"), "Reference group (ref)")
    expect_identical(head_of(v1, "comparison"), "Group compared with reference (comparison)")
    expect_identical(head_of(v1, "subgroup_vars"), "Subgroup variables (subgroup_vars)")
  }
  # (the (?) texts say the group, not the treatment arm alone)
  expect_false(any(grepl("投与群", c(ja("The reference arm; empty for the first in the code list."),
                                      ja("The arm compared against the reference")))))
})

# ---- a template's argument of role population (canon 12-21) ----------------------------------

test_that("a template with no argument of role population: no population field, Create works, no set (canon 12-21)", {
  id <- sample_for_add("NOROLE")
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
                      modal_tpl_table = "tflspec_v1/t_summary", modal_id = "NR-1", modal_desc = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    # (its arguments in the builder, spec 2-4-1: no field of a set)
    tpl_fill(session, output, "T-NR-1", list(by = "TRT01A"))
    h <- paste0(add_html(output$tpl_card_data$html), add_html(output$tpl_card_ard$html),
                add_html(output$tpl_card$html))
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
  id <- sample_for_add("ROLE")
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "table", modal_how = "template",
                      modal_tpl_table = "tflspec_v1/t_summary", modal_id = "RP-1", modal_desc = "")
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
  id <- sample_for_add("DSPICK")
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
                      modal_tpl_figure = nm, modal_id = "BX-1", modal_desc = "", modal_section = "")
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
    session$setInputs(add = 1, modal_type = "table", modal_id = "", modal_desc = "", modal_section = "")
    sent <- character()
    session$setInputs(add_ok = 1)
    expect_true("rp-tpl-mode" %in% sent)
    session$setInputs(modal_type = "listing", modal_tpl_listing = "tflspec_v1/page_standard", modal_id = "ZZ-9")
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
