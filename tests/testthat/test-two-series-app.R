# The app on a study that copies two template series (#1556): a report added from
# the second, its page, a page style chosen, saved; nothing ends the session.

skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

test_that("a report is added from the second series on the screen, its page is its series', and it is saved", {
  two_series_study(look = TRUE)
  shown <- watch_add()
  shiny::testServer(server_for("TWO"), {
    rv <- session$userData$rv
    session$setInputs(nav = "outputs", add = 1, modal_type = "table", modal_how = "template",
                      modal_tpl_table = "acme_v1/t_acme_dm", modal_id = "T-2", modal_desc = "Acme demographics",
                      modal_section = "")
    # (the dialog: a Series field, no report open: the first by name; the
    # names without the series; each series' usual template marked)
    m <- add_modal(shown)
    expect_match(m, "id=\"modal_tpl_series\"[^>]*>\\s*<option value=\"acme_v1\" selected")
    expect_match(m, "&quot;name&quot;:&quot;t_acme_dm&quot;", fixed = TRUE)
    first <- regmatches(m, gregexpr("&quot;value&quot;:&quot;[^&]*&quot;[^>]*?&quot;first&quot;:true", m, perl = TRUE))[[1L]]
    first <- sub("&quot;.*$", "", sub("^&quot;value&quot;:&quot;", "", first))
    expect_true(all(c("acme_v1/t_summary", "tflspec_v1/t_summary", "acme_v1/f_km", "tflspec_v1/f_km") %in% first))
    suppressWarnings(session$setInputs(add_ok = 1))
    expect_identical(.tpl_of(rv$p, "T-2")$name, "acme_v1/t_acme_dm")
    # (its arguments in the builder, as in a study of one series)
    tpl_fill(session, output, "T-2", list(continuous = "AGE"))
    # the page tab: the report's own series, in its form
    session$setInputs(target = "T-2", nav = "make", step = "page")
    expect_match(add_html(output$page_form$html), "ACME", fixed = TRUE)
    session$setInputs(pat_edit = 1)
    expect_match(add_html(output$pat_head$html), "acme_v1/page_standard", fixed = TRUE)
    expect_match(add_html(output$pat_head$html), "tflspec_v1/page_standard", fixed = TRUE)
    session$setInputs(pat_pick = "tflspec_v1/page_standard")
    expect_no_match(add_html(output$pat_form$html), "ACME", fixed = TRUE)
    session$setInputs(target = "T-1")
    expect_no_match(add_html(output$page_form$html), "ACME", fixed = TRUE)
    # (T-1 open: its series first)
    session$setInputs(add = 2)
    expect_match(add_modal(shown), "<option value=\"tflspec_v1\" selected", fixed = TRUE)
    # styles alone of the second series: a report as code, its styles that series'
    session$setInputs(add = 3, modal_type = "table", modal_tpl_table = c("acme_v1/page_standard", "acme_v1/style_table"),
                      modal_id = "T-3", modal_desc = "As code", modal_section = "")
    suppressWarnings(session$setInputs(add_ok = 2))
    expect_identical(.report_series(rv$p, "T-3"), "acme_v1")
    session$setInputs(target = "T-3", nav = "make", step = "page")
    expect_match(add_html(output$page_pattern_bar$html), "page_small", fixed = TRUE)
    session$setInputs(page_pattern_by = list(value = "page_small", report = "T-3"))
    # the Study tab, no report
    session$setInputs(nav = "study")
    expect_match(add_html(output$std_cells_ui$html), "Each series its own: acme_v1, tflspec_v1", fixed = TRUE)
    session$setInputs(save = 1L)
    # (the study has no data: the preview's ARD alone may say so)
    errors <- Filter(function(n) identical(n$type, "error") && !grepl("no file at data/adam", n$text, fixed = TRUE), shown$notes)
    expect_identical(vapply(errors, `[[`, "", "text"), character())
  })
  p <- open_study("TWO")$planner
  expect_identical(.report_series(p, "T-2"), "acme_v1")
  expect_identical(.report_series(p, "T-3"), "acme_v1")
})

test_that("New study: the sample gets the series chosen beside its own (#1553)", {
  acme_series(local_home())
  new_study("S1")
  shown <- watch_add()
  local_mocked_bindings(create_sample_study = function(..., series = NULL) {
    shown$series <- series
    open_study("S1")
  })
  shiny::testServer(server_for("S1"), {
    session$setInputs(new_study = 1)
    expect_match(add_modal(shown), "The sample's reports use tflspec_v1", fixed = TRUE)
    session$setInputs(ns_from = "sample", ns_series = "acme_v1", ns_id = "X-1", ns_root = studies_root(), ns_ok = 1L)
    expect_identical(shown$series, "acme_v1")
  })
})

test_that("one series: the add dialog has no Series field", {
  local_home()
  new_study("S1")
  shown <- watch_add()
  shiny::testServer(server_for("S1"), {
    session$setInputs(nav = "outputs", add = 1)
    expect_no_match(add_modal(shown), "id=\"modal_tpl_series\"", fixed = TRUE)
    expect_no_match(add_modal(shown), "&quot;first&quot;:true", fixed = TRUE)
  })
})
