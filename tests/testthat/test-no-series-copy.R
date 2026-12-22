# A study that has no copy of a series: the add dialog says to copy it first
# (spec 2-3-1-2), and the series dialog shows the installed page read only
# (spec 3-14-7) until it is copied.

skip_if_quick()  # slow: the whole app's server

test_that("2-3-1-2, 3-14-7: no copy of the series: the add dialog asks for it first, the series' page is read only", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  copies <- .series_copy_root(s$path)
  unlink(copies, recursive = TRUE)
  shown <- new.env()
  local_mocked_bindings(showModal = function(ui, session = NULL) {
    shown$modal <- as.character(ui)
    invisible()
  }, .package = "shiny")
  first <- "The study has no copy of a template series."
  shiny::testServer(server_for(s$meta$study_id), {
    session$setInputs(nav = "outputs", add = 1)
    expect_match(shown$modal, first, fixed = TRUE)
    expect_match(shown$modal, 'id="add_copy_series"', fixed = TRUE)
    expect_no_match(shown$modal, 'id="modal_tpl_table"', fixed = TRUE)
    session$setInputs(pat_edit = 1)
    expect_match(as.character(output$pat_form$html), "<fieldset disabled")

    session$setInputs(add_copy_series = 1)
    expect_true(length(list.files(copies)) == 1L)
    expect_match(shown$modal, 'id="modal_tpl_table"', fixed = TRUE)
    expect_no_match(shown$modal, first, fixed = TRUE)
    session$setInputs(pat_edit = 2)
    html <- as.character(output$pat_form$html)
    expect_match(html, "pg-card", fixed = TRUE)
    expect_no_match(html, "<fieldset disabled")
  })
})
