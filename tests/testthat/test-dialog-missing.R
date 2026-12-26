# A dialog's deciding button stays pressable (spec 3-2-10, 3-2-10-1): pressed
# with a required field empty, it makes and saves nothing, says which fields
# are missing (each by its label) and marks them.

test_that("the missing fields are found and said by label", {
  inp <- list(a = "x", b = "  ", c = NULL, d = character(0), e = NA_character_, f = 0)
  f <- c(a = "A", b = "B", c = "C", d = "D", e = "E", f = "F")
  expect_identical(unname(.dlg_missing(f, inp)), c("B", "C", "D", "E"))
  expect_identical(names(.dlg_missing(f, inp)), c("b", "c", "d", "e"))
  expect_length(.dlg_missing(character(), inp), 0L)
  expect_identical(.dlg_message("A"), "Fill in the required field: A.")
  expect_identical(.dlg_message(c("A", "B")), "Fill in the required fields: A, B.")
})

test_that("the add-report dialog's OK is never greyed out and an empty ID makes nothing", {
  local_home()
  s <- new_study("DG")
  expect_false(grepl("modal_ok_js", as.character(app_ui("en")), fixed = TRUE))
  notes <- list()
  # (the message said inside the dialog, above its buttons, #1203 G8)
  local_mocked_bindings(
    .dlg_say = function(session, mark = character(), all = mark, msg = NULL) {
      if (!is.null(msg)) notes[[length(notes) + 1L]] <<- list(text = msg, type = "warning")
      invisible()
    })
  shiny::testServer(server_for("DG"), {
    rv <- session$userData$rv
    n0 <- nrow(rv$p$outputs)
    session$setInputs(add = 1, modal_type = "table", modal_tpl_table = c("tflspec_v1/page_standard", "tflspec_v1/style_table"), modal_id = "",
                      modal_desc = "", modal_section = "")
    session$setInputs(add_ok = 1)
    expect_identical(nrow(rv$p$outputs), n0)
    expect_length(notes, 1L)
    expect_match(notes[[1]]$text, "Fill in the required fields: Report ID (output_id), Description.", fixed = TRUE)
    # the description is the report's title, `label:`: required too
    session$setInputs(modal_id = "T-9")
    session$setInputs(add_ok = 2)
    expect_identical(nrow(rv$p$outputs), n0)
    expect_match(notes[[2]]$text, "Fill in the required field: Description.", fixed = TRUE)
    # filled in: made, in the same dialog's next press
    session$setInputs(modal_desc = "Own title")
    session$setInputs(add_ok = 3)
    expect_true("T-9" %in% rv$p$outputs$output_id)
  })
})

test_that("a dialog with its name empty says so and does nothing (new study, new ARD function)", {
  local_home()
  s <- new_study("DG2")
  notes <- list()
  # (the message said inside the dialog, above its buttons, #1203 G8)
  local_mocked_bindings(
    .dlg_say = function(session, mark = character(), all = mark, msg = NULL) {
      if (!is.null(msg)) notes[[length(notes) + 1L]] <<- list(text = msg, type = "warning")
      invisible()
    })
  shiny::testServer(server_for("DG2"), {
    session$setInputs(own_new_name = "", own_new_ok = 1)
    expect_match(notes[[length(notes)]]$text, "Fill in the required field: Its name", fixed = TRUE)
    session$setInputs(reg_path = "", reg_ok = 1)
    expect_match(notes[[length(notes)]]$text, "Fill in the required field: Study folder", fixed = TRUE)
    session$setInputs(ns_id = "", ns_ok = 1)
    expect_match(notes[[length(notes)]]$text, "Fill in the required field: Study ID", fixed = TRUE)
    session$setInputs(batch_save_name = "", batch_save_name_ok = 1)
    expect_match(notes[[length(notes)]]$text, "Fill in the required field: Name", fixed = TRUE)
  })
})
