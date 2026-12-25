# The AI tab's docs field (#510, 6-2-3-4-3): the button of the computer's file
# dialog; with no dialog a path box, whose path is added to the list on Enter or
# when the field is left (the page says so, in `ref_commit`); no Add button

test_that("the docs field: where the computer's file dialog opens, its button alone, no path box and no Add button", {
  local_mocked_bindings(.ai_dialog_ok = function(...) TRUE)
  h <- as.character(ai_ui("ai"))
  expect_false(grepl("ai-ref_add", h, fixed = TRUE))
  expect_match(h, 'id="ai-ref_browse"', fixed = TRUE)
  expect_false(grepl('id="ai-ref_path"', h, fixed = TRUE))
  expect_false(grepl("ai-ref_commit", h, fixed = TRUE))
})

test_that("the docs field with no dialog (a server): a path box that commits on Enter and on leaving", {
  local_mocked_bindings(.ai_dialog_ok = function(...) FALSE)
  h <- as.character(ai_ui("ai"))
  expect_false(grepl("ai-ref_add", h, fixed = TRUE))
  expect_match(h, 'id="ai-ref_path"', fixed = TRUE)
  expect_match(h, 'data-commit="ai-ref_commit"', fixed = TRUE)
  expect_match(h, "press Enter", fixed = TRUE)
  expect_match(.ai_draft_js, "'focusout', '.ai-commit'", fixed = TRUE)
  expect_match(.ai_draft_js, "priority: 'event'", fixed = TRUE)
})

test_that("a path committed is added once to the list, quotes taken off; a missing file said", {
  local_home()
  new_study("REF-1")
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  d <- withr_tempdir()
  f <- file.path(d, "SAP.pdf")
  writeLines("x", f)
  shiny::testServer(server_for("REF-1"), {
    session$setInputs(`ai-ref_commit` = list(value = paste0('"', f, '"'), n = 1))
    # (the same again: still one)
    session$setInputs(`ai-ref_commit` = list(value = f, n = 2))
    html <- output[["ai-ref_list"]]$html
    expect_identical(lengths(regmatches(html, gregexpr("ai-ref-remove", html, fixed = TRUE))), 1L)
    expect_match(html, "SAP.pdf", fixed = TRUE)
    # (a file that is not there: not listed)
    session$setInputs(`ai-ref_commit` = list(value = file.path(d, "none.pdf"), n = 3))
    html <- output[["ai-ref_list"]]$html
    expect_false(grepl("none.pdf", html, fixed = TRUE))
  })
})
