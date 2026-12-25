# Step 1's references and the study read again (6-2-3-4-5)

test_that("6-2-3-4-5: the references stay when the study is read again (a connection chosen, a save); another study has its own", {
  local_home()
  withr::local_options(tflplanner.ai_drafts = TRUE)
  p <- ai_study()
  sap <- withr::local_tempfile(fileext = ".md", lines = "# SAP")
  shiny::testServer(server_for("XYZ-1"), {
    rv <- session$userData$rv
    # (step 1 is filled from the study in the first cycle)
    session$flushReact()
    session$setInputs(`ai-ref_commit` = list(value = sap, n = 1))
    expect_match(output$`ai-ref_list`$html, basename(sap), fixed = TRUE)
    # the same study, read again
    s <- rv$study
    s$read_again <- TRUE
    rv$study <- s
    session$flushReact()
    expect_match(output$`ai-ref_list`$html, basename(sap), fixed = TRUE)
    # another folder: not this study's list
    s$path <- withr::local_tempdir()
    rv$study <- s
    session$flushReact()
    expect_no_match(output$`ai-ref_list`$html, basename(sap), fixed = TRUE)
  })
})
