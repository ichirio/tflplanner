# Step 1's references and the study read again (6-2-3-4-5)

test_that("6-2-3-4-5: the references stay when the study is read again (a connection chosen, a save); another study has its own", {
  local_home()
  withr::local_options(tflplanner.ai_drafts = TRUE)
  p <- ai_study()
  sap <- withr::local_tempfile(fileext = ".md", lines = "# SAP")
  other <- withr::local_tempdir()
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
    s$path <- other
    rv$study <- s
    session$flushReact()
    expect_no_match(output$`ai-ref_list`$html, basename(sap), fixed = TRUE)
  })
})

test_that("6-2-3-4-5-1: the line above the steps says how many references go with the requests; none, though the study has one, in the warning colour", {
  local_home()
  withr::local_options(tflplanner.ai_drafts = TRUE)
  p <- ai_study()
  dir.create(file.path(p, "ai", "docs"), recursive = TRUE, showWarnings = FALSE)
  given <- function(docs) .ai_agent_inputs_write(p, templates = TRUE, adam = "adam", book = "docs/toc.xlsx", reads = character(),
                                                 docs = docs, docs_from = docs, max_reads = 3L, add = FALSE)
  said <- function() as.character(.ai_refs_said(p, identity))
  # none given, none there
  given(character())
  expect_match(said(), "references: none", fixed = TRUE)
  expect_no_match(said(), "warning", fixed = TRUE)
  # one lies in the study, but the requests go without it
  writeLines("# SAP", file.path(p, "ai", "docs", "sap.md"))
  expect_match(said(), "text-warning-emphasis", fixed = TRUE)
  # it goes along: as many as a send takes
  given("ai/docs/sap.md")
  expect_match(said(), "references 1", fixed = TRUE)
  expect_no_match(said(), "warning", fixed = TRUE)
  expect_identical(.ai_refs_count(p), sum(!is.na(.ai_api_docs(p)$text)))
  # named, its text gone: not counted
  unlink(file.path(p, "ai", "docs", "sap.md"))
  expect_match(said(), "references: none", fixed = TRUE)
  writeLines("# SAP", file.path(p, "ai", "docs", "sap.md"))
  shiny::testServer(server_for("XYZ-1"), {
    session$flushReact()
    expect_match(output$`ai-status_line`$html, "references 1", fixed = TRUE)
  })
})
