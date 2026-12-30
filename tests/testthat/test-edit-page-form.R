# One edit of a report's description (#1529): the page's form shows none of
# it, so it is not made again

test_that("a description typed makes no page form; a title of the form does", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  made <- 0L
  orig <- .page_form_ui
  local_mocked_bindings(.page_form_ui = function(...) {
    made <<- made + 1L
    orig(...)
  })
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    id <- "T-14-1-1"
    session$setInputs(target = id, nav = "make", step = "page", page_sheets_open = TRUE)
    session$elapse(3000)
    invisible(output$page_form$html)
    n <- made
    expect_gt(n, 0L)
    session$setInputs(description = "Another description")
    session$elapse(3000)
    invisible(output$page_form$html)
    expect_identical(rv$p$outputs$description[rv$p$outputs$output_id == id], "Another description")
    expect_identical(made, n)
    # the changes discarded: drawn, a field may hold a text not written
    rv$discard_ver <- (rv$discard_ver %||% 0L) + 1L
    session$elapse(3000)
    invisible(output$page_form$html)
    expect_identical(made, n + 1L)
    n <- made
    session$setInputs(pg_edit = list(kind = "info", name = "OUTPUT_TITLE", value = "A new title", nonce = 1))
    session$elapse(3000)
    expect_match(output$page_form$html, "A new title", fixed = TRUE)
    expect_gt(made, n)
  }))
})
