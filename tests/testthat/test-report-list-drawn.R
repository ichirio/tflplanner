# The report list's table is drawn for its own page only: a report added
# there opens the builder, and the table is drawn when the list is opened next

test_that("the list's table: drawn with a new, a renamed and a removed report when the list is opened, not before", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  # (each draw of the table asks for its rows' search text: their IDs)
  drawn <- list()
  keys <- .report_search_keys
  testthat::local_mocked_bindings(.report_search_keys = function(rows, ids, ...) {
    drawn[[length(drawn) + 1L]] <<- ids
    keys(rows, ids, ...)
  },
  # (the Runs page's table asks for them too: it waits here, as while the
  # programs' states are worked out)
  .runs_state_bg_running = function(...) TRUE, .runs_state_saved = function(...) FALSE)
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    show <- function() {
      session$flushReact()
      invisible(try(output$outputs, silent = TRUE))
    }
    session$setInputs(nav = "outputs", target = "T-14-1-1")
    session$elapse(1000)
    show()
    n <- length(drawn)
    expect_gt(n, 0L)
    expect_true("T-14-1-1" %in% drawn[[n]])
    # added by the dialog: the builder opens, the table left as it is
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_id = "T-NEW-1",
                      modal_desc = "Own title", modal_tpl_table = "tflspec_v1/t_summary")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    show()
    expect_true("T-NEW-1" %in% rv$p$outputs$output_id)
    expect_length(drawn, n)
    session$setInputs(nav = "make", target = "T-NEW-1")
    show()
    expect_length(drawn, n)
    # the list opened: the new report there
    session$setInputs(nav = "outputs")
    show()
    expect_length(drawn, n + 1L)
    expect_true("T-NEW-1" %in% drawn[[n + 1L]])
    # to another page and back, nothing changed: not drawn again
    session$setInputs(nav = "make")
    session$setInputs(nav = "outputs")
    show()
    expect_length(drawn, n + 1L)
    # renamed, then removed, on another page
    session$setInputs(nav = "make")
    rv$p <- suppressMessages(rename_output(rv$p, "T-NEW-1", "T-NEW-2"))
    show()
    rv$p <- suppressMessages(remove_output(rv$p, "T-14-1-2"))
    show()
    expect_length(drawn, n + 1L)
    session$setInputs(nav = "outputs")
    show()
    expect_length(drawn, n + 2L)
    expect_true("T-NEW-2" %in% drawn[[n + 2L]])
    expect_false(any(c("T-NEW-1", "T-14-1-2") %in% drawn[[n + 2L]]))
  })
})

test_that("while the app runs R compiles nothing at its first use; the setting goes back when it stops", {
  was <- compiler::enableJIT(-1)
  on.exit(compiler::enableJIT(was), add = TRUE)
  stop_fn <- NULL
  .app_jit(on_stop = function(f) stop_fn <<- f)
  expect_identical(compiler::enableJIT(-1), 0L)
  stop_fn()
  expect_identical(compiler::enableJIT(-1), was)
})

test_that("how each report is made: its template, of any level, and the processing it adds", {
  o <- function(name, ...) tflspec::tfl_output("T-1", "table", template = list(name = name), ...)
  plus <- "<span class=\"text-nowrap\"> + processing</span>"
  item <- list(tflspec::tfl_item("text_plan"))
  expect_identical(.report_how(o("tflspec_v1/t_summary")), "Template: tflspec_v1/t_summary")
  expect_identical(.report_how(o("tflspec_v1/t_summary", content = item)), paste0("Template: tflspec_v1/t_summary", plus))
  expect_identical(.report_how(o(c("tflspec_v1/page_standard", "tflspec_v1/style_table"), content = item)),
                   paste0("Template: tflspec_v1/page_standard", plus))
  # (none, or a report not in the SPEC yet: said, no empty name)
  none <- "<span title=\"Its file names no template; every report has one.\">Template missing</span>"
  expect_identical(.report_how(NULL), none)
  bare <- o("tflspec_v1/t_summary", content = item)
  bare$template <- NULL
  expect_identical(.report_how(bare), paste0(none, plus))
})
