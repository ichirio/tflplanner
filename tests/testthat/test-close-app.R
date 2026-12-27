# Closing the app: the system's browser by default, the Close button, and
# no beforeunload hold inside RStudio's own windows.

test_that("run_app() opens the system's browser unless told otherwise", {
  got <- NULL
  local_mocked_bindings(runApp = function(appDir, ...) got <<- list(...),
                        .package = "shiny")
  local_home()
  suppressMessages(run_app())
  expect_identical(got$launch.browser, tflplanner:::.external_browser)
  suppressMessages(run_app(launch.browser = FALSE, port = 1234))
  expect_false(got$launch.browser)
  expect_identical(got$port, 1234)
})

test_that("the page holds a close only outside RStudio's windows", {
  js <- tflplanner:::.unsaved_js
  expect_match(js, "/RStudio/i.test(navigator.userAgent)", fixed = TRUE)
  expect_match(js, "dirty && !inRStudio", fixed = TRUE)
  expect_match(js, "tflplanner-closed", fixed = TRUE)
})

test_that("the Close button is offered where the app runs on this computer", {
  loc <- tflplanner:::.is_local_host
  expect_true(loc("localhost"))
  expect_true(loc("127.0.0.1"))
  expect_false(loc("connect.example.com"))
  expect_false(loc(NULL))
  # a test session is no local browser: no button
  local_home()
  two_studies()
  shiny::testServer(server_for("S1"), {
    expect_null(output$close_btn$html)
  })
})

# (the count is the questions card's own, test-ai-questions-ui.R)
test_that("answers to the AI's questions not saved are said wherever they would go: closing, a new study, one registered", {
  local_home()
  two_studies()
  shown <- NULL
  local_mocked_bindings(showModal = function(ui, ...) shown <<- as.character(ui), .package = "shiny")
  shiny::testServer(server_for("S1"), {
    said <- list()
    unlockBinding("sendCustomMessage", session)
    session$sendCustomMessage <- function(type, message) {
      if (identical(type, "tflplanner-dirty")) said[[length(said) + 1L]] <<- message
    }
    here <- function() shiny::isolate(session$userData$rv$study$meta$study_id)
    typed <- shiny::reactiveVal(0L)
    session$userData$ai$api_questions <- list(unsaved = typed)
    session$userData$rv$meta$title <- "Another title"
    session$flushReact()
    expect_identical(said[[length(said)]], TRUE)
    session$setInputs(discard_ok = 1L)
    session$flushReact()
    expect_identical(said[[length(said)]], FALSE)
    session$setInputs(close_app = 1L)
    expect_no_match(shown, "answers typed in the AI tab", fixed = TRUE)
    # two answers typed: the window asks, Close says so
    typed(2L)
    session$flushReact()
    expect_identical(said[[length(said)]], TRUE)
    session$setInputs(close_app = 2L)
    expect_match(shown, "2 answers typed in the AI tab (step 3) are not saved. Closing throws them away", fixed = TRUE)
    # no other study in the open one's place
    session$setInputs(ns_from = "empty", ns_id = "S9", ns_ok = 1L)
    expect_false(dir.exists(file.path(studies_root(), "S9")))
    session$setInputs(reg_path = studies_root(), reg_ok = 1L)
    expect_identical(here(), "S1")
    session$setInputs(studies_rows_selected = match("S1", list_studies()$study_id), unregister = 1L)
    session$setInputs(unregister_ok = 1L)
    expect_identical(here(), "S1")
    expect_true("S1" %in% list_studies()$study_id)
  })
})
