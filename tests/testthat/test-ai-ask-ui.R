# The box "Ask the AI" under a question (spec 6-6-6-5, 6-6-1-18-6): nothing
# sent without a press, the reply, the suggested answer handed on, an error
# in words.  Mock transport; the background process is called here.

test_that("6-6-6-5, 6-6-1-18-6: the box: estimate, asking, the reply, the answer into the card's field, an error", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- ask_study()
  local_api_run_home()
  tfl_ai_api_study_connection_set(d, "claude")
  run <- NULL
  local_mocked_bindings(.ai_api_ask_spawn = function(dir, study_dir) run <<- dir)
  seen <- ask_mock(list(api_reply("Because <b>x</b>.<answer>TRT01P</answer>"),
                        list(status = 401L, body = list(error = list(message = "invalid x-api-key")))))
  got <- character()
  changed <- 0L
  shiny::testServer(ai_ask_server, args = list(
    path = function() d, request = "demographics-1", question = "Q1", on_answer = function(x) got <<- c(got, x),
    on_change = function() changed <<- changed + 1L), {
      html <- function(o) paste(as.character(output[[o]]$html), collapse = "")
      session$setInputs(text = "")
      session$setInputs(open = 1L)
      expect_match(html("go"), "Sends about [0-9,]+ tokens")
      expect_no_match(html("go"), "USD")
      # an empty field sends nothing
      session$setInputs(send = 1L)
      expect_null(run)
      session$setInputs(explain = 1L)
      expect_match(html("state"), "Asking the AI")
      expect_match(html("go"), "disabled")
      expect_length(seen$bodies, 0L)
      .ai_api_ask_main(run)
      session$elapse(1100)
      expect_match(html("talk"), "Because &lt;b&gt;x", fixed = TRUE)
      expect_match(html("talk"), "Cost: [0-9.]+ USD")
      expect_identical(html("state"), "")
      expect_identical(changed, 1L)
      session$setInputs(use = 1L)
      expect_identical(got, "TRT01P")
      expect_false(tfl_ai_api_questions(d)$answered)
      # the person's own question, and an error
      session$setInputs(text = "Why not TRT01A?")
      session$setInputs(send = 2L)
      .ai_api_ask_main(run)
      session$elapse(1100)
      expect_match(html("state"), "auth refused")
      expect_no_match(html("talk"), "Why not TRT01A?", fixed = TRUE)
      session$getReturned()$stop()
      session$setInputs(use = 1L)
      expect_length(got, 1L)
    })
  # opened again: the talk stands there, nothing sent
  shiny::testServer(ai_ask_server, args = list(path = d, request = "demographics-1", question = "Q1",
                                               on_answer = identity, t = function(x) tr(x, "ja")), {
    session$setInputs(open = 1L)
    expect_match(paste(as.character(output$talk$html), collapse = ""), "TRT01P")
    expect_match(paste(as.character(output$go$html), collapse = ""), "詳しく説明してもらう")
  })
  # a press of an earlier row under the same id sends nothing
  run <- NULL
  shiny::testServer(ai_ask_server, args = list(path = d, request = "demographics-1", question = "Q1",
                                               on_answer = identity), {
    session$setInputs(open = 1L, explain = 1L, send = 2L, text = "Old")
    expect_null(run)
  })
  expect_length(seen$bodies, 2L)
})

test_that("6-6-6-5: the box is in the row of the questions' card; the row gone, the box is ended; the answer's field stays the row's first", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- ask_study()
  local_api_run_home()
  made <- list()
  ended <- character()
  local_mocked_bindings(ai_ask_server = function(id, path, request, question, on_answer, ...) {
    made[[id]] <<- list(path = path, request = request, question = question, answer = on_answer)
    list(stop = function() ended <<- c(ended, id))
  })
  q <- tfl_ai_api_questions(d)
  row <- as.character(.ai_questions_row(identity, 1L, q, identity))
  fields <- regmatches(row, gregexpr("<textarea[^>]* id=\"[^\"]*\"", row))[[1L]]
  expect_match(fields[1L], "q_a_1", fixed = TRUE)
  expect_match(fields[2L], "q_ask_1-text", fixed = TRUE)
  p <- NULL
  shiny::testServer(function(input, output, session) {
    p <<- shiny::reactiveVal(d)
    ai_questions_server(input, output, session, path = p, t = identity)
  }, {
    session$flushReact()
    expect_identical(names(made), "q_ask_1")
    expect_identical(made[[1L]][c("path", "request", "question")],
                     list(path = d, request = "demographics-1", question = "Q1"))
    expect_length(ended, 0L)
    p(NULL)
    session$flushReact()
    expect_identical(ended, "q_ask_1")
  })
})
