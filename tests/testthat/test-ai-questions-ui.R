# The AI tab's questions card (R/ai_questions_ui.R; spec 6-1-5-1, 6-6-6-2,
# 6-6-6-3, 6-6-6-6): its rows as tfl_ai_api_questions() gives them, the
# save with one call, the count to send again, rows that stay while
# questions arrive.  No request is sent: the questions are written as a
# reply's are (as in test-ai-api-answers-kept.R).

qc_study <- function(env = parent.frame()) {
  d <- api_study(env)
  local_api_run_home(env)
  d
}
qc_ask <- function(d, request, texts, blocker = FALSE) {
  qs <- lapply(texts, function(x) list(id = regmatches(x, regexpr("^Q[0-9]+", x)), text = x, blocker = blocker))
  .ai_api_questions_write(d, withr::local_tempdir(.local_envir = parent.frame()), request, qs)
}
qc_server <- function(dir, jobs = function() NULL) {
  function(input, output, session) {
    p <- shiny::reactiveVal(dir)
    session$userData$p <- p
    session$userData$q <- ai_questions_server(input, output, session, path = p, t = identity, jobs = jobs)
  }
}
# the field of the row of a request's question
qc_field <- function(qs, request, id) {
  r <- Filter(function(r) r$request == request && r$id == id && !isTRUE(r$gone), qs$rows())
  paste0("q_a_", r[[1L]]$n)
}
qc_again <- function(session) session$elapse(.ai_questions_poll_ms + 10)

test_that("6-1-5-1: a row a question, with the default the AI took; a BLOCKER has none and says why", {
  d <- qc_study()
  qc_ask(d, "demographics-1", "Q1 [demographics-1] T-14-1-1: TRT01A or TRT01P? -- default taken: TRT01A")
  qc_ask(d, "labs-1", "Q1 BLOCKER [labs-1] T-14-3-5: which parameters?", blocker = TRUE)
  q <- tfl_ai_api_questions(d)
  row <- as.character(.ai_questions_row(identity, 1L, q[q$request == "demographics-1", ], identity))
  expect_match(row, "T-14-1-1: TRT01A or TRT01P?", fixed = TRUE)
  expect_match(row, "data-def=\"TRT01A\"", fixed = TRUE)
  expect_match(row, "The default as it is", fixed = TRUE)
  expect_false(grepl("default taken", row, fixed = TRUE))
  row <- as.character(.ai_questions_row(identity, 2L, q[q$request == "labs-1", ], identity))
  expect_match(row, "An answer is needed", fixed = TRUE)
  expect_match(row, "No default: ", fixed = TRUE)
  expect_false(grepl("The default as it is", row, fixed = TRUE))
  shiny::testServer(qc_server(d), {
    session$flushReact()
    expect_identical(session$userData$q$counts(), list(n = 2L, open = 2L))
    expect_length(session$userData$q$rows(), 2L)
    # (the one that needs an answer first)
    expect_identical(session$userData$q$rows()[[1L]]$request, "labs-1")
    expect_match(as.character(output$q_count$html), "2 questions, 2 not answered", fixed = TRUE)
    expect_match(as.character(output$q_note$html), "1 questions need an answer", fixed = TRUE)
  })
})

test_that("6-6-6-2: 'Save the answers' calls tfl_ai_api_answer() once with every changed row and sends nothing; a Japanese answer with quotes, a colon and line breaks comes back as saved", {
  d <- qc_study()
  qc_ask(d, "demographics-1", c("Q1 [demographics-1] T-14-1-1: TRT01A or TRT01P? -- default taken: TRT01A",
                                "Q2 [demographics-1] T-14-1-1: which population? -- default taken: SAFFL"))
  # (the same number in another request)
  qc_ask(d, "ae-1", "Q1 [ae-1] T-14-3-1: which events are treatment-emergent?")
  calls <- list()
  real <- tfl_ai_api_answer
  local_mocked_bindings(
    tfl_ai_api_answer = function(study_dir, answers) {
      calls[[length(calls) + 1L]] <<- answers
      real(study_dir, answers)
    },
    tfl_ai_api_start = function(...) stop("nothing is sent"))
  ja <- "「安全性」の集団: SAFFL == \"Y\"\nただし Week 12 まで"
  shiny::testServer(qc_server(d), {
    qs <- session$userData$q
    session$flushReact()
    args <- list("TRT01A", ja)
    names(args) <- c(qc_field(qs, "demographics-1", "Q1"), qc_field(qs, "ae-1", "Q1"))
    do.call(session$setInputs, args)
    expect_identical(qs$unsaved(), 2L)
    session$setInputs(q_save = 1L)
    expect_length(calls, 1L)
    expect_identical(calls[[1L]]$request, c("demographics-1", "ae-1"))
    expect_identical(calls[[1L]]$id, c("Q1", "Q1"))
    expect_identical(qs$unsaved(), 0L)
    expect_identical(qs$counts(), list(n = 3L, open = 1L))
    # (the default as it is: its request is not sent again; the other answer changes its own)
    b <- as.character(output$q_buttons$html)
    expect_match(b, "Send again the 1 requests an answer changes", fixed = TRUE)
    st <- lapply(qs$rows(), .ai_questions_state, dirty = FALSE, send = "ae-1", t = identity)
    expect_identical(st[[1L]]$note, "Saved. The default as it is.")
    expect_match(st[[3L]]$note, "ae-1 can be sent again", fixed = TRUE)
    # a second press with nothing changed: no call
    session$setInputs(q_save = 2L)
    expect_length(calls, 1L)
  })
  q <- tfl_ai_api_questions(d)
  expect_identical(q$answer[q$request == "ae-1"],
                   "「安全性」の集団: SAFFL == \"Y\" / ただし Week 12 まで")
  expect_identical(.ai_api_answered(d)$send, "ae-1")
})

test_that("6-6-6-3: while a job runs the answers are saved; only 'send again' is off, with why. Without a job the dialog comes first and the send is tfl_ai_api_start(answered = TRUE)", {
  d <- qc_study()
  qc_ask(d, "ae-1", "Q1 [ae-1] T-14-3-1: which events are treatment-emergent? -- default taken: TRTEMFL")
  sent <- list()
  local_mocked_bindings(tfl_ai_api_start = function(study_dir, ...) sent[[length(sent) + 1L]] <<- list(...),
                        tfl_ai_api_study_connection = function(...) list(name = "claude", model = "a-model"))
  running <- shiny::reactiveVal(data.frame(job = "j1", state = "running", log_dir = d, stringsAsFactors = FALSE))
  shiny::testServer(qc_server(d, jobs = running), {
    qs <- session$userData$q
    session$flushReact()
    args <- list("AESTDTC >= TRTSDT")
    names(args) <- qc_field(qs, "ae-1", "Q1")
    do.call(session$setInputs, args)
    session$setInputs(q_save = 1L)
    expect_identical(qs$counts()$open, 0L)
    b <- as.character(output$q_buttons$html)
    expect_match(as.character(output$q_why$html), "A send is going on.", fixed = TRUE)
    expect_match(b, "disabled[^>]*id=\"mock-session-q_send\"")
    session$setInputs(q_send = 1L, q_send_go = 1L)
    expect_length(sent, 0L)
    running(NULL)
    session$flushReact()
    expect_false(grepl("disabled[^>]*id=\"mock-session-q_send\"", as.character(output$q_buttons$html)))
    # (what goes, by name)
    expect_match(as.character(output$q_why$html), "Sent again: ae-1", fixed = TRUE)
    # (the dialog's button without the dialog: nothing)
    session$setInputs(q_send_go = 2L)
    expect_length(sent, 0L)
    session$setInputs(q_send = 2L)
    session$setInputs(q_send_go = 3L)
    # (every dataset could be read: nothing to send without)
    expect_identical(sent, list(list(answered = TRUE, unread_ok = character())))
  })
})

test_that("questions that arrive get rows of their own and the rows there stay (a field keeps its text); a question gone keeps its row, marked, while its field holds unsaved text", {
  d <- qc_study()
  qc_ask(d, "demographics-1", "Q1 [demographics-1] T-14-1-1: TRT01A or TRT01P? -- default taken: TRT01A")
  shiny::testServer(qc_server(d), {
    qs <- session$userData$q
    session$flushReact()
    f1 <- qc_field(qs, "demographics-1", "Q1")
    args <- list("TRT01P, as plan")
    names(args) <- f1
    do.call(session$setInputs, args)
    n1 <- qs$rows()[[1L]]$n
    qc_ask(d, "ae-1", "Q1 [ae-1] T-14-3-1: which events are treatment-emergent?")
    qc_again(session)
    expect_length(qs$rows(), 2L)
    expect_identical(qs$rows()[[1L]]$n, n1)
    expect_identical(input[[f1]], "TRT01P, as plan")
    expect_identical(qs$unsaved(), 1L)
    # the request sent again asks another thing under the number
    qc_ask(d, "demographics-1", "Q1 [demographics-1] T-14-1-1: mean or median first?")
    qc_again(session)
    r <- qs$rows()
    expect_length(r, 3L)
    expect_identical(vapply(r, function(x) isTRUE(x$gone), NA, USE.NAMES = FALSE), c(TRUE, FALSE, FALSE))
    expect_match(.ai_questions_state(r[[1L]], TRUE, character(), identity)$note, "no longer asked", fixed = TRUE)
    expect_identical(input[[f1]], "TRT01P, as plan")
    expect_identical(qs$unsaved(), 1L)
    # (the save leaves it: its question is not there to answer)
    session$setInputs(q_save = 1L)
    expect_length(qs$rows(), 3L)
    session$setInputs(q_drop = as.character(n1))
    expect_length(qs$rows(), 2L)
    expect_identical(qs$unsaved(), 0L)
  })
  # a question gone with nothing typed: its row goes
  d <- qc_study()
  qc_ask(d, "ae-1", "Q1 [ae-1] T-14-3-1: which events are treatment-emergent?")
  shiny::testServer(qc_server(d), {
    session$flushReact()
    qc_ask(d, "ae-1", "Q2 [ae-1] T-14-3-1: by severity too?")
    qc_again(session)
    r <- session$userData$q$rows()
    expect_identical(vapply(r, function(x) x$id, "", USE.NAMES = FALSE), "Q2")
  })
})

test_that("6-6-6-4-2: the answers whose question is no longer asked are listed, each with what it answered", {
  d <- qc_study()
  qc_ask(d, "ae-1", "Q1 [ae-1] T-14-3-1: which events are treatment-emergent?")
  suppressMessages(tfl_ai_api_answer(d, list(Q1 = "AESTDTC >= TRTSDT")))
  qc_ask(d, "ae-1", "Q1 [ae-1] T-14-3-1: by severity too?")
  shiny::testServer(qc_server(d), {
    session$flushReact()
    h <- as.character(output$q_before$html)
    expect_match(h, "Answered before: 1", fixed = TRUE)
    expect_match(h, "which events are treatment-emergent?", fixed = TRUE)
    expect_match(h, "AESTDTC &gt;= TRTSDT", fixed = TRUE)
  })
  # no question left, one answered before: "not yet" would be wrong; none ever: not yet
  qc_ask(d, "ae-1", character())
  shiny::testServer(qc_server(d), {
    session$flushReact()
    expect_match(as.character(output$q_count$html), "No question without an answer.", fixed = TRUE)
  })
  shiny::testServer(qc_server(qc_study()), {
    session$flushReact()
    expect_match(as.character(output$q_count$html), "No question from the AI yet.", fixed = TRUE)
  })
})

test_that("6-6-6-3: a saved answer's note says why its request can be sent again", {
  note <- function(...) .ai_questions_state(list(answered = TRUE, request = "ae-1", saved = "a", ...), FALSE, "ae-1", identity)$note
  expect_match(note(def = "b"), "It differs from the default", fixed = TRUE)
  expect_identical(note(def = NA_character_, blocker = TRUE), "Saved. ae-1 can be sent again.")
  expect_match(note(def = "a", late = TRUE), "The draft was written before this answer", fixed = TRUE)
})

# One job of tfl_ai_api_jobs(), running since 125 s; `...` what is other
qc_job <- function(...) {
  at <- function(ago) format(Sys.time() - ago, "%Y-%m-%d %H:%M:%S")
  d <- data.frame(job = "20261225-140000", state = "running", started = at(125), ended = NA_character_, n = 1L, N = 3L,
                  ok = 1L, warning = 0L, could_not_fix = 0L, stopped = 0L, questions = 0L, cost_usd = 0.2,
                  after = NA_character_, current = "ae-1", log_dir = "x", why = NA_character_, reason = NA_character_,
                  waiting = NA_character_, waiting_since = NA_character_, resent = 0L, stringsAsFactors = FALSE)
  utils::modifyList(d, list(...))
}

test_that("6-6-6-6-1: the card says how far a send is, in step 2's words: running, waiting, ended, stopped", {
  line <- function(...) as.character(.ai_jobs_line(qc_job(...), function(x) tr(x, "ja")))
  h <- line()
  expect_match(h, "1 / 3", fixed = TRUE)
  expect_match(h, "送信中: ae-1", fixed = TRUE)
  expect_match(h, "始まってから 2:0[5-9]")
  h <- line(waiting = "network", waiting_since = format(Sys.time() - 5, "%Y-%m-%d %H:%M:%S"))
  expect_match(h, "待機中", fixed = TRUE)
  expect_match(h, "ネットワークを待っています", fixed = TRUE)
  expect_no_match(h, "送信中: ", fixed = TRUE)
  h <- line(state = "done", ended = "2026-12-25 14:06:00", n = 3L, ok = 2L, warning = 1L, current = NA_character_)
  expect_match(h, "3 / 3", fixed = TRUE)
  expect_match(h, "OK 2 · WARNING 1", fixed = TRUE)
  expect_match(h, "終了 12-25 14:06", fixed = TRUE)
  expect_no_match(h, "始まってから", fixed = TRUE)
  h <- line(state = "done", ended = "2026-12-25 14:06:00", n = 3L, stopped = 2L, why = "expired", current = NA_character_)
  expect_match(h, "一部中断", fixed = TRUE)
  expect_match(h, "AWS のキーの有効期限が切れています", fixed = TRUE)
  expect_null(.ai_jobs_line(NULL, identity))
})

test_that("6-6-6-6-1: the send goes on, the time is drawn again: an answer being typed and the rows stay", {
  d <- qc_study()
  qc_ask(d, "ae-1", c("Q1 [ae-1] T-14-3-1: which events? -- default taken: TRTEMFL", "Q2 [ae-1] T-14-3-1: which order?"))
  j <- shiny::reactiveVal(qc_job())
  shiny::testServer(qc_server(d, jobs = j), {
    qs <- session$userData$q
    session$flushReact()
    args <- list("half an ans")
    names(args) <- qc_field(qs, "ae-1", "Q2")
    do.call(session$setInputs, args)
    rows <- vapply(qs$rows(), function(r) r$n, 0L)
    reads <- qs$reads()
    expect_match(as.character(output$q_job$html), "1 / 3", fixed = TRUE)
    session$elapse(.ai_questions_job_ms + 10)
    j(qc_job(n = 2L, ok = 2L, current = "labs-1"))
    session$flushReact()
    expect_match(as.character(output$q_job$html), "2 / 3", fixed = TRUE)
    j(qc_job(state = "done", n = 3L, ok = 3L, current = NA_character_))
    session$flushReact()
    expect_match(as.character(output$q_job$html), "OK 3", fixed = TRUE)
    expect_identical(vapply(qs$rows(), function(r) r$n, 0L), rows)
    expect_identical(qs$reads(), reads)
    expect_identical(qs$unsaved(), 1L)
  })
})
