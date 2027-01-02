# One report's draft mended through the API (R/ai_api_fix.R, R/ai_fix_ui.R;
# spec 6-6-1-2-2, 6-6-1-2-3, 6-6-1-2-4): what is sent, which draft the reply
# may write, the draft before, the questions, the instruction in
# ai/decisions.md.  Every reply comes from the mock transport.

# demographics-1 with two drafts: T-14-1-1 at ERROR, T-14-1-2 beside it
fix_study <- function(env = parent.frame()) {
  d <- api_study(env)
  local_api_run_home(env)
  f <- file.path(d, "ai", "requests", "_contexts.rds")
  x <- readRDS(f)
  x[["demographics-1"]]$ids <- c("T-14-1-1", "T-14-1-2")
  saveRDS(x, f)
  out <- file.path(d, "ai", "spec", "outputs")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  writeLines(bad_yml("T-14-1-1"), file.path(out, "T-14-1-1.yml"))
  writeLines(gsub("T-14-1-1", "T-14-1-2", api_study_cache$good[["T-14-1-1"]], fixed = TRUE), file.path(out, "T-14-1-2.yml"))
  tfl_ai_api_study_connection_set(d, "claude")
  d
}
fix_draft <- function(d, id) file.path(d, "ai", "spec", "outputs", paste0(id, ".yml"))
fix_no_spawn <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(.ai_api_job_spawn = function(log, study_dir) list(get_pid = function() NA_integer_),
                                  .record_run = function(...) NULL, .env = env)
}
# the job started and its process's main run here
fix_send <- function(d, ...) {
  j <- suppressMessages(tfl_ai_api_start(d, ...))
  suppressMessages(.ai_api_job_main(j$log_dir))
  j
}

test_that("6-6-1-2-2: the dry run gives the fix text and the tokens, sends nothing and writes nothing", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- fix_study()
  seen <- local_api_mock(list())
  before <- tools::md5sum(list.files(d, recursive = TRUE, full.names = TRUE, all.files = TRUE))
  x <- suppressMessages(tfl_ai_api_start(d, fix = "T-14-1-1", instruction = "Low, Normal, High", dry_run = TRUE))
  expect_identical(x$request, "demographics-1")
  expect_match(x$text, "nonsense_method", fixed = TRUE)
  # (the line for an agent's chat is not in it)
  expect_no_match(x$text, "say so here", fixed = TRUE)
  expect_gt(x$tokens, x$shared)
  expect_identical(seen$calls, character())
  expect_identical(tools::md5sum(list.files(d, recursive = TRUE, full.names = TRUE, all.files = TRUE)), before)
  err <- function(...) expect_error(suppressMessages(tfl_ai_api_start(d, ...)), class = "error")
  expect_match(conditionMessage(err(fix = "T-99", dry_run = TRUE)), "No AI request has the report T-99", fixed = TRUE)
  expect_match(conditionMessage(err(fix = "T-14-1-1", requests = "ae-1")), "not with `requests`", fixed = TRUE)
  expect_match(conditionMessage(err(instruction = "x")), "go with `fix`", fixed = TRUE)
})

test_that("6-6-1-2-2, 6-6-1-2-3, 6-6-1-2-4: the present draft, the findings and the instruction are sent; only that draft is written, the one before is kept", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- fix_study()
  fix_no_spawn()
  # changed by hand since the AI wrote it
  cat("# my own note\n", file = fix_draft(d, "T-14-1-1"), append = TRUE)
  mine <- readLines(fix_draft(d, "T-14-1-1"))
  other <- readLines(fix_draft(d, "T-14-1-2"))
  good <- api_study_cache$good[["T-14-1-1"]]
  seen <- local_api_mock(list(`demographics-1` = list(api_reply(paste0(
    "<file path=\"spec/outputs/T-14-1-2.yml\">\noutput_id: T-14-1-2\n</file>\n", draft_reply("T-14-1-1", good))))))
  j <- fix_send(d, fix = "T-14-1-1", instruction = "Order: Low, Normal,\nHigh")
  u <- vapply(seen$bodies[[1L]]$messages[[1L]]$content, function(b) b$text, "")
  expect_length(u, 2L)
  expect_match(u[2L], "=== THE DRAFT TO MEND: report T-14-1-1 ===", fixed = TRUE)
  expect_match(u[2L], "# my own note", fixed = TRUE)
  expect_match(u[2L], "=== FOR READING ONLY ===", fixed = TRUE)
  expect_match(u[2L], "nonsense_method", fixed = TRUE)
  expect_match(u[2L], "to leave) ===\nOrder: Low, Normal, / High", fixed = TRUE)
  expect_identical(readLines(fix_draft(d, "T-14-1-2")), other)
  expect_no_match(paste(readLines(fix_draft(d, "T-14-1-1")), collapse = "\n"), "nonsense_method", fixed = TRUE)
  files <- readLines(file.path(j$log_dir, "demographics-1-round1-files.txt"))
  expect_match(files, "REFUSED spec/outputs/T-14-1-2.yml", fixed = TRUE, all = FALSE)
  kept <- list.files(file.path(d, "ai", ".backup"), "T-14-1-1[.]yml$", recursive = TRUE, full.names = TRUE)
  expect_length(kept, 1L)
  expect_identical(readLines(kept), mine)
  st <- jsonlite::read_json(file.path(j$log_dir, "job.json"))
  expect_identical(st$N, 1L)
  expect_identical(st$status, list(`demographics-1` = "ok"))
  expect_identical(tfl_ai_api_jobs(d)$fix[1L], "T-14-1-1")
  dec <- tfl_ai_decisions_read(d)
  expect_identical(unlist(dec[dec$topic %in% "instruction", c("scope", "decision")], use.names = FALSE),
                   c("T-14-1-1", "Order: Low, Normal, / High"))
  # (with its date, as an answer: a line without one was written by hand)
  expect_match(dec$source[dec$topic %in% "instruction"], "^person, 20[0-9]{2}-[0-9]{2}-[0-9]{2} [0-9:]{8}$")
  # the same instruction again: once in the file
  writeLines(bad_yml("T-14-1-1"), fix_draft(d, "T-14-1-1"))
  fix_send(d, fix = "T-14-1-1", instruction = "Order: Low, Normal,\nHigh")
  expect_identical(sum(tfl_ai_decisions_read(d)$topic %in% "instruction"), 1L)
})

test_that("6-6-1-2-2: the request's questions and answers stay, a new one gets a free number", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- fix_study()
  fix_no_spawn()
  .ai_api_questions_write(d, withr::local_tempdir(), "demographics-1", list(
    list(id = "Q1", text = "Q1 [demographics-1] T-14-1-2: TRT01A or TRT01P? -- default taken: TRT01A", blocker = FALSE)))
  suppressMessages(tfl_ai_api_answer(d, list(Q1 = "TRT01P")))
  seen <- local_api_mock(list(`demographics-1` = list(api_reply(draft_reply(
    "T-14-1-1", api_study_cache$good[["T-14-1-1"]], "\nQ1 [demographics-1] T-14-1-1: race order? -- default taken: as data\n")))))
  fix_send(d, fix = "T-14-1-1")
  expect_match(seen$bodies[[1L]]$messages[[1L]]$content[[2L]]$text, "number a new one from Q2", fixed = TRUE)
  q <- tfl_ai_api_questions(d)
  expect_identical(q$id, c("Q1", "Q2"))
  expect_identical(q$answer, c("TRT01P", NA))
  expect_match(q$text[2L], "^Q2 .*race order")
  expect_false(any(tfl_ai_decisions_read(d)$topic %in% "instruction"))
})

test_that("6-6-1-2-4, 6-6-1-17: a send that never got through leaves no instruction and no change; it is no rest, and its instruction stands in the dialog again", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- fix_study()
  fix_no_spawn()
  was <- readLines(fix_draft(d, "T-14-1-1"))
  local_api_mock(list(`demographics-1` = list(list(status = 401L, body = list(error = list(message = "no"))))))
  j <- fix_send(d, fix = "T-14-1-1", instruction = "Low first")
  expect_identical(jsonlite::read_json(file.path(j$log_dir, "job.json"))$status, list(`demographics-1` = "stopped"))
  expect_false(any(tfl_ai_decisions_read(d)$topic %in% "instruction"))
  expect_identical(readLines(fix_draft(d, "T-14-1-1")), was)
  expect_false(dir.exists(file.path(d, "ai", ".backup")))
  expect_length(.ai_api_rest(j$log_dir), 0L)
  expect_length(.ai_api_left(d), 0L)
  local_api_mock(list())
  expect_identical(suppressMessages(tfl_ai_api_start(d, fix = "T-14-1-1", dry_run = TRUE))$instruction, "Low first")
})

test_that("6-6-1-2-2: the button is off without a connection and says why; the dialog shows the dry run, its 'Send' calls the function once", {
  d <- withr::local_tempdir()
  conn <- NULL
  calls <- list()
  local_mocked_bindings(
    tfl_ai_requests = function(...) data.frame(request = "r-1", outputs = "T-1"),
    tfl_ai_api_study_connection = function(...) conn,
    tfl_ai_api_start = function(study_dir, ...) {
      calls[[length(calls) + 1L]] <<- list(...)
      list(request = "r-1", text = "FOUND", tokens = 81234, shared = 70000)
    })
  expect_match(.ai_fix_why(d, NULL, identity), "No connection is chosen", fixed = TRUE)
  expect_match(as.character(.ai_fix_button(identity, "T-1", TRUE, identity)), "disabled", fixed = TRUE)
  server <- function(input, output, session) session$userData$fix <- ai_fix_server(input, output, session, path = function() d, t = identity)
  shiny::testServer(server, {
    session$userData$fix$open("T-1")
    expect_length(calls, 0L)
    conn <<- list(name = "rt", model = "m")
    session$userData$fix$open("T-1")
    expect_identical(calls[[1L]], list(fix = "T-1", dry_run = TRUE))
    session$setInputs(mend_say = " Low first ", mend_go = 1L)
    expect_identical(calls[[2L]], list(fix = "T-1", instruction = "Low first", unread_ok = .ai_no_data))
    session$setInputs(mend_go = 2L)
    expect_length(calls, 2L)
  })
  h <- as.character(.ai_fix_modal("T-1", list(request = "r-1", text = "FOUND", tokens = 81234), conn, TRUE, identity, identity))
  for (x in c("FOUND", "ai/.backup/", "copy it again in step 4", "81,000 tokens", "costs once more", "ai/decisions.md")) expect_match(h, x, fixed = TRUE)
})

test_that("6-6-1-2-2: step 3's row has the button beside the copy button, off with why; its press opens the dialog of that report", {
  local_home()
  path <- ai_study()
  d <- file.path(path, "ai", "spec", "outputs")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  a <- readLines(file.path(ai_example, "drafts", "T-14-3-1.yml"), encoding = "UTF-8")
  writeLines(sub("table_plan:", "table_plann:", a), file.path(d, "T-14-3-1.yml"))
  withr::local_options(tflplanner.ai_drafts = TRUE)
  conn <- NULL
  asked <- list()
  local_mocked_bindings(
    tfl_ai_api_study_connection = function(...) conn,
    tfl_ai_api_start = function(study_dir, ...) {
      asked[[length(asked) + 1L]] <<- list(...)
      list(request = "ae-1", text = "x", tokens = 1000, shared = 0)
    })
  shiny::testServer(server_for("XYZ-1"), {
    session$setInputs(`ai-status_reread` = 1)
    html <- output$`ai-result_all`$html
    expect_match(html, "Copy the fix text", fixed = TRUE)
    expect_match(html, "data-kind=\"mend\" data-what=\"fix\" data-id=\"T-14-3-1\" disabled", fixed = TRUE)
    expect_match(html, "cannot be pressed: No connection is chosen", fixed = TRUE)
    # what goes: the repair the copy button gives
    expect_match(.ai_api_fix(path, "T-14-3-1")$text, "table_plan", fixed = TRUE)
    expect_no_match(html, "ai-check-old", fixed = TRUE)
    # a connection chosen: the press asks for what would go, for this report
    conn <<- list(name = "rt", model = "m")
    session$setInputs(`ai-act` = list(kind = "mend", what = "fix", id = "T-14-3-1", n = 1))
    expect_identical(asked, list(list(fix = "T-14-3-1", dry_run = TRUE)))
  })
})

test_that("the amounts have one form; the reason beside another card names the stop button's step", {
  expect_identical(vapply(c(0.2, 0, 0.0042, 12.345), .ai_cost_text, ""), c("USD 0.20", "USD 0.00", "USD 0.0042", "USD 12.35"))
  j <- data.frame(state = "running", waiting = "network", log_dir = "x")
  why <- function(step2) tr(.ai_jobs_can(tempdir(), j, identity, step2 = step2)$why, "ja")
  expect_match(why(TRUE), "止めるには「中止」を", fixed = TRUE)
  expect_match(why(FALSE), "止めるには、手順 2 の「中止」を", fixed = TRUE)
})

test_that("step 3's banner: what is left first (questions, ERROR, WARNING), no number of an old check, nothing when nothing is left", {
  ja <- function(x) tr(x, "ja")
  st <- function(e = 0L, w = 0L) c(ok = 6L, warning = w, error = e, `no answer` = 0L)
  expect_identical(.ai_left_words(1L, st(w = 2L), FALSE, ja, "、"), "答えが要る質問が 1 件、WARNING が 2 件あります。")
  expect_identical(.ai_left_words(0L, st(e = 1L), FALSE, ja, "、"), "ERROR が 1 件あります。")
  expect_identical(.ai_left_words(0L, st(e = 1L, w = 2L), TRUE, ja, "、"),
                   "このチェックの後に下書きが変わりました。もう一度チェックしてください。")
  expect_identical(.ai_left_words(0L, st(), FALSE, ja), "")
})

test_that("step 3's banner in the app: step 4 is the main button only when nothing is left", {
  local_home()
  path <- ai_study()
  ai_drafts_of(path, "demographics-1")
  withr::local_options(tflplanner.ai_drafts = TRUE)
  left <- ""
  local_mocked_bindings(.ai_left_words = function(...) left)
  banner <- function() {
    h <- NULL
    shiny::testServer(server_for("XYZ-1"), {
      session$setInputs(`ai-status_reread` = 1)
      h <<- output$`ai-taken_note`$html
    })
    h
  }
  h <- banner()
  expect_match(h, "btn-sm btn-primary", fixed = TRUE)
  expect_match(h, "alert-info", fixed = TRUE)
  left <- "Left to do first: x."
  h <- banner()
  expect_match(h, "Left to do first: x.", fixed = TRUE)
  expect_match(h, "btn-outline-primary", fixed = TRUE)
  expect_match(h, "To step 4", fixed = TRUE)
})

test_that("6-6-1-2-2: the findings may be given: any screen can send one", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- fix_study()
  writeLines(api_study_cache$good[["T-14-1-1"]], fix_draft(d, "T-14-1-1"))
  local_api_mock(list())
  x <- suppressMessages(tfl_ai_api_start(d, fix = "T-14-1-1", findings = "The footnote is missing.", dry_run = TRUE))
  expect_identical(x$text, "The footnote is missing.")
})
