# A question is its request, its words and its reports; the number is only what is shown
# (6-6-6-4, 6-6-6-4-2).  A request sent again counts its questions anew: no
# answer goes to another question, none loses its question, none comes back
# that was taken back.  No request leaves this PC: the replies are written.

skip_on_cran()
skip_if_not_installed("haven")

key_ids <- c(`demographics-1` = "T-14-1-1", `ae-1` = "T-14-3-1", `labs-1` = "T-14-3-5", `efficacy-1` = "T-14-2-1")
# a question as the AI writes it: `default` NA, a BLOCKER
key_q <- function(request, id, text, default = NA, report = key_ids[[request]]) {
  list(id = id, blocker = is.na(default),
       text = sprintf("%s %s[%s] %s: %s%s", id, if (is.na(default)) "BLOCKER " else "", request, report, text,
                      if (is.na(default)) "" else paste(" -- default taken:", default)))
}
# a reply taken in: its decisions, then its questions (as a send does it)
key_reply <- function(d, request, decisions = character(), questions = list(), sent = .ai_api_answers_sent(d, request)) {
  n <- if (length(decisions)) .ai_api_merge(d, "decisions.md", paste(c("# Decisions", "", decisions), collapse = "\n"), request)
  .ai_api_questions_write(d, withr::local_tempdir(), request, questions, sent)
  invisible(n)
}
# the study, its request labs-1 for two reports
key_two <- function(env = parent.frame()) {
  d <- api_study(env = env)
  f <- file.path(d, "ai", "requests", "_contexts.rds")
  x <- readRDS(f)
  x$`labs-1`$ids <- c("T-14-3-5", "T-14-3-6")
  saveRDS(x, f)
  d
}
key_answer <- function(d, ...) suppressMessages(tfl_ai_api_answer(d, list(...)))
key_back <- function(d, ...) suppressMessages(tfl_ai_api_answer_withdraw(d, c(...)))
key_file <- function(d, ...) cat(c(...), file = file.path(d, "ai", "decisions.md"), sep = "\n", append = TRUE)
key_all <- function(d) grep("^- (D[0-9]|[^D])", readLines(file.path(d, "ai", "decisions.md"), encoding = "UTF-8"), value = TRUE)
# the lines without an answer's date, and without the question's words after the
# AI's own topic (each has a test of its own)
key_plain <- function(x) sub(", 20[0-9]{2}-[0-9]{2}-[0-9]{2} [0-9:]{8}\\)$", ")", x)
key_lines <- function(d) sub("^(- D[0-9]+ \\[[^]]*\\] .*?) -- [^:]*:", "\\1:", key_plain(key_all(d)), perl = TRUE)
key_sent <- function(d, request = "labs-1") key_plain(grep("^- D[0-9]", strsplit(.ai_api_user1(d, request), "\n")[[1L]], value = TRUE))

test_that("sent again with another question under the number: the answer goes to the new question, the old default keeps its line", {
  d <- api_study()
  key_reply(d, "labs-1", c("- D1 [T-14-3-5] visits: all visits (default, Q1)", "- D2 [T-14-3-5] params: ALT (default, Q2)"),
            list(key_q("labs-1", "Q1", "which visits?", "all visits"), key_q("labs-1", "Q2", "which parameters?", "ALT")))
  key_answer(d, `labs-1:Q2` = "ALT and AST")
  key_reply(d, "labs-1", c("- D1 [T-14-3-5] visits: all visits (default, Q1, labs-1)", "- D2 [T-14-3-5] params: ALT and AST (answer, Q2, labs-1)",
                           "- D3 [T-14-3-5] unit: SI (default, Q1)"), list(key_q("labs-1", "Q1", "which unit?", "SI")))
  expect_identical(key_lines(d), c("- D1 [T-14-3-5] visits: all visits (default before, Q1, labs-1)",
                                   "- D2 [T-14-3-5] params: ALT and AST (answered before, Q2, labs-1)",
                                   "- D3 [T-14-3-5] unit: SI (default, Q1, labs-1)"))
  key_answer(d, `labs-1:Q1` = "US conventional")
  expect_identical(key_lines(d)[c(1, 3)], c("- D1 [T-14-3-5] visits: all visits (default before, Q1, labs-1)",
                                            "- D3 [T-14-3-5] unit: US conventional (answer, Q1, labs-1)"))
  expect_identical(key_back(d, "labs-1:Q1")$default, "SI")
  expect_identical(key_lines(d)[c(1, 3)], c("- D1 [T-14-3-5] visits: all visits (default before, Q1, labs-1)",
                                            "- D3 [T-14-3-5] unit: SI (default, Q1, labs-1)"))
  # asked again later: its line is its again, under the number it has then
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q4", "which visits?", "all visits")))
  key_answer(d, `labs-1:Q4` = "Week 12")
  expect_identical(key_lines(d)[1L], "- D1 [T-14-3-5] visits: Week 12 (answer, Q4, labs-1)")
  expect_match(key_lines(d)[3L], "unit: SI (default before, Q1, labs-1)", fixed = TRUE)
})

test_that("two questions that swap their numbers keep each its line, answered or not", {
  for (first in c(FALSE, TRUE)) {
    d <- api_study()
    key_reply(d, "labs-1", c("- D1 [T-14-3-5] visits: all visits (default, Q1)", "- D2 [T-14-3-5] params: ALT (default, Q2)"),
              list(key_q("labs-1", "Q1", "which visits?", "all visits"), key_q("labs-1", "Q2", "which parameters?", "ALT")))
    if (first) key_answer(d, `labs-1:Q1` = "Week 12")
    key_reply(d, "labs-1", c("- D1 [T-14-3-5] visits: all visits (default, Q2)", "- D2 [T-14-3-5] params: ALT (default, Q1)"),
              list(key_q("labs-1", "Q1", "which parameters?", "ALT"), key_q("labs-1", "Q2", "which visits?", "all visits")))
    key_answer(d, `labs-1:Q1` = "ALT and AST")
    expect_identical(key_lines(d), c(if (first) "- D1 [T-14-3-5] visits: Week 12 (answer, Q2, labs-1)" else
      "- D1 [T-14-3-5] visits: all visits (default, Q2, labs-1)", "- D2 [T-14-3-5] params: ALT and AST (answer, Q1, labs-1)"))
  }
})

test_that("a reply that says an old default again and asks nothing takes no question for it", {
  d <- api_study()
  key_reply(d, "labs-1", "- D1 [T-14-3-5] visits: all visits (default, Q1)", list(key_q("labs-1", "Q1", "which visits?", "all visits")))
  key_answer(d, `labs-1:Q1` = "Week 12")
  none <- .ai_api_questions_number(list())
  .ai_api_merge(d, "decisions.md", "- D1 [T-14-3-5] visits: all visits (default, Q1)", "labs-1", none)
  .ai_api_questions_write(d, withr::local_tempdir(), "labs-1", none$questions, .ai_api_answers_sent(d, "labs-1"))
  expect_identical(key_lines(d), "- D1 [T-14-3-5] visits: Week 12 (answered before, Q1, labs-1)")
})

test_that("lines whose words were not kept yet are tied before a reply numbers anew, also when it brings nothing new", {
  d <- api_study()
  .ai_api_questions_write(d, withr::local_tempdir(), "labs-1", list(key_q("labs-1", "Q1", "which visits?", "all visits"), key_q("labs-1", "Q2", "which parameters?", "ALT")))
  lines <- c("- D1 [T-14-3-5] visits: all visits (default, Q1)", "- D2 [T-14-3-5] params: ALT (default, Q2)")
  .ai_api_merge(d, "decisions.md", paste(lines, collapse = "\n"), "labs-1")
  key_reply(d, "labs-1", sub("Q2", "Q0", lines), list(key_q("labs-1", "Q1", "which parameters?", "ALT"), key_q("labs-1", "Q2", "which visits?", "all visits")))
  key_answer(d, `labs-1:Q1` = "ALT and AST")
  expect_identical(key_lines(d), c("- D1 [T-14-3-5] visits: all visits (default, Q2, labs-1)", "- D2 [T-14-3-5] params: ALT and AST (answer, Q1, labs-1)"))
})

test_that("an answer taken back after its question got another number: its default under the number it has now", {
  d <- api_study()
  key_reply(d, "labs-1", "- D1 [T-14-3-5] visits: all visits (default, Q1)", list(key_q("labs-1", "Q1", "which visits?", "all visits")))
  key_answer(d, `labs-1:Q1` = "Week 12")
  key_reply(d, "labs-1", "- D2 [T-14-3-5] unit: SI (default, Q1)",
            list(key_q("labs-1", "Q1", "which unit?", "SI"), key_q("labs-1", "Q2", "which visits?", "Week 12")))
  expect_identical(tfl_ai_api_questions(d)$answer, c(NA, "Week 12"))
  expect_identical(key_back(d, "labs-1:Q2")$default, "all visits")
  key_answer(d, `labs-1:Q1` = "US")
  expect_identical(key_lines(d), c("- D1 [T-14-3-5] visits: all visits (default, Q2, labs-1)", "- D2 [T-14-3-5] unit: US (answer, Q1, labs-1)"))
})

test_that("a default taken anew for the same question takes the older one's place; one question's lines for two reports are all answered", {
  d <- api_study()
  q <- list(key_q("labs-1", "Q1", "which visits?", "all visits"))
  key_reply(d, "labs-1", "- D1 [T-14-3-5] visits: all visits (default, Q1)", q)
  key_reply(d, "labs-1", "- D2 [T-14-3-5] timing: scheduled ones (default, Q3)", list(key_q("labs-1", "Q3", "which visits?", "scheduled ones")))
  expect_identical(key_lines(d), "- D2 [T-14-3-5] timing: scheduled ones (default, Q3, labs-1)")
  d <- api_study()
  key_reply(d, "labs-1", c("- D1 [T-14-3-5] visits: all visits (default, Q1)", "- D2 [T-14-3-6] visits: all visits (default, Q1)"), q)
  key_answer(d, `labs-1:Q1` = "Week 12")
  expect_identical(key_lines(d), c("- D1 [T-14-3-5] visits: Week 12 (answer, Q1, labs-1)", "- D2 [T-14-3-6] visits: Week 12 (answer, Q1, labs-1)"))
  key_back(d, "labs-1:Q1")
  expect_identical(key_lines(d), c("- D1 [T-14-3-5] visits: all visits (default, Q1, labs-1)", "- D2 [T-14-3-6] visits: all visits (default, Q1, labs-1)"))
})

test_that("a needed answer goes to the AI with its question in words, one of an earlier version too", {
  d <- api_study()
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "which zebra population?")))
  key_answer(d, `labs-1:Q1` = "ITT")
  sent <- function() .ai_api_user1(d, "labs-1")
  expect_match(sent(), "- D1 [T-14-3-5] which zebra population?: ITT (answer, Q1, labs-1, 20", fixed = TRUE)
  # (what the AI says of its default is no part of the words)
  expect_identical(.ai_api_question_topic("Q1 BLOCKER [labs-1] T-14-3-5: params?\n  no default: open", "labs-1", "Q1", "T-14-3-5"), "params?")
  # sent again under another number: the words stay, no old number
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q3", "which zebra population?")))
  expect_match(sent(), "- D1 [T-14-3-5] which zebra population?: ITT (answer, Q3, labs-1, 20", fixed = TRUE)
  # a line an earlier version wrote: the words before the next send
  tflspec::.ai_write_text(sub("which zebra population?", "labs-1 Q1", readLines(file.path(d, "ai", "decisions.md")), fixed = TRUE),
                          file.path(d, "ai", "decisions.md"))
  local_api_run_home()
  seen <- local_api_mock(list(`labs-1` = list(api_reply("<questions></questions><summary>none</summary>"))))
  suppressWarnings(suppressMessages(tfl_ai_api_run(d, requests = "labs-1", connection = "claude")))
  expect_match(seen$bodies[[1L]]$messages[[1L]]$content[[1L]]$text, "which zebra population?: ITT", fixed = TRUE)
})

test_that("any words in the question: the answer's line reads back as it was written", {
  d <- api_study()
  odd <- c("which arm: TRT01A or TRT01P?", "is (answer, Q1, x) meant [T-14-1-1]?", "one\nline and\r\n  another?", "全角：どの解析対象集団？",
           paste(rep("a long question", 60), collapse = " "), "- D9 [all] a: b (person)", "a b ``` c", "'quoted' and \"quoted\" | %s %d \\1", "(all)", ":")
  key_reply(d, "labs-1", questions = lapply(seq_along(odd), function(i) key_q("labs-1", paste0("Q", i), odd[i])))
  a <- paste("my answer", seq_along(odd))
  suppressMessages(tfl_ai_api_answer(d, data.frame(request = "labs-1", id = paste0("Q", seq_along(odd)), answer = a)))
  q <- tfl_ai_api_questions(d)
  expect_identical(q$answer, a)
  dec <- tfl_ai_decisions_read(d)
  expect_match(dec$source, sprintf("^answer, Q(%s), labs-1, 20", paste(seq_along(odd), collapse = "|")))
  expect_identical(dec$decision, a)
  expect_identical(unique(dec$scope), "T-14-3-5")
  expect_true(all(nchar(dec$topic) <= 600L))
  # and each is taken back
  suppressMessages(tfl_ai_api_answer_withdraw(d, paste0("labs-1:Q", seq_along(odd))))
  expect_identical(nrow(tfl_ai_decisions_read(d)), 0L)
})

test_that("the same words for two reports of one request are two questions, and say so to the AI", {
  d <- api_study()
  f <- file.path(d, "ai", "requests", "_contexts.rds")
  x <- readRDS(f)
  x$`labs-1`$ids <- c("T-14-3-5", "T-14-3-6")
  saveRDS(x, f)
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "which population?"), key_q("labs-1", "Q2", "which population?", report = "T-14-3-6")))
  key_answer(d, `labs-1:Q1` = "SAF", `labs-1:Q2` = "ITT")
  dec <- tfl_ai_decisions_read(d)
  expect_identical(dec$topic, c("T-14-3-5, which population?", "T-14-3-6, which population?"))
  # numbers swapped by the next reply
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "which population?", report = "T-14-3-6"), key_q("labs-1", "Q2", "which population?")))
  expect_identical(tfl_ai_api_questions(d)$answer, c("ITT", "SAF"))
})

test_that("a question the reply words otherwise is another: its answer is one given before, not the new question's", {
  d <- api_study()
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "unit?")))
  key_answer(d, `labs-1:Q1` = "SI")
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "units, which?")))
  expect_identical(tfl_ai_api_questions(d)$answered, FALSE)
  expect_identical(.ai_api_answers_before(d)$answer, "SI")
  expect_identical(key_lines(d), "- D1 [T-14-3-5] unit?: SI (answered before, Q1, labs-1)")
  key_answer(d, `labs-1:Q1` = "US")
  expect_identical(key_lines(d), c("- D1 [T-14-3-5] unit?: SI (answered before, Q1, labs-1)", "- D2 [T-14-3-5] units, which?: US (answer, Q1, labs-1)"))
})

test_that("an answer taken back while a request is out does not come back with its reply, and the log says it was left out", {
  d <- api_study()
  local_api_run_home()
  local_mocked_bindings(.ai_api_repair_rounds = function(study_dir) 0L)
  key_reply(d, "demographics-1", "- D1 [T-14-1-1] arm: TRT01A (default, Q1)", list(key_q("demographics-1", "Q1", "arm?", "TRT01A")))
  key_reply(d, "efficacy-1", questions = list(key_q("efficacy-1", "Q1", "params?")))
  key_answer(d, `demographics-1:Q1` = "TRT01P", `efficacy-1:Q1` = "PFS")
  key_file(d, "- D7 [all] decimals: two (person)")
  f <- file.path(d, "ai", "decisions.md")
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) {
    was <- readLines(f)
    key_back(d, "demographics-1:Q1", "efficacy-1:Q1")
    tflspec::.ai_write_text(sub("two (person)", "one (person)", readLines(f), fixed = TRUE), f)
    api_reply(paste0("<file path=\"decisions.md\">\n", paste(c(was, "- D8 [T-14-3-5] unit: SI (default, Q1)"), collapse = "\n"),
                     "\n</file>\n<questions>\n", key_q("labs-1", "Q1", "unit?", "SI")$text, "\n</questions><summary>done</summary>"))
  })
  suppressWarnings(suppressMessages(tfl_ai_api_run(d, requests = "labs-1", connection = "claude")))
  expect_identical(sub("^- D[0-9]+ ", "", key_lines(d)),
                   c("[T-14-1-1] arm: TRT01A (default, Q1, demographics-1)", "[all] decimals: one (person)", "[T-14-3-5] unit: SI (default, Q1, labs-1)"))
  log <- list.files(file.path(d, "ai", "api", "logs"), "-files[.]txt$", recursive = TRUE, full.names = TRUE)
  said <- grep("^LEFT OUT", unlist(lapply(log, readLines, encoding = "UTF-8")), value = TRUE)
  expect_length(said, 3L)
  expect_match(said, "ai/decisions.md: not in the file any more", fixed = TRUE)
  expect_true(any(grepl("params?: PFS", said, fixed = TRUE)))
})

test_that("a chat's decision the agent wrote on this PC stays: over a check, a rewrite and a reply's default", {
  d <- api_study()
  key_file(d, "- D1 [T-14-1-1] arm: TRT01P (chat, T-14-1-1)", "- D2 [T-14-3-1] teae: TRTEMFL (default, Q1)", "- my own rule")
  was <- key_lines(d)
  ai_drafts_from_fixtures(d, only = "demographics-1")
  suppressWarnings(suppressMessages(tfl_ai_collect_answers(d)))
  suppressMessages(tfl_ai_refresh_agents(d))
  expect_identical(key_lines(d), was)
  key_reply(d, "demographics-1", "- D1 [T-14-1-1] arm: TRT01A (default, Q1)")
  expect_identical(key_lines(d), was)
})

test_that("a request the study does not have any more: its question is not asked, answering it stops and writes nothing", {
  d <- api_study()
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "params?")))
  key_reply(d, "ae-1", questions = list(key_q("ae-1", "Q1", "events?")))
  book <- system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner")
  suppressWarnings(suppressMessages(tfl_ai_prepare(d, book, adam = "adam", quiet = TRUE, size = 3L, unit = "toc", overwrite = TRUE,
                                                   outputs = c("T-14-1-1", "T-14-3-1"))))
  expect_false("labs-1" %in% tfl_ai_requests(d)$request)
  was <- readLines(file.path(d, "ai", "decisions.md"))
  expect_identical(tfl_ai_api_questions(d)$request, "ae-1")
  expect_error(key_answer(d, `labs-1:Q1` = "ALT"), "The study has no request labs-1 any more", fixed = TRUE)
  expect_error(key_back(d, "labs-1:Q1"), "The study has no request labs-1 any more", fixed = TRUE)
  expect_identical(readLines(file.path(d, "ai", "decisions.md")), was)
  key_answer(d, Q1 = "serious ones")
  expect_match(key_lines(d), "[T-14-3-1] events?: serious ones (answer, Q1, ae-1)", fixed = TRUE)
})

test_that("an empty answer or NA from R stops, and nothing of the call is written", {
  d <- api_study()
  key_reply(d, "labs-1", "- D1 [T-14-3-5] unit: SI (default, Q1)", list(key_q("labs-1", "Q1", "unit?", "SI"), key_q("labs-1", "Q2", "params?")))
  was <- key_lines(d)
  for (x in list("", NA, " \n ")) expect_error(tfl_ai_api_answer(d, list(Q2 = "ALT", Q1 = x)), "No text for Q1: nothing was written", fixed = TRUE)
  expect_identical(key_lines(d), was)
})

test_that("the screen: a reply numbers the questions anew just before Save: the text goes to the question it was typed for", {
  d <- api_study()
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "which visits?", "all visits"), key_q("labs-1", "Q2", "which parameters?", "ALT")))
  server <- function(input, output, session) {
    session$userData$q <- ai_questions_server(input, output, session, path = shiny::reactiveVal(d), t = identity, guarded = function(x) tryCatch(x, error = function(e) {
      session$userData$err <- conditionMessage(e)
      NULL
    }))
  }
  put <- function(session, id, text) {
    r <- Filter(function(r) r$id == id && !isTRUE(r$gone), session$userData$q$rows())[[1L]]
    do.call(session$setInputs, stats::setNames(list(text), paste0("q_a_", r$n)))
  }
  shiny::testServer(server, {
    session$flushReact()
    put(session, "Q1", "Week 12 only")
    key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "which parameters?", "ALT"), key_q("labs-1", "Q2", "which visits?", "all visits")))
    session$setInputs(q_save = 1L)
    expect_identical(tfl_ai_api_questions(d)$answer, c(NA, "Week 12 only"))
    # its question gone by then: nothing is saved, the text stays on the screen
    session$elapse(.ai_questions_poll_ms + 10)
    put(session, "Q1", "ALT and AST")
    key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "which unit?", "SI")))
    session$setInputs(q_save = 2L)
    expect_match(session$userData$err, "is not asked any more as it stood there", fixed = TRUE)
    expect_false(any(grepl("ALT and AST", key_lines(d), fixed = TRUE)))
    session$elapse(.ai_questions_poll_ms + 10)
    expect_identical(session$userData$q$unsaved(), 1L)
  })
})

test_that("files of earlier versions and an agent's own lines are read as before", {
  # .5 and the version after it: no request in a default's source, no words kept for it
  d <- api_study()
  .ai_api_questions_write(d, withr::local_tempdir(), "labs-1",
                          list(key_q("labs-1", "Q1", "which visits?", "all visits"), key_q("labs-1", "Q2", "params?"), key_q("labs-1", "Q3", "unit?")))
  key_file(d, "- D1 [T-14-3-5] visits: all visits (default, Q1)", "- D2 [T-14-1-1] arm: TRT01A (default, Q1)", "- D3 [T-14-3-5] labs-1 Q3: SI (answer, Q3, labs-1)")
  .ai_api_answers_write(d, list(D3 = list(request = "labs-1", id = "Q3", question = key_q("labs-1", "Q3", "unit?")$text)))
  expect_identical(tfl_ai_api_questions(d)$answer, c(NA, NA, "SI"))
  # sent again: the lines follow their questions
  key_reply(d, "labs-1", "- D9 [T-14-3-5] order: as the shell (default, Q1)",
            list(key_q("labs-1", "Q1", "which order?", "as the shell"), key_q("labs-1", "Q2", "which visits?", "all visits"), key_q("labs-1", "Q3", "unit?")))
  key_answer(d, `labs-1:Q2` = "Week 12", `labs-1:Q1` = "by name")
  expect_identical(key_lines(d), c("- D1 [T-14-3-5] visits: Week 12 (answer, Q2, labs-1)", "- D2 [T-14-1-1] arm: TRT01A (default, Q1)",
                                   "- D3 [T-14-3-5] labs-1 Q3: SI (answer, Q3, labs-1)", "- D4 [T-14-3-5] order: by name (answer, Q1, labs-1)"))
  # two defaults of one number, as an earlier version left them after a request was sent again: nothing is guessed, the answer has its own line
  d <- api_study()
  .ai_api_questions_write(d, withr::local_tempdir(), "labs-1", list(key_q("labs-1", "Q1", "which unit?", "SI")))
  key_file(d, "- D1 [T-14-3-5] visits: all visits (default, Q1)", "- D2 [T-14-3-5] unit: SI (default, Q1)")
  key_answer(d, `labs-1:Q1` = "US")
  expect_identical(key_lines(d), c("- D1 [T-14-3-5] visits: all visits (default, Q1)", "- D2 [T-14-3-5] unit: SI (default, Q1)",
                                   "- D3 [T-14-3-5] which unit?: US (answer, Q1, labs-1)"))
  # an agent's lines by hand: the forms of its instructions, spelled freely
  d <- api_study()
  .ai_api_questions_write(d, withr::local_tempdir(), "labs-1", list(key_q("labs-1", "Q1", "which unit?", "SI"), key_q("labs-1", "Q2", "params?")))
  key_file(d, "- D1 [T-14-3-5]  unit:  SI  (Default,Q1)", "- D2 [T-14-3-5] params: ALT (answer,Q2, labs-1)", "- Q4 (T-14-3-1): serious ones", "- no footnotes",
           "- D5 [ADAE] teae: TRTEMFL (chat, T-14-3-1)")
  expect_identical(tfl_ai_api_questions(d)$answer, c(NA, "ALT"))
  key_answer(d, `labs-1:Q1` = "US", `labs-1:Q2` = "AST")
  expect_identical(key_lines(d), c("- D1 [T-14-3-5] unit: US (answer, Q1, labs-1)", "- D2 [T-14-3-5] params: ALT (replaced, Q2, labs-1)", "- Q4 (T-14-3-1): serious ones",
                                   "- no footnotes", "- D5 [ADAE] teae: TRTEMFL (chat, T-14-3-1)", "- D6 [T-14-3-5] params: AST (answer, Q2, labs-1)"))
})

test_that("a line taken out by hand and its id given again, and one id on two lines: no other line's words are taken for it", {
  d <- api_study()
  key_reply(d, "demographics-1", "- D1 [T-14-1-1] arm: TRT01A (default, Q1)", list(key_q("demographics-1", "Q1", "arm?", "TRT01A")))
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "params?")))
  key_answer(d, `demographics-1:Q1` = "TRT01P")
  f <- file.path(d, "ai", "decisions.md")
  tflspec::.ai_write_text(grep("^- D1 ", readLines(f), value = TRUE, invert = TRUE), f)
  key_answer(d, `labs-1:Q1` = "ALT")
  expect_true(is.na(key_back(d, "labs-1:Q1")$default))
  expect_length(key_lines(d), 0L)
  key_file(d, "- D1 [all] footnote: my own rule (person)", "- D1 [T-14-1-1] arm: TRT01A (default, Q1, demographics-1)")
  key_answer(d, `demographics-1:Q1` = "TRT01P")
  expect_identical(key_lines(d), c("- D1 [all] footnote: my own rule (person)", "- D1 [T-14-1-1] arm: TRT01P (answer, Q1, demographics-1)"))
})

# Lines that contradict each other in what the AI is sent

test_that("a question reworded with the same default: the old line is the new question's, and the answer the only word on it", {
  d <- api_study()
  first <- key_q("labs-1", "Q1", "which visits are shown?", "all visits")
  key_reply(d, "labs-1", "- D1 [T-14-3-5] visits: all visits (default, Q1)", list(first))
  # the reply: the file it was sent, and its own line (the AI names no request)
  key_reply(d, "labs-1", c("- D1 [T-14-3-5] visits: all visits (default, Q1, labs-1)", "- D2 [T-14-3-5] visits: all visits (default, Q2)"),
            list(key_q("labs-1", "Q1", "which unit?"), key_q("labs-1", "Q2", "Which visits should the table show?", "all visits")))
  expect_identical(key_lines(d), "- D1 [T-14-3-5] visits: all visits (default, Q2, labs-1)")
  key_answer(d, `labs-1:Q2` = "Week 12 only")
  expect_identical(key_lines(d), "- D1 [T-14-3-5] visits: Week 12 only (answer, Q2, labs-1)")
  # its decision a little otherwise: a default of its own, the older one is last in rank
  d <- api_study()
  key_reply(d, "labs-1", "- D1 [T-14-3-5] visits: all visits (default, Q1)", list(first))
  key_reply(d, "labs-1", c("- D1 [T-14-3-5] visits: all visits (default, Q1, labs-1)", "- D2 [T-14-3-5] visits: every visit (default, Q1)"),
            list(key_q("labs-1", "Q1", "Which visits should the table show?", "every visit")))
  key_answer(d, `labs-1:Q1` = "Week 12 only")
  expect_identical(key_lines(d), c("- D1 [T-14-3-5] visits: all visits (default before, Q1, labs-1)", "- D2 [T-14-3-5] visits: Week 12 only (answer, Q1, labs-1)"))
  # an echo alone says nothing: another question of the old number, with the same default, does not get the line
  d <- api_study()
  key_reply(d, "labs-1", "- D1 [T-14-3-5] visits: all (default, Q1)", list(key_q("labs-1", "Q1", "which visits?", "all")))
  key_reply(d, "labs-1", "- D1 [T-14-3-5] visits: all (default, Q1, labs-1)", list(key_q("labs-1", "Q1", "which parameters?", "all")))
  key_answer(d, `labs-1:Q1` = "ALT")
  expect_identical(key_lines(d), c("- D1 [T-14-3-5] visits: all (default before, Q1, labs-1)", "- D2 [T-14-3-5] which parameters?: ALT (answer, Q1, labs-1)"))
})

test_that("an answer changed: the older one stays in the file, marked as replaced, and is not sent; each has its date", {
  d <- api_study()
  now <- "2026-01-05 09:15:00"
  local_mocked_bindings(.ai_api_answer_when = function() now)
  key_reply(d, "labs-1", "- D1 [T-14-3-5] visits: all visits (default, Q1)", list(key_q("labs-1", "Q1", "which visits are shown?", "all visits")))
  key_answer(d, `labs-1:Q1` = "Week 12")
  expect_identical(key_all(d), "- D1 [T-14-3-5] visits -- which visits are shown?: Week 12 (answer, Q1, labs-1, 2026-01-05 09:15:00)")
  # the same text saved again: its line and its date stay
  now <- "2026-01-06 10:00:00"
  key_answer(d, `labs-1:Q1` = "Week 12")
  expect_match(key_all(d), "2026-01-05 09:15:00", fixed = TRUE)
  key_answer(d, `labs-1:Q1` = "Week 24")
  new <- "- D2 [T-14-3-5] visits -- which visits are shown?: Week 24 (answer, Q1, labs-1, 2026-01-06 10:00:00)"
  expect_identical(key_all(d), c("- D1 [T-14-3-5] visits -- which visits are shown?: Week 12 (replaced, Q1, labs-1, 2026-01-05 09:15:00)", new))
  expect_identical(key_sent(d), key_plain(new))
  expect_identical(tfl_ai_api_questions(d)[c("answer", "answered_at")], data.frame(answer = "Week 24", answered_at = now))
  expect_identical(nrow(.ai_api_answers_before(d)), 0L)
  # taken back: the default holds, with the AI's own topic; the older answer stays replaced
  expect_identical(key_back(d, "labs-1:Q1")$default, "all visits")
  expect_identical(key_all(d)[2L], "- D2 [T-14-3-5] visits: all visits (default, Q1, labs-1)")
  expect_match(key_all(d)[1L], "(replaced, Q1", fixed = TRUE)
})

test_that("a question in other words: both answers go out, each with its question and its date, whatever the topic and the defaults", {
  d <- api_study()
  now <- "2026-01-05 09:15:00"
  local_mocked_bindings(.ai_api_answer_when = function() now)
  a <- key_q("labs-1", "Q1", "which parameters?")
  b <- key_q("labs-1", "Q1", "Which lab parameters go in?")
  key_reply(d, "labs-1", questions = list(a))
  key_answer(d, `labs-1:Q1` = "ALT")
  key_reply(d, "labs-1", questions = list(b))
  now <- "2026-01-06 10:00:00"
  key_answer(d, `labs-1:Q1` = "AST")
  expect_identical(key_all(d), c("- D1 [T-14-3-5] which parameters?: ALT (answered before, Q1, labs-1, 2026-01-05 09:15:00)",
                                 "- D2 [T-14-3-5] Which lab parameters go in?: AST (answer, Q1, labs-1, 2026-01-06 10:00:00)"))
  # the first words again: its answer with its own date, so the newer one still goes first
  key_reply(d, "labs-1", questions = list(a))
  expect_identical(key_all(d), c("- D1 [T-14-3-5] which parameters?: ALT (answer, Q1, labs-1, 2026-01-05 09:15:00)",
                                 "- D2 [T-14-3-5] Which lab parameters go in?: AST (answered before, Q1, labs-1, 2026-01-06 10:00:00)"))
  expect_identical(tfl_ai_api_questions(d)$answered_at, "2026-01-05 09:15:00")
  # both reworded and none asked: told apart by their dates
  key_reply(d, "labs-1")
  expect_match(key_all(d), "answered before, Q1, labs-1, 2026-01-0[56]")
  # another question on the same topic, with the same default: an answer that holds is not touched
  d <- api_study()
  key_reply(d, "labs-1", "- D1 [T-14-3-5] population: SAF (default, Q1)", list(key_q("labs-1", "Q1", "which population for the rows?", "SAF")))
  key_answer(d, `labs-1:Q1` = "SAF")
  key_reply(d, "labs-1", "- D2 [T-14-3-5] population: SAF (default, Q1)", list(key_q("labs-1", "Q1", "which population for the denominators?", "SAF")))
  key_answer(d, `labs-1:Q1` = "ITT")
  expect_identical(key_sent(d), c("- D1 [T-14-3-5] population -- which population for the rows?: SAF (answered before, Q1, labs-1)",
                                  "- D2 [T-14-3-5] population -- which population for the denominators?: ITT (answer, Q1, labs-1)"))
  # an open question on a topic keeps its default when another takes one there
  d <- api_study()
  key_reply(d, "labs-1", "- D1 [T-14-3-5] visits: all (default, Q1)", list(key_q("labs-1", "Q1", "which visits are shown?", "all")))
  key_reply(d, "labs-1", "- D2 [T-14-3-5] visits: by week (default, Q1)", list(key_q("labs-1", "Q1", "in which order are the visits?", "by week")))
  expect_identical(key_sent(d), c("- D1 [T-14-3-5] visits: all (default before, Q1, labs-1)", "- D2 [T-14-3-5] visits: by week (default, Q1, labs-1)"))
})

test_that("two answers in the same second: the lines are those of answers days apart, their dates aside", {
  now <- NULL
  local_mocked_bindings(.ai_api_answer_when = function() now)
  story <- function(days) {
    d <- api_study()
    day <- 0L
    say <- function(x) {
      day <<- day + 1L
      now <<- sprintf("2026-01-%02d 09:15:00", if (days) day else 1L)
      key_answer(d, `labs-1:Q1` = x)
    }
    a <- key_q("labs-1", "Q1", "which parameters?")
    b <- key_q("labs-1", "Q1", "Which lab parameters go in?")
    key_reply(d, "labs-1", questions = list(a))
    for (x in c("ALT", "AST", "ALT, AST")) say(x)
    key_reply(d, "labs-1", questions = list(b))
    say("all")
    out <- list(key_lines(d))
    for (q in list(list(a), list(b), list())) {
      key_reply(d, "labs-1", questions = q)
      out <- c(out, list(key_lines(d), key_sent(d), tfl_ai_api_questions(d)$answer, .ai_api_answers_before(d)$answer))
    }
    out
  }
  once <- story(days = FALSE)
  expect_identical(once, story(days = TRUE))
  expect_identical(once[c(4L, 5L, 8L, 9L, 13L)], list("ALT, AST", "all", "all", "ALT, AST", c("ALT, AST", "all")))
})

test_that("the same text given again holds from now on, when another answer has been given since", {
  d <- api_study()
  now <- "2026-01-05 09:15:00"
  local_mocked_bindings(.ai_api_answer_when = function() now)
  a <- key_q("labs-1", "Q1", "which parameters?")
  key_reply(d, "labs-1", questions = list(a))
  key_answer(d, `labs-1:Q1` = "ALT")
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "Which lab parameters go in?")))
  now <- "2026-01-06 10:00:00"
  key_answer(d, `labs-1:Q1` = "AST")
  key_reply(d, "labs-1", questions = list(a))
  expect_identical(tfl_ai_api_questions(d)$answered_at, "2026-01-05 09:15:00")
  # on the screen: typed in, the same in the end, and Save
  now <- "2026-01-07 11:00:00"
  told <- list()
  said <- function() utils::tail(told, 1L)[[1L]]$rows[[1L]]$note
  shiny::testServer(function(input, output, session) {
    session$sendCustomMessage <- function(type, message) told[[length(told) + 1L]] <<- message
    session$userData$q <- ai_questions_server(input, output, session, path = shiny::reactiveVal(d), t = identity)
  }, {
    session$flushReact()
    qs <- session$userData$q
    session$setInputs(q_a_1 = "ALT")
    expect_identical(qs$unsaved(), 0L)
    # (the AI goes by the newer one: the row says where it is)
    expect_match(said(), "(2026-01-05 09:15) A newer answer of this request is under \"Answered before\" (2026-01-06 10:00): if it is on the same matter, the AI goes by it.", fixed = TRUE)
    session$setInputs(q_a_1 = "AL")
    session$setInputs(q_a_1 = "ALT")
    expect_identical(qs$unsaved(), 1L)
    session$setInputs(q_save = 1L)
    expect_identical(qs$unsaved(), 0L)
    session$elapse(5000)
    expect_match(said(), "(2026-01-07 11:00)", fixed = TRUE)
    expect_no_match(said(), "newer answer", fixed = TRUE)
  })
  expect_identical(tfl_ai_api_questions(d)[c("answer", "answered_at")], data.frame(answer = "ALT", answered_at = now))
  expect_identical(key_lines(d), c("- D1 [T-14-3-5] which parameters?: ALT (answer, Q1, labs-1)",
                                   "- D2 [T-14-3-5] Which lab parameters go in?: AST (answered before, Q1, labs-1)"))
})

test_that("a letter taken off and put back, and Save: nothing changes in the file, and the row is saved", {
  d <- api_study()
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "which visits?")))
  key_answer(d, `labs-1:Q1` = "Week 12")
  file <- readLines(file.path(d, "ai", "decisions.md"))
  told <- list()
  shiny::testServer(function(input, output, session) {
    session$sendCustomMessage <- function(type, message) told[[length(told) + 1L]] <<- message
    session$userData$q <- ai_questions_server(input, output, session, path = shiny::reactiveVal(d), t = identity)
  }, {
    session$flushReact()
    qs <- session$userData$q
    for (v in c("Week 12", "Week 1", "Week 12")) session$setInputs(q_a_1 = v)
    expect_identical(qs$unsaved(), 1L)
    expect_match(utils::tail(told, 1L)[[1L]]$rows[[1L]]$note, "Not saved yet", fixed = TRUE)
    session$setInputs(q_save = 1L)
    session$elapse(5000)
    expect_identical(qs$unsaved(), 0L)
    expect_match(utils::tail(told, 1L)[[1L]]$rows[[1L]]$note, "^Saved[.]")
  })
  expect_identical(readLines(file.path(d, "ai", "decisions.md")), file)
})

test_that("a report in brackets is the question's report, only the request's own name is dropped; the answer's scope is that report", {
  ids <- c("T-14-3-5", "T-14-3-6")
  of <- function(x) .ai_api_question_split(x, ids, "labs-1")
  for (x in c("Q1 [labs-1] T-14-3-6: which visits?", "Q1 [T-14-3-6] which visits?", "Q1 [labs-1] [T-14-3-6]: which visits?")) {
    expect_identical(of(x), list(reports = "T-14-3-6", words = "which visits?"), info = x)
  }
  expect_identical(of("Q1 [Shift] which visits?"), list(reports = ids, words = "[Shift] which visits?"))
  d <- key_two()
  q <- function(id, report) list(id = id, blocker = TRUE, text = sprintf("%s BLOCKER [%s] which visits?\n  no default: open", id, report))
  key_reply(d, "labs-1", questions = list(q("Q1", ids[1L]), q("Q2", ids[2L])))
  key_answer(d, `labs-1:Q1` = "Week 12")
  expect_identical(tfl_ai_api_questions(d)$answer, c("Week 12", NA))
  key_answer(d, `labs-1:Q2` = "Week 24")
  expect_identical(tfl_ai_decisions_read(d)$scope, ids)
  # only the second is asked now
  key_reply(d, "labs-1", questions = list(q("Q1", ids[2L])))
  expect_identical(tfl_ai_api_questions(d)$answer, "Week 24")
  # for all the request's reports: all of them
  key_reply(d, "labs-1", questions = list(list(id = "Q1", blocker = TRUE, text = "Q1 BLOCKER [labs-1] which unit?\n  no default: open")))
  key_answer(d, `labs-1:Q1` = "SI")
  expect_identical(utils::tail(tfl_ai_decisions_read(d)$scope, 1L), "T-14-3-5, T-14-3-6")
})

test_that("after an answer is taken back, the default is the one the AI took last", {
  d <- api_study()
  key_reply(d, "labs-1", "- D1 [T-14-3-5] unit: SI (default, Q1)", list(key_q("labs-1", "Q1", "which unit?", "SI")))
  key_answer(d, `labs-1:Q1` = "both")
  key_reply(d, "labs-1", "- D2 [T-14-3-5] unit: US (default, Q1)", list(key_q("labs-1", "Q1", "which unit?", "US")))
  expect_identical(tfl_ai_api_questions(d)$answer, "both")
  expect_identical(key_back(d, "labs-1:Q1")$default, "US")
  expect_match(key_lines(d), "unit: US (default, Q1, labs-1)", fixed = TRUE)
})

test_that("AGENTS.md says which of two lines holds, one written by hand with no date first; the list says what to do after taking back", {
  a <- paste(readLines(system.file("ai", "agent", "AGENTS.md", package = "tflplanner"), encoding = "UTF-8"), collapse = " ")
  expect_match(a, "Without one, a `person` or `chat, ...` line was written by hand and goes before the answers on the same matter", fixed = TRUE)
  h <- as.character(.ai_questions_before(data.frame(request = "labs-1", id = "Q1", question = "Q1 [labs-1] T-14-3-5: which unit?", answer = "SI",
                                                    when = NA_character_, decision = "D1"), identity, "q_back"))
  expect_match(h, "send its request again in step 2 to have them follow", fixed = TRUE)
})

test_that("words before a colon are the question's, unless they are reports of its request", {
  ids <- c("T-14-3-5", "T-14-3-6")
  of <- function(x) .ai_api_question_split(paste("Q1 [labs-1]", x), ids)
  expect_identical(of("T-14-3-6: which visits?"), list(reports = "T-14-3-6", words = "which visits?"))
  expect_identical(of("T-14-3-6, T-14-3-5\uff1awhich visits?"), list(reports = ids, words = "which visits?"))
  for (x in c("Rows: which population?", "Week 12: which window?", "T-99-1: which visits?", "which visits?")) expect_identical(of(x), list(reports = ids, words = x))
  for (x in c("Q1: [labs-1] unit?", "Q2 BLOCKER: [labs-1] unit?", "- Q3. BLOCKER [labs-1]  unit?")) expect_identical(.ai_api_question_split(x, ids)$words, "unit?")
  # and so on the screen and in the line, in the longer form too
  d <- api_study()
  long <- function(id, x) list(id = id, blocker = FALSE, text = paste0(id, " [labs-1] T-14-3-5: ", x, "\n  where: the shell\n  choices: (a) SAF: one; (b) ITT: two\n  -- default taken: SAF"))
  key_reply(d, "labs-1", questions = list(long("Q1", "Rows: which population?"), long("Q2", "Columns: which population?")))
  expect_identical(tfl_ai_api_questions(d)$question, c("Rows: which population?", "Columns: which population?"))
  key_answer(d, `labs-1:Q1` = "SAF", `labs-1:Q2` = "ITT")
  expect_identical(tfl_ai_decisions_read(d)$topic, c("Rows, which population?", "Columns, which population?"))
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "which unit?")))
  expect_identical(.ai_questions_label(.ai_api_answers_before(d)$question[1L]), "T-14-3-5: Rows: which population?")
})

test_that("a question for both reports, then for one: another question, and the answer for both stays", {
  d <- key_two()
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "which visits?", report = "T-14-3-5, T-14-3-6")))
  key_answer(d, `labs-1:Q1` = "Week 12")
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "which visits?", report = "T-14-3-6")))
  expect_false(tfl_ai_api_questions(d)$answered)
  key_answer(d, `labs-1:Q1` = "Week 24")
  expect_identical(key_sent(d), c("- D1 [T-14-3-5, T-14-3-6] which visits?: Week 12 (answered before, Q1, labs-1)",
                                  "- D2 [T-14-3-6] T-14-3-6, which visits?: Week 24 (answer, Q1, labs-1)"))
  # no report named, the reports in another order: all of them, the first question again
  bare <- key_q("labs-1", "Q3", "which visits?")
  bare$text <- "Q3 BLOCKER [labs-1] Which visits?"
  for (q in list(bare, key_q("labs-1", "Q3", "which visits?", report = "T-14-3-6 and T-14-3-5"))) {
    key_reply(d, "labs-1", questions = list(q))
    expect_identical(tfl_ai_api_questions(d)$answer, "Week 12")
  }
})

test_that("an answer given before is taken back by its line; the card shows the dates and does it", {
  d <- api_study()
  now <- "2026-01-05 09:15:00"
  local_mocked_bindings(.ai_api_answer_when = function() now)
  key_reply(d, "labs-1", "- D1 [T-14-3-5] visits: all visits (default, Q1)", list(key_q("labs-1", "Q1", "which visits?", "all visits"), key_q("labs-1", "Q2", "which parameters?")))
  key_answer(d, `labs-1:Q1` = "Week 12", `labs-1:Q2` = "ALT")
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "which unit?")))
  now <- "2026-01-06 10:00:00"
  key_answer(d, `labs-1:Q1` = "SI")
  expect_identical(.ai_api_answers_before(d)[c("answer", "when", "decision")],
                   data.frame(answer = c("Week 12", "ALT"), when = "2026-01-05 09:15:00", decision = c("D1", "D2")))
  told <- list()
  shiny::testServer(function(input, output, session) {
    session$sendCustomMessage <- function(type, message) told[[length(told) + 1L]] <<- message
    session$userData$q <- ai_questions_server(input, output, session, path = shiny::reactiveVal(d), t = identity)
  }, {
    session$flushReact()
    expect_match(told[[length(told)]]$rows[[1L]]$note, "(2026-01-06 10:00)", fixed = TRUE)
    h <- as.character(output$q_before$html)
    expect_length(gregexpr("2026-01-05 09:15<", h, fixed = TRUE)[[1L]], 2L)
    expect_match(h, "q_back&#39;, &#39;D2&#39;", fixed = TRUE)
    session$setInputs(q_back = "D2")
    session$setInputs(q_back = "D1")
    # (nothing left to take back: no HTML at all, which testthat 3.2.1 does
    # not take as a text with no match)
    expect_no_match(paste(as.character(output$q_before$html), collapse = ""), "Week 12|ALT")
  })
  # a needed one leaves no line, a default comes back in the last rank
  expect_identical(key_lines(d), c("- D1 [T-14-3-5] visits: all visits (default before, Q1, labs-1)", "- D3 [T-14-3-5] which unit?: SI (answer, Q1, labs-1)"))
  expect_error(key_back(d, "D3"), "No answer given before in the line D3", fixed = TRUE)
})

test_that("an answered question asked again with a default: the answer alone stands, and the default comes when it is taken back", {
  d <- api_study()
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "which parameters?")))
  key_answer(d, `labs-1:Q1` = "ALT")
  key_reply(d, "labs-1", "- D5 [T-14-3-5] params: ALT and AST (default, Q1)", list(key_q("labs-1", "Q1", "which parameters?", "ALT and AST")))
  expect_identical(key_lines(d), "- D1 [T-14-3-5] which parameters?: ALT (answer, Q1, labs-1)")
  expect_identical(key_back(d, "labs-1:Q1")$default, "ALT and AST")
  expect_identical(key_lines(d), "- D1 [T-14-3-5] params: ALT and AST (default, Q1, labs-1)")
})

test_that("a question that comes back in the same words finds its answer, also with or without its report's number", {
  d <- api_study()
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "which parameters?")))
  key_answer(d, `labs-1:Q1` = "ALT")
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "which unit?")))
  bare <- key_q("labs-1", "Q2", "which parameters?")
  bare$text <- "Q2 BLOCKER [labs-1] Which parameters?"
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", "which unit?"), bare))
  expect_identical(tfl_ai_api_questions(d)$answer, c(NA, "ALT"))
  expect_identical(key_lines(d), "- D1 [T-14-3-5] which parameters?: ALT (answer, Q2, labs-1)")
})

test_that("a request prepared again after an answer: what is sent has each decision once, as it stands now", {
  d <- api_study()
  local_api_run_home()
  key_reply(d, "labs-1", "- D1 [T-14-3-5] visits: all visits (default, Q1)", list(key_q("labs-1", "Q1", "which visits?", "all visits"), key_q("labs-1", "Q2", "which parameters?")))
  key_answer(d, `labs-1:Q1` = "Week 12", `labs-1:Q2` = "ALT")
  key_file(d, "- D8 [T-14-3-5] unit: SI (person)", "- D9 [all] decimals: two (person)", "- no footnotes here")
  book <- system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner")
  suppressWarnings(suppressMessages(tfl_ai_prepare(d, book, adam = "adam", quiet = TRUE, size = 3L, unit = "toc", overwrite = TRUE)))
  rq <- function() readLines(file.path(d, "ai", "requests", "labs-1.md"), encoding = "UTF-8")
  # (the answers are not copied into the request, the person's own decisions are)
  expect_false(any(grepl("Week 12|: ALT$", rq())))
  expect_true(any(grepl("decimals: two", rq(), fixed = TRUE)))
  key_answer(d, `labs-1:Q1` = "Week 24")
  key_back(d, "labs-1:Q2")
  f <- file.path(d, "ai", "decisions.md")
  tflspec::.ai_write_text(sub("decimals: two", "decimals: one", readLines(f, encoding = "UTF-8"), fixed = TRUE), f)
  sent <- strsplit(.ai_api_user1(d, "labs-1"), "\n")[[1L]]
  expect_false(any(grepl("Week 12|decimals: two|which parameters", sent)))
  expect_length(grep(": Week 24 (answer", sent, fixed = TRUE), 1L)
  expect_length(grep("decimals: one", sent, fixed = TRUE), 1L)
  expect_length(grep("unit: SI", sent, fixed = TRUE), 2L)
  # a request file an earlier version made, with the answers in it
  i <- match("## Decisions that may apply", rq())
  tflspec::.ai_write_text(append(rq(), c("- D1 [T-14-3-5] visits: Week 12", "- D2 [T-14-3-5] labs-1 Q2: ALT"), after = i + 1L), file.path(d, "ai", "requests", "labs-1.md"))
  sent <- strsplit(.ai_api_user1(d, "labs-1"), "\n")[[1L]]
  expect_false(any(grepl("Week 12|labs-1 Q2", sent)))
  # only the decisions' lines go: what follows them in the request stays, also when none is left
  after <- c("<!-- templates: TRUE -->", "Follow `instructions-table.md`: read it once.", "- a list of the request's own", "")
  x <- rq()
  tflspec::.ai_write_text(c(x[seq_len(i)], "", "Judge each one for these reports: apply it (`from: D<n>`):", "", "- D8 [T-14-3-5] unit: US", "- mine, of before", "", after),
                          file.path(d, "ai", "requests", "labs-1.md"))
  sent <- strsplit(.ai_api_user1(d, "labs-1"), "\n")[[1L]]
  expect_true(all(after %in% sent))
  expect_false(any(grepl("unit: US|mine, of before", sent)))
  # a subject's ID in the copy stops a send as one in decisions.md does
  id <- as.character(haven::read_xpt(file.path(d, "adam", "adsl.xpt"))$USUBJID[1L])
  key_file(d, paste0("- D20 [T-14-3-5] leave out: ", id, " (person)"))
  seen <- local_api_mock(list(`labs-1` = list(api_reply("<questions></questions>"))))
  try(suppressWarnings(suppressMessages(tfl_ai_api_run(d, requests = "labs-1", connection = "claude"))), silent = TRUE)
  expect_length(seen$bodies, 0L)
})

test_that("two long questions with the same beginning are told apart by their ends", {
  d <- api_study()
  lead <- paste(rep("the shell shows a shift table by treatment and the SAP describes both the worst value and the last one", 8L), collapse = ", ")
  key_reply(d, "labs-1", questions = list(key_q("labs-1", "Q1", paste(lead, "which of the two is shown?")), key_q("labs-1", "Q2", paste(lead, "who is counted?"))))
  key_answer(d, `labs-1:Q1` = "the last", `labs-1:Q2` = "all treated")
  x <- tfl_ai_decisions_read(d)
  expect_match(x$topic[1L], "which of the two is shown[?]$")
  expect_match(x$topic[2L], "who is counted[?]$")
  expect_true(all(nchar(x$topic) <= 600L))
})

