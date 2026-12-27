# The AI API's questions answered (spec 6-6-6-3, 6-6-6-4, 6-6-6-6,
# 6-6-6-7).  The study, the key and the mock transport: helper-ai-api.R.

# The request a body was for (its batch line)
api_body_request <- function(b) {
  sub("^.*This run's batch is this one request: ([^ ]+)[.] .*$", "\\1", b$messages[[1L]]$content[[1L]]$text)
}
# an answer's date aside
no_date <- function(x) sub(", 20[0-9]{2}-[0-9]{2}-[0-9]{2} [0-9:]{8}(\\)?)$", "\\1", x)
api_file <- function(path, lines) sprintf("<file path=\"%s\">\n%s\n</file>\n", path, paste(lines, collapse = "\n"))

test_that("6-6-6-3, 6-6-6-4, 6-6-6-6, 6-6-6-7: answers into decisions.md; only the changed requests sent again", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  local_mocked_bindings(.ai_api_repair_rounds = function(study_dir) 0L)
  head <- readLines(file.path(d, "ai", "decisions.md"), encoding = "UTF-8")
  d1 <- "- D1 [T-14-1-1] treatment_var.SAF: TRT01A (default, Q1)"
  d2 <- "- D2 [T-14-3-1] teae.where: TRTEMFL == \"Y\" (default, Q2)"
  good <- api_study_cache$good
  dm <- paste0(api_file("spec/outputs/T-14-1-1.yml", good[["T-14-1-1"]]), api_file("decisions.md", c(head, d1)),
               "<questions>\nQ1 [demographics-1] T-14-1-1: TRT01A or TRT01P? -- default taken: TRT01A\n",
               "</questions>\n<summary>done</summary>")
  ae <- paste0(api_file("spec/outputs/T-14-3-1.yml", good[["T-14-3-1"]]), api_file("decisions.md", c(head, d1, d2)),
               "<questions>\nQ2 [ae-1] T-14-3-1: which events are treatment-emergent? ",
               "-- default taken: TRTEMFL == \"Y\"\n</questions>\n<summary>done</summary>")
  lb <- paste0("<questions>\nQ3 BLOCKER [labs-1] T-14-3-5: which parameters? ALT, AST or all\n",
               "</questions>\n<summary>not written</summary>")
  # (demographics-1's second reply: an older decisions.md, sent before the answers)
  seen <- local_api_mock(list(
    `demographics-1` = list(api_reply(dm), api_reply(paste0(api_file("decisions.md", c(head, d1, d2)),
                                                             "<questions></questions>"))),
    `ae-1` = list(api_reply(ae), api_reply(draft_reply("T-14-3-1", good[["T-14-3-1"]]))),
    `labs-1` = list(api_reply(lb), api_reply("<questions></questions><summary>done</summary>"))))
  suppressMessages(tfl_ai_api_run(d, requests = c("demographics-1", "ae-1", "labs-1"), connection = "claude"))
  expect_length(seen$bodies, 3L)

  q <- tfl_ai_api_questions(d)
  expect_identical(q$request, c("demographics-1", "ae-1", "labs-1"))
  expect_identical(q$id, c("Q1", "Q2", "Q3"))
  expect_identical(q$blocker, c(FALSE, FALSE, TRUE))
  expect_identical(q$default_taken, c("TRT01A", "TRTEMFL == \"Y\"", NA))
  expect_identical(q$answered, c(FALSE, FALSE, FALSE))

  # 6-6-6-4: the defaults' lines replaced, the BLOCKER's added; 6-6-6-6: nothing sent
  msgs <- capture_messages(res <- tfl_ai_api_answer(d, list(Q1 = "TRT01A", Q2 = "TRTEMFL == \"Y\" & AESER == \"Y\"",
                                                            Q3 = "ALT and AST")))
  expect_length(seen$bodies, 3L)
  expect_true(any(grepl("Nothing was sent", msgs, fixed = TRUE)))
  expect_identical(res$request, c("demographics-1", "ae-1", "labs-1"))
  expect_identical(res$differs, c(FALSE, TRUE, TRUE))
  answered <- c("- D1 [T-14-1-1] treatment_var.SAF -- TRT01A or TRT01P?: TRT01A (answer, Q1, demographics-1)",
                "- D2 [T-14-3-1] teae.where -- which events are treatment-emergent?: TRTEMFL == \"Y\" & AESER == \"Y\" (answer, Q2, ae-1)",
                "- D3 [T-14-3-5] which parameters? ALT, AST or all: ALT and AST (answer, Q3, labs-1)")
  expect_identical(no_date(readLines(file.path(d, "ai", "decisions.md"), encoding = "UTF-8")), c(head, answered))
  q <- tfl_ai_api_questions(d)
  expect_identical(q$answered, c(TRUE, TRUE, TRUE))
  expect_identical(q$answer[2L], "TRTEMFL == \"Y\" & AESER == \"Y\"")

  # 6-6-6-7: demographics-1 (the default) is not sent; ae-1 and labs-1 (a BLOCKER) are
  res <- suppressMessages(tfl_ai_api_resend_answered(d, connection = "claude"))
  sent <- vapply(seen$bodies[-(1:3)], api_body_request, "")
  expect_identical(sent, c("ae-1", "labs-1"))
  expect_identical(res$request, c("ae-1", "labs-1"))
  expect_identical(attr(res, "skipped"),
                   data.frame(request = "demographics-1", reason = "every answer is the default it took",
                              stringsAsFactors = FALSE))
  expect_match(seen$bodies[[4L]]$messages[[1L]]$content[[1L]]$text, sub("[)]$", ", 20", answered[2L]), fixed = TRUE)
  # (sent again, their questions are written anew)
  expect_identical(tfl_ai_api_questions(d)$request, "demographics-1")
  # 6-6-6-4-2: the new replies ask nothing: their answers are "given before", still lines of the file
  before <- sub("(answer,", "(answered before,", answered, fixed = TRUE)
  expect_identical(no_date(readLines(file.path(d, "ai", "decisions.md"), encoding = "UTF-8")),
                   c(head, answered[1L], before[2:3]))
  expect_identical(.ai_api_answers_before(d)$answer, c("TRTEMFL == \"Y\" & AESER == \"Y\"", "ALT and AST"))

  # 6-6-6-3: a reply whose decisions.md is older than the answers keeps them
  suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_identical(no_date(readLines(file.path(d, "ai", "decisions.md"), encoding = "UTF-8")), c(head, before))
})

test_that("6-6-6-4: the answer to a question goes to its own request's line, not to another request's default of that number", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  ask <- function(request, text, blocker = FALSE) {
    .ai_api_questions_write(d, withr::local_tempdir(), request, list(list(id = "Q1", text = text, blocker = blocker)))
  }
  ask("demographics-1", "Q1 [demographics-1] T-14-1-1: TRT01A or TRT01P? -- default taken: TRT01A")
  ask("labs-1", "Q1 BLOCKER [labs-1] T-14-3-5: which parameters?", blocker = TRUE)
  ask("ae-1", "Q1 [ae-1] T-14-3-1: which events? -- default taken: all of them")
  mine <- data.frame(scope = "T-14-1-1", topic = "arm", decision = "TRT01A", source = "default, Q1")
  tfl_ai_decisions_write(d, mine)
  # the only default of the number is demographics-1's
  suppressMessages(tfl_ai_api_answer(d, list(`labs-1:Q1` = "ALT and AST", `ae-1:Q1` = "treatment-emergent ones")))
  x <- tfl_ai_decisions_read(d)
  expect_identical(x$decision[x$source %in% "default, Q1"], "TRT01A")
  expect_identical(x$scope[no_date(x$source) %in% "answer, Q1, labs-1"], "T-14-3-5")
  expect_identical(x$scope[no_date(x$source) %in% "answer, Q1, ae-1"], "T-14-3-1")
  suppressMessages(tfl_ai_api_answer(d, list(`demographics-1:Q1` = "TRT01P")))
  q <- tfl_ai_api_questions(d)
  expect_identical(stats::setNames(q$answer, q$request)[c("demographics-1", "ae-1", "labs-1")],
                   c(`demographics-1` = "TRT01P", `ae-1` = "treatment-emergent ones", `labs-1` = "ALT and AST"))
  # a default for a dataset or for every report is a request's as before
  d <- api_study()
  ask("ae-1", "Q1 [ae-1] T-14-3-1: which events? -- default taken: all of them")
  tfl_ai_decisions_write(d, utils::modifyList(mine, list(scope = "ADAE", decision = "all of them")))
  suppressMessages(tfl_ai_api_answer(d, list(Q1 = "treatment-emergent ones")))
  expect_identical(tfl_ai_decisions_read(d)$decision, "treatment-emergent ones")
})

test_that("6-6-6-4: N answers over requests that all count from Q1: each kept once, at its own report, and sent so", {
  skip_on_cran()
  skip_if_not_installed("haven")
  ids <- c(`demographics-1` = "T-14-1-1", `ae-1` = "T-14-3-1", `labs-1` = "T-14-3-5", `efficacy-1` = "T-14-2-1", `figure-1` = "F-14-2-2")
  # Q1 of each request, Q2 of three; some with a default the AI took, some without (NA)
  asked <- list(`demographics-1` = c(Q1 = "TRT01A", Q2 = NA), `ae-1` = c(Q1 = "TRTEMFL"), `labs-1` = c(Q1 = NA, Q2 = "ALT"),
                `efficacy-1` = c(Q1 = NA), `figure-1` = c(Q1 = "months", Q2 = NA))
  all <- do.call(rbind, lapply(names(asked), function(r) data.frame(request = r, id = names(asked[[r]]), default = unname(asked[[r]]))))
  all$answer <- paste("my words", seq_len(nrow(all)))
  # `scope`: how the defaults' lines say what they are for; `named`: with the
  # request in the source (a reply taken in now), or as earlier versions did
  study <- function(scope, named) {
    d <- api_study(parent.frame())
    for (r in names(asked)) {
      q <- asked[[r]]
      .ai_api_questions_write(d, withr::local_tempdir(), r, lapply(names(q), function(n) {
        list(id = n, blocker = is.na(q[[n]]), text = sprintf("%s %s[%s] %s: which of %s?%s", n, if (is.na(q[[n]])) "BLOCKER " else "", r, ids[[r]], n,
                                                             if (is.na(q[[n]])) "" else paste(" -- default taken:", q[[n]])))
      }))
      for (n in names(q)[!is.na(q)]) {
        line <- sprintf("- D1 [%s] %s.%s: %s (default, %s)", if (is.null(scope)) ids[[r]] else scope, r, n, q[[n]], n)
        .ai_api_merge(d, "decisions.md", line, if (named) r)
      }
    }
    d
  }
  check <- function(d, info) {
    q <- tfl_ai_api_questions(d)
    at <- match(paste(all$request, all$id), paste(q$request, q$id))
    expect_identical(q$answer[at], all$answer, info = info)
    dec <- tfl_ai_decisions_read(d)
    dec <- dec[grepl("^answer,", dec$source), ]
    expect_identical(sort(no_date(dec$source)), sort(.ai_api_line_source("answer", all$id, all$request)), info = info)
    k <- match(all$answer, dec$decision)
    expect_identical(no_date(dec$source[k]), .ai_api_line_source("answer", all$id, all$request), info = info)
    expect_identical(anyDuplicated(dec$id), 0L, info = info)
    k
  }
  at_own <- function(d, info) {
    k <- check(d, info)
    dec <- tfl_ai_decisions_read(d)
    dec <- dec[grepl("^answer,", dec$source), ]
    expect_identical(dec$scope[k], unname(ids[all$request]), info = info)
    # and in the body of the next send
    sent <- strsplit(.ai_api_user1(d, "labs-1"), "\n")[[1L]]
    for (i in seq_len(nrow(all))) {
      expect_length(grep(paste0("[", ids[[all$request[i]]], "] "), grep(paste0(": ", all$answer[i], " (answer, "), sent, value = TRUE, fixed = TRUE),
                         fixed = TRUE), 1L)
    }
  }
  one <- function(d, rows) expect_message(tfl_ai_api_answer(d, all[rows, ]), sprintf("Answered %d question", length(rows)), fixed = TRUE)
  n <- seq_len(nrow(all))
  for (named in c(TRUE, FALSE)) {
    info <- if (named) "the request in the source" else "earlier lines"
    d <- study(NULL, named)
    one(d, n)
    at_own(d, paste(info, "one press"))
    d <- study(NULL, named)
    for (i in n) one(d, i)
    at_own(d, paste(info, "one by one"))
    d <- study(NULL, named)
    for (i in rev(n)) one(d, i)
    at_own(d, paste(info, "one by one, from the last"))
    # defaults for every report: each answer still once, under its question
    d <- study("all", named)
    for (i in rev(n)) one(d, i)
    check(d, paste(info, "all reports"))
    # taken back: the defaults again, each its own
    suppressMessages(tfl_ai_api_answer_withdraw(d, all[c("request", "id")]))
    dec <- tfl_ai_decisions_read(d)
    expect_false(any(grepl("^answer", dec$source)), info = info)
    if (named) {
      has <- !is.na(all$default)
      expect_identical(dec$decision[match(.ai_api_line_source("default", all$id[has], all$request[has]), dec$source)], all$default[has])
    }
  }
  # an answer that is not in the file after the write: an error, not "Answered 1"
  local_mocked_bindings(tfl_ai_decisions_write = function(study_dir, x) invisible(NULL))
  d <- api_study()
  .ai_api_questions_write(d, withr::local_tempdir(), "labs-1", list(list(id = "Q1", text = "Q1 BLOCKER [labs-1] T-14-3-5: which?", blocker = TRUE)))
  expect_error(tfl_ai_api_answer(d, list(Q1 = "ALT")), "Not every answer is in ai/decisions.md after the write: Q1 of labs-1", fixed = TRUE)
})

test_that("6-6-6-4: a request's own rounds: a question repeated is kept once, a number used again gets a free one, its default's line too", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  dec <- function(...) sprintf("<file path=\"decisions.md\">\n# Decisions\n\n%s\n</file>\n", paste(c(...), collapse = "\n"))
  arm <- "Q1 [demographics-1] T-14-1-1: TRT01A or TRT01P? -- default taken: TRT01A"
  sort_q <- "Q1 [demographics-1] T-14-1-1: which order? -- default taken: as the shell"
  seen <- local_api_mock(list(`demographics-1` = list(
    api_reply(paste0(dec("- D1 [T-14-1-1] arm: TRT01A (default, Q1)"), draft_reply("T-14-1-1", bad_yml("T-14-1-1"), arm))),
    api_reply(paste0(dec("- D2 [T-14-1-1] order: as the shell (default, Q1)"),
                     draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]], paste(sub("^Q1", "Q2", arm), sort_q, sep = "\n")))))))
  suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_length(seen$bodies, 2L)
  q <- tfl_ai_api_questions(d)
  expect_identical(q$id, c("Q1", "Q2"))
  expect_match(q$text, "TRT01A or TRT01P|^Q2 .*which order")
  x <- tfl_ai_decisions_read(d)
  expect_identical(stats::setNames(x$source, x$topic)[c("arm", "order")],
                   c(arm = "default, Q1, demographics-1", order = "default, Q2, demographics-1"))
  suppressMessages(tfl_ai_api_answer(d, list(Q2 = "by age", Q1 = "TRT01P")))
  x <- tfl_ai_decisions_read(d)
  expect_identical(stats::setNames(x$decision, sub(" -- .*$", "", x$topic))[c("arm", "order")], c(arm = "TRT01P", order = "by age"))
})

test_that("6-6-6-4: an answer an earlier version wrote at another request's report is named, with what to do; nothing is changed", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  ask <- function(request, text, blocker = FALSE) {
    .ai_api_questions_write(d, withr::local_tempdir(), request, list(list(id = "Q1", text = text, blocker = blocker)))
  }
  ask("demographics-1", "Q1 [demographics-1] T-14-1-1: TRT01A or TRT01P? -- default taken: TRT01A")
  ask("labs-1", "Q1 BLOCKER [labs-1] T-14-3-5: which parameters?", blocker = TRUE)
  expect_identical(nrow(.ai_api_answers_misplaced(d)), 0L)
  f <- file.path(d, "ai", "decisions.md")
  # (as it stood after the earlier version's save)
  tfl_ai_decisions_write(d, data.frame(scope = "T-14-1-1", topic = "arm", decision = "ALT and AST", source = "answer, Q1, labs-1"))
  was <- readLines(f)
  w <- .ai_api_answers_misplaced(d)
  expect_identical(w[c("request", "id", "at", "own", "other")],
                   data.frame(request = "labs-1", id = "Q1", at = "T-14-1-1", own = "T-14-3-5", other = "demographics-1"))
  shiny::testServer(function(input, output, session) {
    ai_questions_server(input, output, session, path = shiny::reactiveVal(d), t = identity)
  }, {
    session$flushReact()
    x <- gsub("\\s+", " ", as.character(output$q_note$html))
    expect_match(x, "The answer to Q1 of labs-1 stands at T-14-1-1", fixed = TRUE)
    expect_match(x, "line D1, put T-14-3-5 into the square brackets", fixed = TRUE)
    expect_match(x, "Then answer Q1 of demographics-1 again", fixed = TRUE)
  })
  expect_identical(readLines(f), was)
  # put right as it says
  tflspec::.ai_write_text(sub("[T-14-1-1]", "[T-14-3-5]", was, fixed = TRUE), f)
  suppressMessages(tfl_ai_api_answer(d, list(`demographics-1:Q1` = "TRT01A")))
  expect_identical(nrow(.ai_api_answers_misplaced(d)), 0L)
  # a scope of one's own words, a dataset or more reports than the request's: no fault
  for (s in c("all", "ADAE", "T-14-3-5, T-14-1-1")) {
    tflspec::.ai_write_text(sub("[T-14-1-1]", paste0("[", s, "]"), was, fixed = TRUE), f)
    expect_identical(nrow(.ai_api_answers_misplaced(d)), 0L, info = s)
  }
})

