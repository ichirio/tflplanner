# "Talk it over with the AI" (R/ai_talk.R, R/ai_talk_ui.R; spec 6-6-6-8 and
# 6-6-6-8-1 to -7): the items, one message about several, a cut reply, the
# proposals taken or left.  Every reply comes from the mock transport.

# T-14-1-1 (request demographics-1) at ERROR, one question of ae-1
tk_study <- function(env = parent.frame()) {
  d <- api_study(env)
  local_api_run_home(env)
  dir.create(file.path(d, "ai", "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
  writeLines(bad_yml("T-14-1-1"), tk_draft(d, "T-14-1-1"))
  .ai_api_questions_write(d, withr::local_tempdir(), "ae-1", list(list(
    id = "Q2", text = "Q2 BLOCKER [ae-1] T-14-3-1: which events?", blocker = TRUE)))
  tfl_ai_api_study_connection_set(d, "claude")
  suppressMessages(.ai_check_keep(d, .ai_collect(d, build = TRUE)))
  d
}
tk_draft <- function(d, id) file.path(d, "ai", "spec", "outputs", paste0(id, ".yml"))
# every message gets `reply` (text, or a function of the number of the call)
tk_mock <- function(reply, stop_reason = "end_turn", env = parent.frame()) {
  seen <- new.env()
  seen$bodies <- list()
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) {
    seen$bodies[[length(seen$bodies) + 1L]] <- body
    api_reply(if (is.function(reply)) reply(length(seen$bodies)) else reply, stop_reason = stop_reason)
  }, .local_envir = env)
  seen
}
tk_said <- function(seen, i) seen$bodies[[i]]$messages[[1L]]$content[[1L]]$text
tk_reply <- function(yml = api_study_cache$good[["T-14-1-1"]]) {
  paste0("Two things are left.\n<item id=\"i1\">Which events count.\n<answer>TRTEMFL == \"Y\"</answer></item>\n",
         "<item id=\"i2\">The method has a wrong name.</item>\n<item id=\"i9\">unknown</item>\n",
         "<draft report=\"T-14-1-1\" mends=\"i2\">\n", yml, "\n</draft>\n<draft report=\"T-99\" mends=\"i2\">\nid: T-99\n</draft>")
}

test_that("6-6-6-8, 6-6-6-8-2, 6-6-6-8-4, 6-6-6-8-5: all explained in one send; nothing written by the reply; the draft and the answer taken", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tk_study()
  i <- tfl_ai_talk_items(d)
  # the question that needs an answer first, then the ERRORs (the method is
  # found wrong twice: by the check of the draft and by the ARD's)
  expect_identical(i$kind, c("needed", "error", "error"))
  expect_identical(i$item[1L], "ae-1:Q2")
  expect_identical(i$output_id[2L], "T-14-1-1")
  expect_identical(attr(i, "check"), "now")
  e <- tfl_ai_talk(d, dry_run = TRUE)
  expect_gt(e$tokens, e$shared)
  expect_false(e$warm)
  expect_gt(e$cost_usd, 0)
  seen <- tk_mock(tk_reply())
  before <- tools::md5sum(tk_draft(d, "T-14-1-1"))
  tfl_ai_talk(d)
  m <- tk_said(seen, 1L)
  for (x in c("id: i1", "id: i2", "nonsense_method", "=== THE PRESENT DRAFTS ===", "which events?")) expect_match(m, x, fixed = TRUE)
  expect_no_match(m, "#[0-9a-f]{8}")
  expect_identical(tools::md5sum(tk_draft(d, "T-14-1-1")), before)
  i <- tfl_ai_talk_items(d)
  # (the third had no part in the reply)
  expect_identical(i$explained, c(TRUE, TRUE, FALSE))
  expect_identical(i$proposal, c("answer", "draft", NA))
  g <- tfl_ai_talk_get(d)
  expect_identical(g$turns[[1L]]$reply, "Two things are left.")
  expect_identical(names(g$drafts), "T-14-1-1")
  expect_true(any(grepl("nonsense_method", g$drafts[[1L]]$diff$now)))
  expect_true(tfl_ai_talk(d, dry_run = TRUE)$warm)
  expect_true(.ai_talk_warm(d))
  expect_false(.ai_talk_warm(d, now = Sys.time() + 300))
  # both at once: a row each; the draft before is kept, the report checked
  r <- tfl_ai_talk_adopt(d, c("T-14-1-1", "ae-1:Q2", "T-99"))
  expect_identical(r$ok, c(TRUE, TRUE, FALSE))
  expect_identical(r$level[1L], "OK")
  expect_identical(r$left[1L], 0L)
  expect_identical(tfl_ai_api_questions(d)$answer, "TRTEMFL == \"Y\"")
  kept <- list.files(file.path(d, "ai", ".backup"), "T-14-1-1[.]yml$", recursive = TRUE, full.names = TRUE)
  expect_length(kept, 1L)
  i <- tfl_ai_talk_items(d)
  expect_identical(i$how, c("answered", "mended", "mended"))
  expect_false(anyNA(i$by[2:3]))
  expect_identical(attr(i, "check"), "now")
})

test_that("6-6-6-8-2: a reply cut at the limit: the whole parts count, the others have no explanation yet", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tk_study()
  full <- tk_reply()
  tk_mock(substr(full, 1L, regexpr("The method has", full) + 5L), stop_reason = "max_tokens")
  tfl_ai_talk(d)
  i <- tfl_ai_talk_items(d)
  expect_identical(i$explained, c(TRUE, FALSE, FALSE))
  g <- tfl_ai_talk_get(d)
  expect_identical(g$turns[[1L]]$cut, "max_tokens")
  expect_identical(g$turns[[1L]]$reply, "Two things are left.")
  expect_length(g$drafts, 0L)
})

test_that("6-6-6-8-4: a draft changed since the proposal is never replaced", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tk_study()
  tk_mock(tk_reply())
  tfl_ai_talk(d)
  cat("# my own change\n", file = tk_draft(d, "T-14-1-1"), append = TRUE)
  mine <- readLines(tk_draft(d, "T-14-1-1"))
  expect_true(tfl_ai_talk_get(d)$drafts[["T-14-1-1"]]$old)
  r <- tfl_ai_talk_adopt(d, "T-14-1-1")
  expect_false(r$ok)
  expect_match(r$message, "has changed since", fixed = TRUE)
  expect_identical(readLines(tk_draft(d, "T-14-1-1")), mine)
  expect_identical(attr(tfl_ai_talk_items(d), "check"), "old")
})

test_that("6-6-6-8-6: left with a reason, back when the draft changes; an ERROR never; the AI is told what is left as it is", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tk_study()
  err <- tfl_ai_talk_items(d)$item[2L]
  expect_error(tfl_ai_talk_leave(d, err, "fine"), "ERROR cannot be left")
  # (nor a question a draft waits for: there would be no draft)
  expect_error(tfl_ai_talk_leave(d, "ae-1:Q2", "fine"), "without its answer the draft is not written")
  # the same report with a WARNING beside the ERROR
  co <- readRDS(.ai_check_keep_file(d))$collected
  co$checks$problems <- rbind(co$checks$problems, data.frame(
    output_id = "T-14-1-1", level = "warning", part = "ard", item = "analysis A", message = "counts records"))
  .ai_check_keep(d, co)
  i <- tfl_ai_talk_items(d)
  w <- i$item[i$kind == "warning"]
  tfl_ai_talk_leave(d, w, "Records are meant here.")
  i <- tfl_ai_talk_items(d)
  expect_identical(i$how[i$item == w], "left")
  seen <- tk_mock("Yes.")
  tfl_ai_talk(d, items = err, text = "Only this one, please.")
  m <- tk_said(seen, 1L)
  expect_match(m, "LEFT AS IT IS BY THE PERSON: DO NOT CHANGE", fixed = TRUE)
  expect_match(m, "Records are meant here.", fixed = TRUE)
  expect_match(m, "=== THE PERSON ===\nOnly this one, please.", fixed = TRUE)
  # taken back, and by a change of the draft
  tfl_ai_talk_leave(d, w, NULL)
  expect_true(is.na(tfl_ai_talk_items(d)$how[i$item == w]))
  tfl_ai_talk_leave(d, w, "Records are meant here.")
  cat("# changed\n", file = tk_draft(d, "T-14-1-1"), append = TRUE)
  expect_true(is.na(tfl_ai_talk_items(d)$how[i$item == w]))
})

test_that("6-6-6-8-3, 6-6-6-8-4: the next message has the talk so far and what the check said of the draft taken", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tk_study()
  bad2 <- sub("method: continuous", "method: another_nonsense", api_study_cache$good[["T-14-1-1"]], fixed = TRUE)
  seen <- tk_mock(tk_reply(bad2))
  tfl_ai_talk(d)
  r <- tfl_ai_talk_adopt(d, "T-14-1-1")
  expect_identical(r$level, "ERROR")
  expect_gt(r$left, 0L)
  i <- tfl_ai_talk_items(d)
  tfl_ai_talk(d, items = i$item[i$kind == "error"], text = "Still wrong.")
  m <- tk_said(seen, 2L)
  expect_match(m, "TAKEN BEFORE, AND WHAT THE CHECK SAID THEN ===\n- T-14-1-1: ERROR", fixed = TRUE)
  expect_match(m, "another_nonsense", fixed = TRUE)
  expect_match(m, "=== THE TALK SO FAR ===", fixed = TRUE)
})

test_that("6-6-1-2-6, 6-6-1-2-7: a mend taken here, a question of the same request answered, the request sent again: the mend goes along, and is left again when the new draft does not have it", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tk_study()
  testthat::local_mocked_bindings(.ai_api_job_spawn = function(log, study_dir) list(get_pid = function() NA_integer_),
                                  .record_run = function(...) NULL)
  send <- function(...) {
    j <- suppressMessages(tfl_ai_api_start(d, ...))
    suppressMessages(.ai_api_job_main(j$log_dir))
  }
  # the AI's draft at ERROR, then the talk's proposal taken
  bad <- list(`demographics-1` = list(api_reply(draft_reply("T-14-1-1", bad_yml("T-14-1-1")))))
  local_api_mock(bad)
  send(requests = "demographics-1")
  .ai_api_questions_write(d, withr::local_tempdir(), "demographics-1", list(list(
    id = "Q1", text = "Q1 [demographics-1] T-14-1-1: which title?\n  -- default taken: the shell's", blocker = FALSE)))
  suppressMessages(.ai_check_keep(d, .ai_collect(d, build = TRUE)))
  i <- tfl_ai_talk_items(d)
  err <- i[i$kind == "error", ]
  tk_mock(sprintf("<draft report=\"T-14-1-1\">\n%s\n</draft>", api_study_cache$good[["T-14-1-1"]]))
  tfl_ai_talk(d, items = err$item)
  expect_identical(tfl_ai_talk_adopt(d, "T-14-1-1")$level, "OK")
  mended <- readLines(tk_draft(d, "T-14-1-1"))
  suppressMessages(tfl_ai_api_answer(d, data.frame(request = "demographics-1", id = "Q1", answer = "Another title")))
  # the reply has the old fault again
  seen <- local_api_mock(bad)
  send(answered = TRUE)
  said <- paste(vapply(seen$bodies[[1L]]$messages[[1L]]$content, function(b) b$text, ""), collapse = "\n")
  expect_match(said, "CHANGED SINCE YOU WROTE THEM: KEEP ===", fixed = TRUE)
  expect_no_match(sub("(?s)^.*KEEP ===", "", said, perl = TRUE), "nonsense_method", fixed = TRUE)
  # left again, also before a new check
  now <- tfl_ai_talk_items(d)
  now <- now[now$item %in% err$item, ]
  expect_identical(nrow(now), nrow(err))
  expect_true(all(now$lost) && !any(now$done))
  h <- as.character(.ai_talk_log(tfl_ai_talk_items(d), tfl_ai_talk_get(d), NULL, identity, identity))
  expect_match(h, "Put the draft before back", fixed = TRUE)
  # one press
  suppressMessages(tfl_ai_api_draft_back(d, "T-14-1-1"))
  expect_identical(.ai_yaml_paths(tk_draft(d, "T-14-1-1"))[["id"]], "T-14-1-1")
  expect_no_match(paste(readLines(tk_draft(d, "T-14-1-1")), collapse = "\n"), "nonsense_method", fixed = TRUE)
  now <- tfl_ai_talk_items(d)
  expect_identical(unique(now$how[now$item %in% err$item]), "mended")
})

test_that("a new question of the same number has nothing of the one before: no explanation, no answer, not left as it is", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tk_study()
  ask <- function(x) .ai_api_questions_write(d, withr::local_tempdir(), "ae-1", list(list(
    id = "Q2", text = paste("Q2 [ae-1] T-14-3-1:", x), blocker = FALSE)))
  ask("which events?")
  seen <- tk_mock("<item id=\"i1\">The first one.<answer>All</answer></item>")
  tfl_ai_talk(d, items = "ae-1:Q2")
  tfl_ai_talk_leave(d, "ae-1:Q2", "As it is.")
  one <- function() { i <- tfl_ai_talk_items(d); i[i$item == "ae-1:Q2", ] }
  expect_identical(one()$how, "left")
  # step 3 and the line on top count it no longer as not answered
  counts <- function() shiny::testServer(function(input, output, session) {
    x <- ai_questions_server(input, output, session, shiny::reactive(d), identity)
  }, {
    session$flushReact()
    got <<- c(x$counts(), list(need = x$need(), words = as.character(output$q_count$html)))
  })
  got <- NULL
  counts()
  expect_identical(got[c("n", "open", "need")], list(n = 1L, open = 0L, need = 0L))
  expect_match(got$words, "1 questions, 0 not answered", fixed = TRUE)
  ask("which grade?")
  expect_identical(one()[c("how", "explained", "proposal")], data.frame(how = NA_character_, explained = FALSE, proposal = NA_character_),
                   ignore_attr = TRUE)
  counts()
  expect_identical(got$open, 1L)
  expect_false(tfl_ai_talk_adopt(d, "ae-1:Q2")$ok)
  tfl_ai_talk(d, items = "ae-1:Q2", text = "Which?")
  expect_no_match(tk_said(seen, 2L), "The first one.", fixed = TRUE)
  # (the part of before stands in the talk, with its question)
  g <- tfl_ai_talk_get(d)
  expect_identical(g$turns[[1L]]$parts[["ae-1:Q2 (before)"]]$q, "T-14-3-1: which events?")
  h <- as.character(.ai_talk_turn(1L, g$turns[[1L]], tfl_ai_talk_items(d), g, identity, identity))
  expect_match(h, "Earlier question", fixed = TRUE)
  expect_no_match(h, "Answer with this", fixed = TRUE)
})

test_that("6-6-6-8-7: what comes first is the same bytes for every message of the study, whatever it is about", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tk_study()
  seen <- tk_mock("Yes.")
  i <- tfl_ai_talk_items(d)$item
  tfl_ai_talk(d, items = i[1L], text = "One.")
  tfl_ai_talk(d, items = i[2L], text = "Two.")
  expect_identical(seen$bodies[[1L]]$system, seen$bodies[[2L]]$system)
  # each block ends with its mark, and the first ones are those of a send
  expect_true(all(vapply(seen$bodies[[1L]]$system, function(b) !is.null(b$cache_control), NA)))
  expect_identical(seen$bodies[[1L]]$system[1:2], .ai_api_system(d, "table"))
  s <- paste(vapply(seen$bodies[[1L]]$system, function(b) b$text, ""), collapse = "\n")
  expect_no_match(s, format(Sys.Date()), fixed = TRUE)
})

test_that("6-6-6-8-3: a reply that never came is said, with the words to ask again; never an endless wait", {
  d <- withr::local_tempdir()
  f <- .ai_talk_files(d)$talk
  .ai_api_ask_write(f, list(turns = list(), asking = list(at = "2026-12-25 10:00:00", items = list("a:Q1"), text = "Why?")))
  g <- .ai_talk_now(d)
  expect_null(g$asking)
  expect_identical(g$error[c("stage", "text")], list(stage = "gone", text = "Why?"))
})

test_that("Enter sends, Shift+Enter and the Enter that ends a Japanese conversion do not", {
  skip_if_not_installed("V8")
  v <- V8::v8()
  v$eval(.ai_talk_key_js)
  on <- function(...) v$call("tfplTalkEnter", list(...))
  expect_true(on(key = "Enter", shiftKey = FALSE, isComposing = FALSE, keyCode = 13))
  expect_false(on(key = "Enter", shiftKey = TRUE, isComposing = FALSE, keyCode = 13))
  expect_false(on(key = "Enter", shiftKey = FALSE, isComposing = TRUE, keyCode = 229))
  expect_false(on(key = "Enter", shiftKey = FALSE, isComposing = FALSE, keyCode = 229))
  expect_false(on(key = "a", shiftKey = FALSE, isComposing = FALSE, keyCode = 65))
})

test_that("a made-up example turn is marked, costs nothing and is never sent as the AI's words", {
  x <- list(at = "2026-12-28 09:00:00", items = list("T-1#0a1b2c3d"), text = "Explain.", explain = TRUE, example = TRUE,
            parts = list("T-1#0a1b2c3d" = list(text = "Made up.")))
  expect_null(.ai_talk_history(list(turns = list(x)), "T-1#0a1b2c3d", "i1", "T-1"))
  items <- data.frame(item = "T-1#0a1b2c3d", kind = "warning", output_id = "T-1", short = "s", done = FALSE, lost = FALSE)
  h <- as.character(.ai_talk_turn(1L, x, items, list(answers = list(), drafts = list()), identity, identity))
  expect_match(h, "It is no reply of an AI", fixed = TRUE)
  expect_no_match(h, "USD", fixed = TRUE)
})

# ---- a reply as a model may write it --------------------------------------------

tk_d <- data.frame(item = c("ae-1:Q2", "T-1#0a1b2c3d", "T-1#1a1b2c3d", "T-2#2a1b2c3d"), kind = c("needed", "error", "warning", "warning"),
                   output_id = c("T-3", "T-1", "T-1", "T-2"), stringsAsFactors = FALSE)
tk_yml <- "id: T-1\nkind: table\ntemplate:\n  name: tflspec_v1/t_shift\n  where: !r A < 2"

test_that("a missing end mark does no harm; at the end of a cut reply the part is not whole", {
  x <- .ai_talk_parse("<item id=\"i1\">One.<answer>Yes</answer>\n<item id=\"i2\">Two.\n<item id=\"i4\">Three", tk_d)
  expect_identical(lapply(x$parts, `[[`, "text"), list("ae-1:Q2" = "One.", "T-1#0a1b2c3d" = "Two.", "T-2#2a1b2c3d" = "Three"))
  expect_identical(x$parts[[1L]]$answer, "Yes")
  x <- .ai_talk_parse("<item id=\"i1\">One.\n<item id=\"i2\">Tw", tk_d, cut = TRUE)
  expect_identical(names(x$parts), "ae-1:Q2")
})

test_that("a code fence around the draft or the whole reply", {
  x <- .ai_talk_parse(paste0("```xml\n<item id=\"i2\">Two.</item>\n<draft report=\"T-1\" mends=\"i2\">\n```yaml\n", tk_yml, "\n```\n</draft>\n```"), tk_d)
  expect_identical(x$drafts[["T-1"]], list(mends = list("T-1#0a1b2c3d"), text = tk_yml))
  expect_identical(x$reply, "")
})

test_that("another order: the drafts first, a draft inside an item, an answer behind the end mark", {
  dr <- paste0("<draft mends='i3; i2' report='T-1'>\n", tk_yml, "\n</draft>")
  for (y in c(paste0(dr, "\n<item id=\"i2\">Two.</item>\nAll said."), paste0("All said.\n<item id=\"i2\">Two.\n", dr, "\n</item>"))) {
    x <- .ai_talk_parse(y, tk_d)
    expect_setequal(unlist(x$drafts[["T-1"]]$mends), tk_d$item[2:3])
    expect_identical(x$parts[["T-1#0a1b2c3d"]]$text, "Two.")
    expect_identical(x$reply, "All said.")
  }
  x <- .ai_talk_parse("<item id=\"i1\">One.</item>\n<answer>Yes</answer>\nBye.", tk_d)
  expect_identical(x$parts[[1L]], list(text = "One.", answer = "Yes"))
  expect_identical(x$reply, "Bye.")
})

test_that("an id written in another way is known; an unknown one is left out", {
  for (id in c("id=i2", "id='I2'", "id = \" i2 \"", "id=\"2\"")) {
    expect_identical(names(.ai_talk_parse(sprintf("<item %s>Two.</item>", id), tk_d)$parts), "T-1#0a1b2c3d", info = id)
  }
  expect_length(.ai_talk_parse("<item id=\"i7\">x</item><item id=\"T-1\">y</item>", tk_d)$parts, 0L)
})

test_that("a draft not whole, not readable, of another report or with another id is not offered, and said", {
  part <- "<item id=\"i2\">Two.</item>\n"
  for (b in c(paste0("<draft report=\"T-1\" mends=\"i2\">\n", tk_yml),
              "<draft report=\"T-1\" mends=\"i2\">\nid: T-1\n  bad: [\n</draft>",
              paste0("<draft report=\"T-1\" mends=\"i2\">\n", sub("T-1", "T-2", tk_yml), "\n</draft>"),
              "<draft report=\"T-1\" mends=\"i2\">\nOnly the denominator changes.\n</draft>")) {
    x <- .ai_talk_parse(paste0(part, b), tk_d)
    expect_length(x$drafts, 0L)
    expect_identical(x$broken, list("T-1"), info = b)
    expect_identical(x$parts[["T-1#0a1b2c3d"]]$text, "Two.")
  }
  # (a report the message was not about, or only asked a question of)
  x <- .ai_talk_parse(paste0("<draft report=\"T-3\">\n", sub("T-1", "T-3", tk_yml), "\n</draft>"), tk_d)
  expect_length(x$drafts, 0L)
  expect_null(x$broken)
})

# ---- the screen -------------------------------------------------------------------

test_that("6-6-6-8-1, 6-6-6-8-3, 6-6-6-8-5, 6-6-6-8-6: the screen: what a message is about, a proposal and an answer taken, what comes next", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tk_study()
  tk_mock(tk_reply())
  tfl_ai_talk(d)
  sent <- list()
  local_mocked_bindings(.ai_talk_start = function(study_dir, items = NULL, text = NULL) {
    sent[[length(sent) + 1L]] <<- list(items = items, text = text)
    invisible("f")
  })
  checked <- 0L
  opened <- 0L
  told <- character()
  due <- shiny::reactiveVal(character())
  mod <- function(input, output, session) {
    ai_talk_server(input, output, session, shiny::reactive(d), t = identity, on_check = function() checked <<- checked + 1L,
                   notify = function(x, ...) told <<- c(told, x),
                   again = list(send = function() due(), why = function() "", open = function() opened <<- opened + 1L))
  }
  shiny::testServer(mod, {
    item <- tfl_ai_talk_items(d)$item
    html <- function(x) as.character(x$html)
    expect_match(html(output$talk_head), "3 of 3 left", fixed = TRUE)
    expect_match(html(output$talk_head), "Explain the remaining 1", fixed = TRUE)
    # nothing picked: all that are left; one opened; the ones ticked
    session$setInputs(talk_say = list(text = "a", n = 1))
    session$setInputs(talk_pick = list(item = item[2L], n = 2))
    session$setInputs(talk_say = list(text = "b", n = 3))
    session$setInputs(talk_tick = list(item = item[1L], on = TRUE, n = 4))
    session$setInputs(talk_say = list(text = "c", n = 5))
    session$setInputs(talk_act = list(act = "explain", n = 6))
    expect_identical(sent, list(list(items = NULL, text = "a"), list(items = item[2L], text = "b"),
                                list(items = item[1L], text = "c"), list(items = item[3L], text = NULL)))
    # from step 3, by the report
    session$setInputs(talk_pick = list(item = item[2L], n = 7))
    session$setInputs(talk_go = list(id = "T-14-1-1", n = 8))
    expect_match(html(output$talk_about), "T-14-1-1 ERROR", fixed = TRUE)
    # the draft taken: the talk says so, no other message lies over it
    session$setInputs(talk_act = list(act = "adopt", what = "T-14-1-1", n = 9))
    expect_identical(checked, 1L)
    expect_length(told, 0L)
    expect_match(html(output$talk_log), "alert-success", fixed = TRUE)
    # the answer taken: its request is to be sent again, by step 3's dialog
    session$setInputs(talk_act = list(act = "adopt", what = item[1L], n = 10))
    due("ae-1")
    session$flushReact()
    expect_match(html(output$talk_head), "Requests an answer changes: 1 (ae-1).", fixed = TRUE)
    expect_match(html(output$talk_list), "send request ae-1 again", fixed = TRUE)
    expect_no_match(html(output$talk_head), "disabled", fixed = TRUE)
    session$setInputs(talk_act = list(act = "send", n = 11))
    expect_identical(opened, 1L)
    # (off in a study with an example talk)
    f <- .ai_talk_files(d)$talk
    x <- was <- .ai_api_ask_read(f)
    x$turns[[1L]]$example <- TRUE
    .ai_api_ask_write(f, x)
    session$setInputs(talk_act = list(act = "none", n = 12))
    expect_match(html(output$talk_head), "This is an example study", fixed = TRUE)
    expect_match(html(output$talk_head), "disabled", fixed = TRUE)
    .ai_api_ask_write(f, was)
    # and nothing left: on to step 4
    due(character())
    session$flushReact()
    expect_match(html(output$talk_head), "Nothing is left.", fixed = TRUE)
    # a proposal that cannot be taken is said
    session$setInputs(talk_act = list(act = "adopt", what = "T-14-1-1", n = 12))
    expect_match(told, "no proposal for T-14-1-1", fixed = TRUE)
  })
})
