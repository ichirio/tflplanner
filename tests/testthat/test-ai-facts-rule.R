# What of the data's own values may go to the AI (6-6-4-3-2): one rule, in
# R/ai_facts_rule.R, used by the ADaM summary, the check's "The values there
# are ...", a figure held back and an analysis by subject.  A value is listed
# when its variable has a code list or two subjects have it; a variable whose
# label says free text lists none.  Made-up studies and subjects.

# 40 made-up subjects, a free text few of them have, a rare category, a factor
# with many levels, a code twin, a result with its number
facts_data <- function() {
  n <- 40L
  usubjid <- sprintf("ZZ-9-%03d", seq_len(n))
  adsl <- data.frame(STUDYID = "ZZ-9", USUBJID = usubjid, SEX = rep(c("F", "M"), n / 2),
                     TRT01A = rep(c("Drug", "Placebo"), each = n / 2), stringsAsFactors = FALSE)
  adsl$DTHCAUSP <- NA_character_
  adsl$DTHCAUSP[c(5, 9)] <- c("Drowned while on holiday", "Fall from a ladder")
  attr(adsl$DTHCAUSP, "label") <- "Specify Cause of Death"
  # (a free text two subjects share is still free text: its label says so)
  adsl$DCSREASP <- NA_character_
  adsl$DCSREASP[1:4] <- c("Moved to Spain", "Moved to Spain", "Wife ill", "Wife ill")
  attr(adsl$DCSREASP, "label") <- "Reason Specify"
  # a rare category of a variable that is no free text: one subject has it
  adsl$RACE <- rep(c("WHITE", "ASIAN"), length.out = n)
  adsl$RACE[7] <- "NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER"
  adae <- data.frame(USUBJID = usubjid[1:12], AEDECOD = rep(c("Headache", "Rash"), 6), stringsAsFactors = FALSE)
  adae$AETERM <- c("Bitten by neighbour's dog", "Rash after new soap", "Headache", "Headache", "Fell off bike",
                   "Nausea", "Nausea", "Cough after smoking", "Dizzy at wedding", "Hiccups for 3 days",
                   "Sore thumb", "Headache")
  attr(adae$AETERM, "label") <- "Reported Term for the Adverse Event"
  adlb <- data.frame(USUBJID = usubjid[1:10], PARAMCD = "GLUC", AVAL = NA_real_, stringsAsFactors = FALSE)
  adlb$AVALC <- c("Negative", "Negative", "Positive", "Trace", "Negative", "Positive", "Blood seen in sample 7",
                  "Negative", "Hemolysed, redo", "Trace")
  note <- data.frame(USUBJID = rep(usubjid, each = 8), stringsAsFactors = FALSE)
  note$NOTE <- factor(sprintf("Patient said thing %03d", seq_len(nrow(note))))
  note$PHASE <- factor(rep(c("Screening", "Treatment"), length.out = nrow(note)),
                       levels = c("Treatment", "Screening", "Follow-up"))
  list(adsl = adsl, adae = adae, adlb = adlb, adnote = note)
}
# what must not be found anywhere in what goes out: one subject's words
facts_single <- c("Drowned while on holiday", "Fall from a ladder", "Bitten by neighbour's dog", "Rash after new soap",
                  "Cough after smoking", "Dizzy at wedding", "Hiccups for 3 days", "Sore thumb", "Fell off bike",
                  "Blood seen in sample 7", "Hemolysed, redo", "Patient said thing", "NATIVE HAWAIIAN",
                  "Moved to Spain", "Wife ill")
# the whole body, as the gate looks at it: which of the words are in it
facts_found <- function(words, ...) {
  text <- paste(unlist(list(...)), collapse = "\n")
  words[vapply(words, grepl, NA, x = text, fixed = TRUE)]
}

test_that("the rule: listed with a code list or when two subjects have it; the rest counted", {
  v <- c("A", "A", "B", "B", "C", "D", NA, "")
  key <- c("s1", "s2", "s3", "s4", "s5", "s6", "s7", "s8")
  x <- .ai_values_shown(v, key)
  expect_identical(x$shown, c("A", "B"))
  expect_identical(x$alone, 2L)
  expect_identical(x$text, "A | B | and 2 values, each of one subject")
  # one record twice of one subject is one subject's
  expect_identical(.ai_values_shown(c("A", "A", "B", "B"), c("s1", "s1", "s2", "s3"))$shown, "B")
  # a code list lists every value, a limit on the number and the length still holds
  expect_identical(.ai_values_shown(c("A", "B"), c("s1", "s2"), coded = TRUE)$text, "A | B")
  expect_true(is.na(.ai_values_shown(sprintf("V%03d", rep(1:30, 2)), rep(c("s1", "s2"), 30), max = 15L)$text))
  expect_true(is.na(.ai_values_shown(rep(strrep("x", 41), 4), paste0("s", 1:4), coded = TRUE)$text))
  # no subject key: a record is a subject, the most careful count
  expect_identical(.ai_values_shown(c("A", "A", "B"), NULL)$shown, "A")
  # a factor meets the same limits as text: its levels in their order, the unused none
  f <- factor(c("b", "b", "a", "a", "c"), levels = c("c", "b", "a", "z"))
  expect_identical(.ai_values_shown(f, paste0("s", 1:5))$shown, c("b", "a"))
  expect_true(is.na(.ai_values_shown(factor(sprintf("L%03d", rep(1:320, 2))), rep(c("s1", "s2"), 320))$text))
  # the never-words of a label
  expect_true(all(.ai_free_label(c("Specify Cause of Death", "Reported Term for the AE", "Verbatim", "Investigator Comments",
                                   "Free text", "Other, specify"))))
  expect_false(any(.ai_free_label(c("Sex", "Reason for Discontinuation", "Analysis Value (C)", NA))))
})

test_that("a code twin: the name with N or CD, one to one, not a code a subject; the limits still hold", {
  n <- 40L
  d <- data.frame(USUBJID = paste0("s", seq_len(n)), AVISIT = rep(c("BASELINE", "WEEK 6", "WEEK 12", "WEEK 96"), length.out = n),
                  stringsAsFactors = FALSE)
  d$AVISITN <- c(BASELINE = 0, `WEEK 6` = 6, `WEEK 12` = 12, `WEEK 96` = 96)[d$AVISIT]
  expect_true(.ai_has_twin(d, "AVISIT"))
  expect_true(.ai_has_twin(d, "AVISITN"))
  # PARAM and PARAMCD, the code in the other direction
  p <- data.frame(USUBJID = paste0("s", 1:6), PARAM = rep(c("Alanine", "Glucose"), 3), PARAMCD = rep(c("ALT", "GLUC"), 3),
                  stringsAsFactors = FALSE)
  expect_true(.ai_has_twin(p, "PARAM"))
  # a result with its number, a term with its coded term: no twin
  r <- data.frame(USUBJID = paste0("s", 1:6), AVAL = c(1, 1, 2, 2, 3, 3), AVALC = rep(c("a", "b", "c"), each = 2),
                  AETERM = c("x", "x", "y", "y", "z", "z"), AEDECOD = c("p", "p", "q", "q", "r", "r"), stringsAsFactors = FALSE)
  expect_false(.ai_has_twin(r, "AVALC"))
  expect_false(.ai_has_twin(r, "AETERM"))
  # not one to one
  m <- data.frame(USUBJID = paste0("s", 1:6), ARM = c("a", "a", "b", "b", "c", "c"), ARMCD = c("A", "B", "B", "B", "C", "C"),
                  stringsAsFactors = FALSE)
  expect_false(.ai_has_twin(m, "ARM"))
  # one code a subject: a free text with a running number is no code list
  free <- data.frame(USUBJID = paste0("s", 1:12), COMM = sprintf("words of subject %d", 1:12), COMMN = 1:12, stringsAsFactors = FALSE)
  expect_false(.ai_has_twin(free, "COMM"))
  # the twin of a free-text label never lists; the limits hold for a twin
  dd <- list(adsl = data.frame(USUBJID = rep(paste0("s", 1:40), each = 2), VERB = rep(c("one", "two"), 40), VERBN = rep(1:2, 40),
                               stringsAsFactors = FALSE))
  attr(dd$adsl$VERB, "label") <- "Verbatim"
  s <- tfl_ai_adam_summary(dd)
  expect_no_match(s$text, "VERB \\(char\\) Verbatim: ")
  big <- data.frame(USUBJID = rep(paste0("s", 1:320), 2), TERM = rep(sprintf("T%03d", 1:320), 2), TERMN = rep(1:320, 2),
                    stringsAsFactors = FALSE)
  expect_true(is.na(.ai_md_levels(big$TERM, 15L, big$USUBJID, coded = .ai_has_twin(big, "TERM"))))
})

test_that("the ADaM summary lists no single subject's word, number or level, and every request body holds none", {
  skip_on_cran()
  skip_if_not_installed("haven")
  data <- facts_data()
  s <- tfl_ai_adam_summary(data)
  # nothing of one subject; the shared and the coded stay, the rest said as a number
  expect_identical(facts_found(facts_single, s$text), character())
  # (AETERM's label says "reported term": none listed; AEDECOD, shared, is)
  expect_match(s$text, "AETERM (char) Reported Term for the Adverse Event [missing", fixed = TRUE)
  expect_match(s$text, "AEDECOD (char): Headache | Rash", fixed = TRUE)
  expect_match(s$text, "AVALC (char): Negative | Positive | Trace | and 2 values, each of one subject", fixed = TRUE)
  expect_match(s$text, "RACE (char) .*: ASIAN | WHITE | and 1 value, of one subject")
  expect_match(s$text, "PHASE (char)[^\n]*: Treatment | Screening", fixed = FALSE)
  expect_no_match(s$text, "Follow-up", fixed = TRUE)
  expect_match(s$text, "DTHCAUSP (char) Specify Cause of Death [missing", fixed = TRUE)
  expect_match(s$text, "DCSREASP (char) Reason Specify [missing", fixed = TRUE)
  expect_match(s$text, "NOTE (char) [missing", fixed = TRUE)
  # the same for the metadata of tfl_adam_metadata()
  md <- tfl_adam_metadata(datasets = data)
  expect_identical(facts_found(facts_single, md$levels), character())
  # the whole body: the summary is read from its file into every request
  local_api_run_home()
  d <- api_study()
  tflspec::.ai_write_text(s$text, file.path(d, "ai", "adam_summary.md"))
  conn <- .ai_api_connection_get("claude")
  bodies <- .ai_api_first_bodies(d, conn, tfl_ai_requests(d), "medium", 100L)
  expect_gt(length(bodies), 0L)
  expect_match(paste(unlist(bodies), collapse = "\n"), "AEDECOD (char): Headache | Rash", fixed = TRUE)
  expect_identical(facts_found(facts_single, bodies), character())
})

test_that("an edited ai/adam_summary.md is kept in ai/.backup/ before it is made again, and said", {
  skip_on_cran()
  local_api_run_home()
  d <- api_study()
  book <- system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner")
  skip_if(!nzchar(book))
  msgs <- character()
  catch <- function(x) withCallingHandlers(x, message = function(m) {
    msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  catch(tfl_ai_prepare(d, book, adam = "adam", quiet = TRUE, size = 3L, unit = "toc", overwrite = TRUE))
  f <- file.path(d, "ai", "adam_summary.md")
  # not edited: nothing kept
  msgs <- character()
  r <- catch(tfl_ai_prepare(d))
  expect_null(r$written_kept)
  expect_false(any(grepl("changed by hand", msgs)))
  # edited: kept, named, made again
  cat("<!-- my edit -->\n", file = f, append = TRUE)
  msgs <- character()
  r <- catch(tfl_ai_prepare(d))
  expect_true("ai/adam_summary.md" %in% r$written_kept$files)
  expect_true(any(grepl("ai/adam_summary.md", msgs, fixed = TRUE) & grepl("changed by hand", msgs)))
  kept <- file.path(d, r$written_kept$backup, "ai", "adam_summary.md")
  expect_true(file.exists(kept))
  expect_match(paste(readLines(kept, warn = FALSE), collapse = "\n"), "my edit", fixed = TRUE)
  expect_no_match(paste(readLines(f, warn = FALSE), collapse = "\n"), "my edit", fixed = TRUE)
  # a stop comes before anything is replaced: add = TRUE with the reports asked for already
  cat("<!-- my edit 2 -->\n", file = f, append = TRUE)
  expect_error(tfl_ai_prepare(d, add = TRUE), "already asked for")
  expect_match(paste(readLines(f, warn = FALSE), collapse = "\n"), "my edit 2", fixed = TRUE)
})

test_that("files nobody edited are not said to be, whatever changed in the data; a step that stops keeps an edited one", {
  skip_on_cran()
  local_api_run_home()
  d <- api_study()
  f <- file.path(d, "ai", "adam_summary.md")
  # (the data changed: the summary is another, no one edited it)
  x <- file.path(d, "adam", "adsl.xpt")
  a <- haven::read_xpt(x)
  a$NEWVAR <- "one"
  haven::write_xpt(a, x)
  r <- suppressMessages(tfl_ai_prepare(d))
  expect_match(paste(readLines(f), collapse = "\n"), "NEWVAR", fixed = TRUE)
  expect_null(r$written_kept)
  expect_identical(list.files(file.path(d, "ai", ".backup"), "adam_summary", recursive = TRUE), character())
  # edited, and the preparation stops half-way
  cat("<!-- mine -->\n", file = f, append = TRUE)
  testthat::with_mocked_bindings(
    expect_error(suppressMessages(tfl_ai_prepare(d)), "stopped here"),
    .ai_general_write = function(...) stop("stopped here"))
  kept <- list.files(file.path(d, "ai", ".backup"), "adam_summary", recursive = TRUE, full.names = TRUE)
  expect_length(kept, 1L)
  expect_match(paste(readLines(kept), collapse = "\n"), "<!-- mine -->", fixed = TRUE)
})

# A study as an earlier version prepared it: no checksum of its summary, which lists one person's words
old_summary_study <- function(edited = FALSE, env = parent.frame()) {
  d <- api_study(env)
  f <- file.path(d, "ai", "agent_inputs.yml")
  y <- yaml::read_yaml(f)
  y$kit_md5$written <- NULL
  tflspec::.yaml_write(y, f)
  s <- file.path(d, "ai", "adam_summary.md")
  cat("OCCUR (char): words of one person\n", file = s, append = TRUE)
  at <- as.POSIXct(attr(tfl_ai_prepare_settings(d), "written"))
  Sys.setFileTime(s, if (edited) at + 3600 else at)
  d
}
old_summary_text <- function(d) paste(readLines(file.path(d, "ai", "adam_summary.md"), warn = FALSE), collapse = "\n")
old_summary_kept <- function(d) list.files(file.path(d, "ai", ".backup"), "adam_summary", recursive = TRUE, full.names = TRUE)

test_that("a summary of an earlier version is made again before a send; the dialog says it first, and that edits are kept", {
  skip_on_cran()
  local_api_run_home()
  t <- function(x) x
  html <- function(x) paste(as.character(x), collapse = "")
  # nobody edited it
  d <- old_summary_study()
  note <- .ai_summary_ready(d)
  expect_false(note$edited)
  expect_no_match(old_summary_text(d), "words of one person", fixed = TRUE)
  expect_match(old_summary_text(d), "TRT01A (char)", fixed = TRUE)
  expect_match(paste(readLines(old_summary_kept(d)), collapse = "\n"), "words of one person", fixed = TRUE)
  expect_match(html(.ai_summary_said(note, t)), "was made again from the data", fixed = TRUE)
  # (the app does not look what the old one holds)
  expect_match(html(.ai_summary_said(note, t)), "may list values of single subjects", fixed = TRUE)
  expect_match(html(.ai_summary_said(note, t)), note$backup, fixed = TRUE)
  expect_no_match(html(.ai_summary_said(note, t)), "may have been changed", fixed = TRUE)
  # edited after the study was prepared: said, with the word to look first
  d <- old_summary_study(edited = TRUE)
  note <- .ai_summary_ready(d)
  expect_true(note$edited)
  expect_match(html(.ai_summary_said(note, t)), "It may have been changed after the study was prepared; it is kept as it was in ai/.backup/", fixed = TRUE)
  expect_match(html(.ai_summary_said(note, t)), "Look at the new one before you send", fixed = TRUE)
  # (said again in the next dialog, until a send starts; made once: what a person then edits stays)
  cat("<!-- a value taken out -->\n", file = file.path(d, "ai", "adam_summary.md"), append = TRUE)
  expect_identical(.ai_summary_ready(d), note)
  expect_match(old_summary_text(d), "a value taken out", fixed = TRUE)
  expect_length(old_summary_kept(d), 1L)
  .ai_summary_note(d, NULL)
  expect_null(.ai_summary_ready(d))
  # a study of this version: nothing said
  expect_null(.ai_summary_ready(api_study()))
  # the dialogs have it
  can <- list(n = 1L, pick = "a", conn = list(name = "c", model = "m"), before = FALSE)
  expect_match(html(.ai_jobs_modal(can, FALSE, identity, t, summary = note)), "ai-summary-renewed", fixed = TRUE)
  expect_match(html(.ai_fix_modal("T-1", list(request = "r", text = "x", tokens = 1), can$conn, FALSE, identity, t, summary = note)),
               "ai-summary-renewed", fixed = TRUE)
})

test_that("the data not there: the dialog and the send say what to do, and nothing goes out", {
  skip_on_cran()
  local_api_run_home()
  d <- old_summary_study()
  seen <- local_api_mock(list())
  unlink(list.files(file.path(d, "adam"), full.names = TRUE))
  e <- .ai_summary_ready(d)
  expect_match(paste(as.character(.ai_summary_said(e, function(x) x)), collapse = ""), "ADaM files back where they were, or prepare the study again", fixed = TRUE)
  # each dialog before a send: why, the files, "Close"; no "Send", no other word on what is sent
  t <- function(x) x
  html <- function(x) paste(as.character(x), collapse = "")
  can <- list(n = 1L, pick = "a", conn = list(name = "c", model = "m"), before = TRUE)
  dialogs <- list(
    function(note) .ai_jobs_modal(can, FALSE, identity, t, unread = "ADSL", summary = note),
    function(note) .ai_jobs_modal(c(can, list(rest = "a")), TRUE, identity, t, unread = "ADSL", summary = note),
    function(note) .ai_questions_modal("a", can$conn, identity, t, d, unread = "ADSL", summary = note),
    function(note) .ai_fix_modal("T-1", list(request = "r", text = "x", tokens = 1), can$conn, FALSE, identity, t, unread = "ADSL", summary = note))
  for (m in dialogs) {
    x <- html(m(e))
    expect_no_match(x, ">Send</button>|_go\"")
    expect_match(x, ">Close</button>", fixed = TRUE)
    expect_match(x, "Files that could not be read: ADAE", fixed = TRUE)
    expect_no_match(x, "These datasets could not be read", fixed = TRUE)
    # (nothing is sent: no word on what is, that it goes on or what it costs)
    expect_no_match(x, "The API is sent|The send goes on|costs once more\\.</div>")
    x <- html(m(NULL))
    expect_match(x, "_go\"")
    expect_match(x, "These datasets could not be read: ADSL", fixed = TRUE)
  }
  # and the question to the AI, in its place on the page: nothing to press
  ask <- function(...) {
    out <- NULL
    shiny::testServer(function(input, output, session) ai_ask_server("q", d, "demographics-1", "Q1", function(...) NULL, t = t, session = session), {
      session$setInputs(`q-open` = 1)
      out <<- list(go = html(output$`q-go`$html), own = html(output$`q-own`$html))
    })
    out
  }
  x <- testthat::with_mocked_bindings(ask(), .ai_api_ask_question = function(...) list(id = "Q1", request = "demographics-1", text = "?"),
                                      tfl_ai_api_ask = function(...) list(tokens = 10))
  expect_match(x$go, "ai-summary-renewed", fixed = TRUE)
  expect_no_match(paste(x$go, x$own), "<button")
  for (f in c(tfl_ai_api_run, tfl_ai_api_start)) {
    x <- expect_error(suppressMessages(f(d, requests = "demographics-1", connection = "claude")), class = "error")
    expect_match(conditionMessage(x), "nothing was sent or built", fixed = TRUE)
    expect_match(conditionMessage(x), "may list values of single subjects", fixed = TRUE)
    expect_match(conditionMessage(x), "Put the study's ADaM files back where they were, or prepare the study again", fixed = TRUE)
  }
  expect_length(seen$bodies, 0L)
  expect_match(old_summary_text(d), "words of one person", fixed = TRUE)
})

test_that("a send by R says it as a message and goes with the new summary; one under way leaves it; the start of a send ends the word", {
  skip_on_cran()
  local_api_run_home()
  d <- old_summary_study(edited = TRUE)
  good <- api_study_cache$good[["T-14-1-1"]]
  seen <- local_api_mock(list(`demographics-1` = list(api_reply(draft_reply("T-14-1-1", good)))))
  said <- character()
  withCallingHandlers(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"), message = function(m) {
    said <<- c(said, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  expect_true(any(grepl("tfl_ai_api_run(): made again from the data", said, fixed = TRUE) & grepl("ai/adam_summary.md", said, fixed = TRUE)))
  expect_length(seen$bodies, 1L)
  expect_no_match(paste(unlist(seen$bodies), collapse = "\n"), "words of one person", fixed = TRUE)
  # the check of a send under way, and a run in the send's own process
  d <- old_summary_study()
  withr::with_options(list(tflplanner.ai_kit_keep = TRUE), suppressMessages(tfl_ai_run(d, rtf = FALSE)))
  expect_match(old_summary_text(d), "words of one person", fixed = TRUE)
  # by R alone it is made
  suppressMessages(tfl_ai_run(d, rtf = FALSE))
  expect_no_match(old_summary_text(d), "words of one person", fixed = TRUE)
  expect_false(is.null(.ai_summary_note(d)))
  testthat::local_mocked_bindings(.ai_api_job_spawn = function(log, study_dir) list(get_pid = function() NA_integer_), .record_run = function(...) NULL)
  suppressMessages(tfl_ai_api_start(d, requests = "demographics-1", connection = "claude"))
  expect_null(.ai_summary_note(d))
})

test_that("with the instruction files made again when a study is opened: named among the replaced, and the next dialog says it", {
  skip_on_cran()
  local_api_run_home()
  d <- old_summary_study(edited = TRUE)
  r <- suppressMessages(tfl_ai_refresh_agents(d))
  expect_true("ai/adam_summary.md" %in% attr(r, "replaced"))
  expect_no_match(old_summary_text(d), "words of one person", fixed = TRUE)
  expect_length(old_summary_kept(d), 1L)
  note <- .ai_summary_ready(d)
  expect_true(note$edited)
  expect_identical(note$backup, attr(r, "backup"))
  expect_true(file.exists(file.path(d, note$backup, "ai", "adam_summary.md")))
})

# The facts of a made-up study for the messages' tests: terms of one subject, a
# free text by its label, sites, a level with a code list
facts_frames <- function() {
  id <- sprintf("ZZ-9-%03d", 1:12)
  ae <- data.frame(USUBJID = id, AEDECOD = c("Bite", "Rash", "Headache", "Headache", "Fall", "Nausea", "Nausea", "Hiccups", "Pain", "Dizziness", "Cough", "Sneeze"),
                   AESEV = c("MILD", "MILD", "very bad indeed", rep("MILD", 9)), SITEID = rep(c("101", "102"), 6), stringsAsFactors = FALSE)
  ae$AETERM <- c("Bitten by dog", "Rash after soap", "Headache", "Headache", "Fell off bike", "Nausea", "Nausea", "Hiccups 3 days",
                 "Sore thumb", "Dizzy at wedding", "Cough", "Sneeze")
  attr(ae$AETERM, "label") <- "Reported Term for the Adverse Event"
  # (another dataset first, without these: the label is AETERM's own)
  list(sets = list(.ai_facts_of(data.frame(USUBJID = id, SEX = "F")), .ai_facts_of(ae)),
       codelists = list(AESEV = c(MILD = "Mild", MODERATE = "Moderate")))
}

test_that("a message that lists values of the data: the shared ones named, the others as a number, by the check's own sentence", {
  testthat::local_mocked_bindings(.ai_study_facts_of = function(study_dir) facts_frames())
  # (the sentences as tflspec makes them: a change there shows here)
  tpl <- getFromNamespace(".check_sentences", "tflspec")
  says <- function(var, k = "K36_more") {
    sprintf(tpl[[k]], paste0(var, " == \"COVID\""), var, "\"COVID\"", "\"Bitten by dog\", \"Rash after soap\"")
  }
  # (the sentence that lists all the values, and the one that says "and others": the same rule)
  for (k in c("K36", "K36_more")) {
    said <- .ai_values_said(says("AETERM", k), "x")
    expect_match(said, "The values there are 8 values, each of one subject and 2 values, not listed. Change it with", fixed = TRUE)
    expect_no_match(said, "Bitten|soap", info = k)
  }
  there <- function(var) sub("[.] Change it with.*$", "", sub("^.*The values there are ", "", .ai_values_said(says(var), "x")))
  expect_identical(there("AEDECOD"), "\"Headache\", \"Nausea\" and 8 values, each of one subject")
  # free text: numbers alone, also for a term two subjects share
  expect_identical(there("AETERM"), "8 values, each of one subject and 2 values, not listed")
  # the study's own code list is known to the AI
  expect_identical(there("AESEV"), "\"MILD\", \"MODERATE\" and 1 value, of one subject")
  expect_identical(there("SITEID"), "not listed")
  expect_identical(there("NOSUCH"), "not listed")
  # a text with several findings, each line by itself
  two <- .ai_values_said(paste("Fix the draft:", says("AEDECOD"), "- another", says("AETERM"), sep = "\n"), "x")
  expect_no_match(two, "Bitten|soap")
  expect_length(gregexpr("each of one subject", two)[[1L]], 2L)
  expect_match(two, "\n- another\n", fixed = TRUE)
  # a sentence of a form not known here: nothing of its values
  expect_identical(.ai_values_said("The values there are \"Bitten by dog\"", "x"), "The values there are not listed.")
  expect_identical(.ai_values_said(c("nothing to say", NA), "x"), c("nothing to say", NA))
})

test_that("a study's code list taken by name: a value of one subject in its sentences is only counted", {
  testthat::local_mocked_bindings(.ai_study_facts_of = function(study_dir) facts_frames())
  tpl <- getFromNamespace(".check_sentences", "tflspec")
  values <- "\"Headache\", \"Bite\", \"Nausea\", \"Fall\", \"Sneeze\""
  told <- "\"Headache\", \"Nausea\" and 3 values, not listed"
  for (k in c("K31_unlisted", "K31_unlisted_more", "K31_none", "K31_none_more")) {
    args <- if (grepl("_none", k)) c("AEDECOD", "AEDECOD", values) else c("AEDECOD", values, "AEDECOD")
    message <- do.call(sprintf, c(list(tpl[[k]]), as.list(args)))
    said <- .ai_values_said(message, "x")
    more <- if (grepl("_more$", k)) " and others" else ""
    expect_identical(said, sub(paste0(values, more), paste0(told, more), message, fixed = TRUE), info = k)
    expect_no_match(said, "Bite|Fall|Sneeze", info = k)
    # two of them on one line, after a report's id
    two <- .ai_values_said(paste0("T-1: ", message, " ", message), "x")
    expect_no_match(two, "Bite|Fall|Sneeze", info = k)
    # free text: numbers alone; a variable nothing is known of: the same
    for (var in c("AETERM", "NOSUCH")) {
      none <- .ai_values_said(gsub("AEDECOD", var, message, fixed = TRUE), "x")
      expect_match(none, "5 values, not listed", fixed = TRUE, info = k)
      expect_no_match(none, "Headache|Nausea|Bite", info = k)
    }
  }
})

test_that("a value with a line break in such a sentence: nothing of the values goes, on no line", {
  testthat::local_mocked_bindings(.ai_study_facts_of = function(study_dir) facts_frames())
  tpl <- getFromNamespace(".check_sentences", "tflspec")
  values <- "\"Headache\", \"Bitten\nby dog\", \"Rash\r\nafter soap\""
  k36 <- function(k) sprintf(tpl[[k]], "AETERM == \"COVID\"", "AETERM", "\"COVID\"", values)
  k31 <- function(k) {
    args <- if (grepl("_none", k)) c("AETERM", "AETERM", values) else c("AETERM", values, "AETERM")
    do.call(sprintf, c(list(tpl[[k]]), as.list(args)))
  }
  messages <- c(vapply(c("K36", "K36_more"), k36, ""),
                vapply(c("K31_unlisted", "K31_unlisted_more", "K31_none", "K31_none_more"), k31, ""))
  for (k in names(messages)) {
    said <- .ai_values_said(messages[[k]], "x")
    expect_no_match(said, "Bitten|by dog|Rash|after soap|Headache", info = k)
    expect_match(said, "not listed", fixed = TRUE, info = k)
  }
  # a whole line that stands before the sentence stays
  two <- .ai_values_said(paste0("Fix the draft:\n", messages[["K31_unlisted"]]), "x")
  expect_match(two, "^Fix the draft:\n")
  expect_no_match(two, "Bitten|by dog|Rash|after soap")
})

test_that("the check's notes on PARAM's texts: the codes and the datasets go, no text, on no line", {
  testthat::local_mocked_bindings(.ai_study_facts_of = function(study_dir) facts_frames())
  tpl <- getFromNamespace(".check_sentences", "tflspec")
  skip_if_not("param_texts" %in% names(tpl), "this tflspec has no such note")
  two <- function(text) sprintf(tpl[["param_texts"]], "ALT", "2", "ADLB, ADVS", text)
  same <- function(text) sprintf(tpl[["param_same"]], "ALT, ALTL", text, "ADLB")
  expect_identical(.ai_values_said(two("Alanine (U/L); Alanine (old) in serum"), "x"),
                   "PARAMCD `ALT`: PARAM has 2 texts in ADLB, ADVS (not listed), so the code is shown.")
  expect_identical(.ai_values_said(same("Alanine (U/L) in serum"), "x"),
                   paste0("PARAMCD ALT, ALTL: one and the same PARAM (not listed) in ADLB, so a code of them that no ",
                          "code list labels is shown as it is."))
  for (m in c(two("Alanine\nin serum; ALT"), same("Alanine\nin serum"), paste("T-1:", two("Alanine"), same("Alanine")))) {
    expect_no_match(.ai_values_said(m, "x"), "Alanine|serum")
  }
})

test_that("the other messages with values: a build's list, a level of the worst, what one subject has here and there", {
  testthat::local_mocked_bindings(.ai_study_facts_of = function(study_dir) facts_frames(), .ai_subject_ids = function(study_dir) .ai_no_ids,
                                  .ai_known_words = function(study_dir) "")
  b <- "the ARD: `responders`: CRR is not a value of AEDECOD; its values are Bite, Rash, Headache. A value no subject has is named in the report's code list (codelists: AEDECOD)."
  expect_match(.ai_values_said(b, "x"), "its values are Headache, Nausea and 8 values, each of one subject. A value no subject has", fixed = TRUE)
  w <- getFromNamespace(".worst_outside_text", "tflspec")
  one <- w("AESEV", "MILD", c("MILD", "very bad indeed"))
  expect_match(one, "the level very bad indeed", fixed = TRUE)
  expect_match(.ai_values_said(one, "x"), "1 record has the level (one subject's value), which is not in worst_levels (MILD)", fixed = TRUE)
  two <- .ai_values_said(w("AESEV", "MILD", c("very bad indeed", "MODERATE", "MODERATE")), "x")
  expect_match(two, ": MODERATE (2 records), (one subject's value) (1 record); add", fixed = TRUE)
  h <- "the header N (BIGN) counts ADSL's TRT01A and analysis X counts ADAE's: they differ for 1 subject of the data (ZZ-9-001: Drug in ADSL, Placebo in ADAE), counted under another group than in the N."
  expect_match(.ai_values_said(h, "x"), "they differ for 1 subject of the data, counted under another group", fixed = TRUE)
  # the gate does it for all that is sent or written for the agent; a person's screen keeps the check's own rows
  g <- .ai_gate("x")
  expect_no_match(g(b), "Bite")
  expect_no_match(g(h, quoted = FALSE), "Drug in ADSL", fixed = TRUE)
  expect_identical(g(h, quoted = FALSE, values = FALSE), h)
})

test_that("an analysis by subject, however it is written, is no summary; one of groups is", {
  r <- function(x) structure(x, class = "tfl_r")
  by <- function(..., data = NULL) .ai_by_subject(list(data = data, ard = list(analyses = list(list(id = "A", method = "continuous", ...)))))
  expect_true(by(by = list("TRT01A", "USUBJID"), variables = list("CHG")))
  expect_true(by(by = "TRT01A | USUBJID"))
  expect_true(by(strata = "SUBJID"))
  expect_true(by(by = list("PATIDN")))
  expect_true(by(ards = list(list(by = list("TRT01A")), list(by = list("USUBJID")))))
  expect_true(by(args = r("by = USUBJID")))
  expect_true(by(args = r("strata = c(TRT01A, USUBJID), x = 1")))
  # a column made from the subject's, here or in the data's rows, also by way of another
  expect_true(by(by = list("LINE"), derive = "LINE = USUBJID"))
  expect_true(by(by = list("LINE"), data = list(list(id = "d", derive = "LINE = paste(SITEID, SUBJID)"))))
  expect_true(by(by = list("ROW"), data = list(list(id = "d", then = r("dplyr::mutate(LINE = USUBJID) |> dplyr::mutate(ROW = LINE)")))))
  expect_true(by(by = list("LINE"), derive = list(LINE = "USUBJID")))
  # what cannot be read
  expect_true(by(args = r("by = (")))
  # code of one's own: by what it writes, else by its ARD (the next test)
  own <- function(code) list(ard = list(analyses = list(list(id = "A", method = "custom", code = r(code)))))
  expect_true(.ai_by_subject(own("cards::ard_summary(d, by = USUBJID, variables = CHG)")))
  expect_false(.ai_by_subject(own("cardx::ard_categorical_ci(d, by = TRT01A, variables = resp)")))
  expect_true(.ai_has_custom(own("f(x)")))
  # groups; the subject as what is counted
  expect_false(by(by = list("TRT01A", "AVISIT"), variables = list("CHG")))
  expect_false(by(by = list("TRT01A"), variables = list("AEDECOD"), args = r("id = USUBJID, over_variables = TRUE")))
  expect_false(by(by = list("SITEGR1"), derive = "FL = !is.na(CHG)"))
  expect_false(.ai_by_subject(list()))
})

test_that("an id anywhere in a figure stops its picture: a strip, another panel's axis, any legend, a title over several plots", {
  skip_if_not_installed("ggplot2")
  id <- sprintf("ZZ-9-%03d", 1:12)
  ids <- .ai_ids_of(data.frame(USUBJID = id))
  d <- data.frame(id = id, y = 1:12, k = 1:2)
  p <- function(...) ggplot2::ggplot(d, ggplot2::aes(y, y, ...)) + ggplot2::geom_col()
  goes <- function(x, i = ids) !.ai_no_picture %in% .ai_fig_facts(x, i, summary = TRUE)
  expect_true(goes(p()))
  expect_false(goes(p() + ggplot2::facet_wrap(~id)))
  expect_false(goes(p(alpha = id)))
  expect_false(goes(p() + ggplot2::labs(tag = "ZZ-9-003")))
  expect_false(goes(p() + ggplot2::geom_text(ggplot2::aes(label = id))))
  second <- data.frame(x = c("a", "ZZ-9-004"), k = 1:2, y = 1)
  expect_false(goes(ggplot2::ggplot(second, ggplot2::aes(x, y)) + ggplot2::geom_col() + ggplot2::facet_wrap(~k, scales = "free_x")))
  # ids that are plain numbers: after the word, in a title
  n <- .ai_ids_of(data.frame(USUBJID = as.character(1001:1012)))
  expect_false(goes(p() + ggplot2::labs(title = "Subject: 1001"), n))
  expect_true(goes(p() + ggplot2::labs(title = "Week 24, N = 12"), n))
  # one that cannot be looked at
  expect_false(goes(p() + ggplot2::aes(colour = stop("no"))))
  if (requireNamespace("patchwork", quietly = TRUE)) {
    expect_true(goes(patchwork::wrap_plots(p(), p())))
    expect_false(goes(patchwork::wrap_plots(p(), p()) + patchwork::plot_annotation(title = "Subject ZZ-9-003")))
  }
})

test_that("a picture of groups stays here when it draws a value one subject has, and its facts say why; a shared or coded one goes", {
  skip_if_not_installed("ggplot2")
  d <- data.frame(race = c("WHITE", "ASIAN", "NATIVE ISLANDER"), y = 1:3)
  p <- ggplot2::ggplot(d, ggplot2::aes(y, race)) + ggplot2::geom_col()
  f <- function(x, alone) .ai_fig_facts(x, .ai_no_ids, summary = TRUE, alone = alone)
  goes <- function(...) !.ai_no_picture %in% f(...)
  expect_true(goes(p, character()))
  expect_true(goes(p, "Rash"))
  x <- f(p, "NATIVE ISLANDER")
  expect_true(.ai_no_picture %in% x)
  expect_true("A value that one subject has is drawn in it (a label of an axis, a legend, a panel or a title)." %in% x)
  expect_no_match(paste(x, collapse = "\n"), "ISLANDER")
  expect_false(goes(ggplot2::ggplot(d, ggplot2::aes(y, y, fill = race)) + ggplot2::geom_col(), "native islander"))
  expect_false(goes(ggplot2::ggplot(d, ggplot2::aes(y, y)) + ggplot2::geom_col() + ggplot2::facet_wrap(~race), "NATIVE ISLANDER"))
  expect_false(goes(p + ggplot2::scale_y_discrete(labels = c("a", "b", "c")) + ggplot2::labs(title = "Of NATIVE ISLANDER"), "NATIVE ISLANDER"))
  # (a part of a longer label that several have is not that value)
  expect_true(goes(p, "NATIVE"))
  # an id: said as one
  expect_true("A subject's ID is drawn in it." %in% .ai_fig_facts(p, list(subject = "WHITE", all = "WHITE"), summary = TRUE))
})

test_that("a figure held back tells no word made from the data; what the study's files say stays", {
  skip_if_not_installed("ggplot2")
  d <- data.frame(y = 1:4, who = c("67/M/WHITE", "45/F/ASIAN", "80/F/WHITE", "51/M/BLACK"), arm = c("Drug X", "Control"))
  p <- ggplot2::ggplot(d, ggplot2::aes(y, who, colour = arm)) + ggplot2::geom_point() +
    ggplot2::labs(title = "Best change", subtitle = "67-year-old male, Drug X", caption = "Safety Population")
  f <- paste(.ai_fig_facts(p, .ai_no_ids, known = "title: Best change\narms: Drug X | Control\nSafety Population"), collapse = "\n")
  expect_no_match(f, "67|WHITE|ASIAN|year-old")
  expect_match(f, "- title: Best change", fixed = TRUE)
  expect_match(f, "- subtitle: (made from the data, not shown)", fixed = TRUE)
  expect_match(f, "- colour: Control, Drug X", fixed = TRUE)
  expect_match(f, "4 labels of the data not shown", fixed = TRUE)
  # nothing known: no word at all
  expect_no_match(paste(.ai_fig_facts(p, .ai_no_ids), collapse = "\n"), "Drug X|Best change")
})

test_that("the summary: no code of a running number, no single word with the number 1, no sample of results; the visits' and arms' codes stay", {
  id <- sprintf("s%02d", 1:40)
  d <- data.frame(USUBJID = id, ARM = rep(c("Drug", "Placebo"), 20), ARMCD = rep(c("D", "P"), 20), stringsAsFactors = FALSE)
  d$OCC <- NA
  d$OCC[1:6] <- paste("words of person", letters[1:6])
  d$OCCN <- NA
  d$OCCN[1:6] <- 1:6
  d$NOTE1 <- NA
  d$NOTE1[3] <- "Pregnant sister moved in"
  d$NOTE1N <- ifelse(is.na(d$NOTE1), NA, 1)
  lb <- data.frame(USUBJID = id, PARAMCD = "X", AVALC = sprintf("%.1f", rep(1:20, 2)), stringsAsFactors = FALSE)
  s <- tfl_ai_adam_summary(list(adsl = d, adlb = lb))$text
  expect_no_match(s, "words of person|Pregnant")
  expect_match(s, "ARMCD (char): D | P [codes: D = Drug | P = Placebo]", fixed = TRUE)
  expect_match(s, "AVALC (char) [missing: none]", fixed = TRUE)
})

test_that("a table of groups names no category one subject has; its numbers, its indent and the shell's own words stay", {
  skip_if_not_installed("rtfreporter")
  df <- data.frame(Race = c("Race, n (%)", "    WHITE", "    NATIVE ISLANDER", "    ASIAN"), Drug = c("", "10 (50.0)", "1 (5.0)", "9 (45.0)"))
  doc <- rtfreporter::rtf_document() |> rtfreporter::rtf_tables(list(T1 = df), titles = "Race of NATIVE ISLANDER and others")
  x <- .ai_table_facts(doc, "T-1", .ai_no_ids, alone = "NATIVE ISLANDER")
  expect_true("      (one subject's value) | 1 (5.0)" %in% x)
  expect_true("      WHITE | 10 (50.0)" %in% x)
  expect_no_match(paste(x, collapse = "\n"), "ISLANDER")
  # (nothing to hide: the same as before)
  expect_identical(.ai_table_facts(doc, "T-1", .ai_no_ids, alone = character()), .ai_table_facts(doc, "T-1"))
})

test_that("an ARD tells whether it is a row a subject: ids, one record a level, as many levels as subjects, the same row again", {
  ids <- list(subject = sprintf("ZZ-9-%03d", 1:40), all = character())
  ard <- function(level, N = NULL, stat = seq_along(level), variable = "CHG") {
    k <- length(level)
    one <- function(name, s) data.frame(group1 = "G", group1_level = I(as.list(level)), variable = variable, stat_name = name, stat = I(as.list(s)))
    rbind(one("mean", stat), if (!is.null(N)) one("N", rep_len(N, k)))
  }
  arms <- ard(c("Drug", "Placebo"), c(20, 19))
  expect_false(.ai_ard_by_subject(arms, ids, 40L))
  # many groups of several records each (terms, visits), and few small ones
  expect_false(.ai_ard_by_subject(ard(sprintf("Term %d", 1:30), c(1, 2, 5)), ids, 40L))
  expect_false(.ai_ard_by_subject(ard(c("a", "b", "c"), 1), ids, 40L))
  # ids; a running number in their place; as many levels as a dataset has subjects
  expect_true(.ai_ard_by_subject(ard(ids$subject[1:3], c(4, 4, 4)), ids, 40L))
  expect_true(.ai_ard_by_subject(ard(sprintf("line %d", 1:12), 1), ids, 40L))
  expect_true(.ai_ard_by_subject(ard(sprintf("line %d", 1:40), 3), ids, 40L))
  # records under one key
  expect_true(.ai_ard_by_subject(ard(rep("Drug", 12), stat = 1:12), ids, 40L))
  # none made, or no ARD: not known
  expect_true(.ai_ard_by_subject(NULL, ids, 40L))
  expect_true(.ai_ard_by_subject(data.frame(x = 1), ids, 40L))
})

test_that("t_response, whose analyses are code of their own, sends its rows; one of a line a subject does not", {
  skip_on_cran()
  for (p in c("haven", "cardx", "ratesci")) skip_if_not_installed(p)
  local_api_run_home()
  d <- api_study()
  y <- yaml::read_yaml(file.path(d, "study.yml"))
  y$ai$review <- NULL
  write_study_yml(d, y)
  f <- file.path(d, "ai", "spec", "outputs", "T-14-2-1.yml")
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  facts <- function(lines) {
    writeLines(c("spec_version: 3", "id: T-14-2-1", "kind: table", "label: Response", lines), f)
    r <- suppressWarnings(suppressMessages(tfl_ai_run(d, requests = "efficacy-1")))$reports
    r <- r[r$output_id == "T-14-2-1", ]
    expect_identical(r$rtf_problem, NA_character_)
    readLines(file.path(d, sub("[.]rtf$", "-facts.txt", r$rtf)), encoding = "UTF-8")
  }
  x <- facts(c("template: {name: tflspec_v1/t_response, population: ITT, param: BOR, by: TRT01P, ref_group: Control, rows: [rate, diff, odds_ratio, pvalue]}"))
  expect_false(.ai_rows_hidden %in% x)
  expect_true("Rows:" %in% x)
  expect_true(any(grepl("Responders, n (%) | ", x, fixed = TRUE)))
  x <- facts(c("template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
               "data: [{id: lb, from: ADLB, population: SAF, where: !r 'PARAMCD == \"ALT\" & ABLFL == \"Y\"', derive: 'ROW = sprintf(\"line %03d\", dplyr::row_number())'}]",
               "analysis: [{id: M, method: custom, data: lb, code: !r 'cards::ard_summary(lb, by = ROW, variables = AVAL)'}]",
               "content: [{table_plan: {cols: variable, rows: {group1: ROW}}}, {plan_cells: {continuous: {Mean: '{mean:.1f}'}}}]"))
  expect_true(.ai_rows_hidden %in% x)
  expect_false("Rows:" %in% x)
})

test_that("the words one subject alone has: not one that others have in another case or dataset, a coded one, or one the study's files say", {
  ae <- data.frame(USUBJID = sprintf("s%02d", 1:12), AEDECOD = c("Alopecia", rep("Rash", 6), rep("Alopecia", 3), "Sock allergy", "Zoster"),
                   AETERM = c("ALOPECIA", rep("RASH", 6), "Hair loss", rep("alopecia", 2), "allergic to socks", "zoster"), stringsAsFactors = FALSE)
  ae$VIS <- c("Week 1", rep("Week 2", 11))
  ae$VISN <- c(1, rep(2, 11))
  sets <- list(.ai_facts_of(ae), .ai_facts_of(data.frame(USUBJID = sprintf("s%02d", 1:12), CAT = rep(c("Zoster", "x"), 6))))
  testthat::local_mocked_bindings(.ai_study_facts_of = function(study_dir) list(sets = sets), .ai_known_words = function(study_dir) "shell: Hair loss")
  expect_setequal(.ai_alone_words("x"), c("Sock allergy", "allergic to socks"))
  # (Week 1, of one subject, has its number: the visits are a code list)
})

test_that("a message to the AI has the number of the subjects it names, ids of numbers too; other numbers stay", {
  data <- function(id) {
    data.frame(USUBJID = id, DOSE = rep(c(1001, 5), 6), AVISITN = rep(1:2, 6), GRP = rep(c("1002", "2"), 6), stringsAsFactors = FALSE)
  }
  said <- function(x, id, quoted = FALSE) {
    testthat::local_mocked_bindings(.ai_subject_ids = function(study_dir) c(.ai_ids_of(data(id)), list(unread = character(), n = 1L)),
                                    .ai_known_words = function(study_dir) "")
    .ai_gate(NULL)(x, quoted = quoted)
  }
  number <- as.character(1001:1012)
  text <- sprintf("DMY-001-205-%04d", 1:12)
  for (id in list(number, text)) {
    s <- function(x, ...) said(sprintf(x, id[1L], id[2L], id[3L]), id, ...)
    expect_identical(s("subjects %s, %s and %s have no baseline"), "subjects <3 subjects> have no baseline")
    expect_identical(s("USUBJID %s, %s, %s: two arms"), "USUBJID <3 subjects>: two arms")
    expect_identical(s("no value for patients: \"%s\"; \"%s\""), "no value for patients: <2 subjects>")
    expect_identical(s("2 subjects have more (the first: %s)"), "2 subjects have more (the first: <subject>)")
    # (a message of a build, whose quoted values go too)
    expect_identical(s("no value for patients: \"%s\", \"%s\"; see \"x y\"", quoted = TRUE), "no value for patients: <2 subjects>; see \"<value>\"")
    # rtfreporter's two texts on a cell, whole and on one line
    for (q in c("'", "‘")) {
      e <- if (q == "'") "'" else "’"
      x <- s(paste0("Two rows reach one cell with different values of ", q, "mean", e, ":\n  cell  : rowlabel = ", q, "%s", e,
                    ", column ", q, "A", e, "\n  values: ", q, "1003", e, ", ", q, "7", e))
      expect_match(x, "rowlabel = .?<subject>.?, column .A.\n", perl = TRUE)
      expect_match(x, paste0("values: ", q, "1003"), fixed = TRUE)
      x <- s(paste0("in the same cell.   cell        : lab = ", q, "%s", e, ", column ", q, "%s", e, "   first value : ", q, "1003", e))
      expect_match(x, "lab = .?<subject>.?, column ", perl = TRUE)
      expect_match(x, paste0("first value : ", q, "1003"), fixed = TRUE)
    }
  }
  # numbers that are no subject's: as they were
  same <- c("The table has 1004 rows (N = 1002), week 1003, dose 1001 mg; line 1001 of the data",
            "number of subjects 1003 in ADSL, 1004 in ADAE", "2 subjects: 1005 records, 1006 rows", "subjects 1001 of 1012",
            "1002 subjects have 1003 values", "the rate of subjects: 1001.5 and 1002%", "site ID 1001, 1002",
            # a number whose name is another variable of the data, or a column that is its value
            "  cell        : DOSE = '1001', AVISITN = '1', column '1002'", "`widths` = '1003'",
            "no subject, and 1001 to go")
  for (x in same) expect_identical(said(x, number), x)
  # (a list as far as it is of ids)
  expect_identical(said("subjects 1001, 1002, 2050", number), "subjects <2 subjects>, 2050")
})

# ---- a sentence of no known form -----------------------------------------------

# Two made-up datasets: values of one subject and of several, a free text, a
# variable with a code list, numbers and a parameter's codes
rest_facts <- function(unread = FALSE) {
  id <- sprintf("ZZ-9-%03d", 1:8)
  sl <- data.frame(USUBJID = id, AGE = c(34, 41, 41, 52, 52, 60, 60, 67), RACE = c("WHITE", "WHITE", "ASIAN", "ASIAN", "Other Pacific", "WHITE", "ASIAN", "M2"),
                   SITEGR1 = c("Q", rep("North", 7)), DTHCAUS = c("Fall at home", "Fall at home", rep(NA, 6)), ARM = rep(c("Drug", "Placebo"), 4),
                   PARAMCD = c("ZBL", rep("HGB", 7)), stringsAsFactors = FALSE)
  attr(sl$DTHCAUS, "label") <- "Cause of Death, Specify"
  list(sets = list(.ai_facts_of(sl)), unread = unread, names = "ADSL", codelists = list(SEX = c(F = "Female", M = "Male")))
}
rest_mocks <- function(unread = FALSE, known = "", env = parent.frame()) {
  testthat::local_mocked_bindings(.ai_study_facts_of = function(study_dir) rest_facts(unread),
                                  .ai_known_words = function(study_dir) known, .env = env)
}
said <- function(x) .ai_values_said(x, "x")

test_that("a sentence of no known form: a value two subjects have stays, one subject's is said as a value", {
  rest_mocks()
  expect_identical(said("the arm \"Drug\" of \"WHITE\""), "the arm \"Drug\" of \"WHITE\"")
  expect_identical(said("no row for \"Other Pacific\" here"), "no row for (a value) here")
  expect_identical(said("the groups are WHITE, Other Pacific and ASIAN."), "the groups are WHITE, (a value) and ASIAN.")
  # free text, though two subjects share it
  expect_identical(said("cannot use Fall at home"), "cannot use (a value)")
  # R's own words and its quotes
  expect_identical(said("object 'Other Pacific' not found"), "object (a value) not found")
  expect_identical(said("(the number `M2` is of more than one value)"), "(the number (a value) is of more than one value)")
  # a piece of one subject's value
  expect_identical(said("bad value \"Other Pac\""), "bad value (a value)")
  # a code list names it
  expect_identical(said("the value \"Female\""), "the value \"Female\"")
})

test_that("a sentence of no known form: a short value or a number as a value; a count stays", {
  rest_mocks()
  expect_identical(said("the group Q of SITEGR1 has 1 subject"), "the group (a value) of SITEGR1 has 1 subject")
  expect_identical(said("the value 34 of AGE, the value 41 too"), "the value (a value) of AGE, the value 41 too")
  expect_identical(said("\"67\" is not expected"), "(a value) is not expected")
  # no value is meant: a count, a number after other words
  expect_identical(said("34 records of 67 subjects; analysis 52"), "34 records of 67 subjects; analysis 52")
  expect_identical(said("at 34 records of Q sites"), "at 34 records of Q sites")
})

test_that("a sentence of no known form: names are never replaced", {
  rest_mocks(known = "title: Other Pacific\nrows: 67")
  expect_identical(said("\"Other Pacific\" and the value 67"), "\"Other Pacific\" and the value 67")
  # a variable, a dataset, a parameter's code (one subject's), a function, an argument, a report's line
  s <- "`PARAMCD` \"ZBL\" of ADSL: tfl_check_spec(path) says \"AGE\"; report t_14_1_1"
  expect_identical(said(s), s)
  expect_identical(said(c("nothing to say", NA, "")), c("nothing to say", NA, ""))
})

test_that("a sentence of no known form: with data that cannot all be read, a quoted text that is no name is replaced", {
  rest_mocks(unread = TRUE)
  expect_identical(said("\"Seen nowhere\" in \"AGE\""), "(a value) in \"AGE\"")
  expect_identical(said("\"WHITE\""), "\"WHITE\"")
})

test_that("a sentence of no known form: only a value found as it is written, and shared, stays", {
  rest_mocks()
  # rounded, a date written another way, two values joined, cut short
  expect_identical(said("the value 41.0 of AGE and the value 41"), "the value (a value) of AGE and the value 41")
  expect_identical(said("a mean of 51.2 at 05JAN2024, at 5 January 2024."), "a mean of (a value) at (a value), at (a value).")
  expect_identical(said("level WHITE/41; AGE = 52.5"), "level (a value); AGE = (a value)")
  expect_identical(said("no row for \"WHITE/ASIAN\", \"ASIA\" or '41.25'"), "no row for (a value), (a value) or (a value)")
  # a list, piece by piece
  expect_identical(said("the values WHITE, 12.345 and ASIAN"), "the values WHITE, (a value) and ASIAN")
  expect_identical(said("not in \"Drug, 12.345 and Placebo\""), "not in \"Drug, (a value) and Placebo\"")
  # counts, a shared number, a plain word of the sentence's own
  s <- "2 of 9 rows (N = 9), a group of 3 subjects, at least one value of 41 is \"WHITE, ASIAN\""
  expect_identical(said(s), s)
  # a number with a point is never a count
  expect_identical(said("no analysis of 73.46 groups by"), "no analysis of (a value) groups by")
  expect_identical(said("2 of 73.46 rows (N = 73.46)"), "2 of (a value) rows (N = (a value))")
  # a value that ends at a quote or a backtick
  expect_identical(said("Write `x = 73.46` in the args"), "Write `x = (a value)` in the args")
  expect_identical(said("some of 73.46's analyses"), "some of (a value)'s analyses")
  # an apostrophe opens no quote
  s <- "the key `source`'s files, the series' R files"
  expect_identical(said(s), s)
})

test_that("a subject's id is in no sentence that is said, of a known form or not", {
  id <- sprintf("ZZ-9-%03d", 1:4)
  made_up <- data.frame(USUBJID = id, SUBJID = sprintf("%04d", 1:4), ARM = c("Drug", "Drug", "Placebo", "Placebo"),
                        stringsAsFactors = FALSE)
  testthat::local_mocked_bindings(
    .ai_study_facts_of = function(study_dir) list(sets = list(.ai_facts_of(made_up)), names = "ADSL"),
    .ai_subject_ids = function(study_dir) c(.ai_ids_of(made_up), list(unread = character(), n = 1L)),
    # (also when the study's own files hold it)
    .ai_known_words = function(study_dir) paste(id, collapse = " "))
  known <- said("The population flag ARM of ADSL has the values Drug, ZZ-9-001, not Y / N.")
  unknown <- said("no baseline for ZZ-9-002, \"ZZ-9-003\" and subject 0004")
  inside <- said("cannot write out/plot_ZZ-9-001.png (\"ZZ-9-004 has two rows\")")
  for (x in c(known, unknown, inside)) expect_false(grepl("ZZ-9-00|0004", x), info = x)
  expect_identical(unknown, "no baseline for <subject>, \"<subject>\" and subject <subject>")
})

test_that("the review's flag values go through the rule", {
  rest_mocks()
  expect_identical(said("The population flag ARM of ADSL has the values Drug, q, not Y / N."),
                   "The population flag ARM of ADSL has the values Drug, (a value), not Y / N.")
})

test_that("a flag's Y and N are always named, also with no study folder or when one subject has it", {
  s <- "The population flag SAFFL of ADSL has the values Y, N, q, not Y / N."
  want <- "The population flag SAFFL of ADSL has the values Y, N, (a value), not Y / N."
  expect_identical(.ai_values_said(s, NULL), want)
  id <- sprintf("ZZ-9-%03d", 1:3)
  flag <- list(.ai_facts_of(data.frame(USUBJID = id, SAFFL = c("Y", "Y", "N"), stringsAsFactors = FALSE)))
  testthat::local_mocked_bindings(.ai_study_facts_of = function(study_dir) list(sets = flag),
                                  .ai_known_words = function(study_dir) "")
  expect_identical(said(s), want)
})

# A study folder with one of its two datasets missing: what a draft's file says
# is still quoted whole
test_that("with a dataset not readable, the report's title, a column's label and a format stay whole", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "spec"))
  dir.create(file.path(d, "adam"))
  dir.create(file.path(d, "ai", "spec", "outputs"), recursive = TRUE)
  haven::write_xpt(data.frame(USUBJID = c("ZZ-9-001", "ZZ-9-002"), SEX = c("F", "M")), file.path(d, "adam", "adsl.xpt"))
  writeLines(c("datasets:", "  - {dataset: ADSL, level: ADaM, path: adam/adsl.xpt}",
               "  - {dataset: ADAE, level: ADaM, path: adam/adae.xpt}"), file.path(d, "spec", "data.yml"))
  writeLines(c("title: Summary of Demographic Characteristics", "columns: [{label: 'Active Dose (mg)'}]",
               "plan_cells: {continuous: {Mean: '{mean:.1f}'}}"), file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml"))
  expect_true(.ai_study_facts_of(d)$unread)
  whole <- c(title = "no page for \"Summary of Demographic Characteristics\"", label = "no column \"Active Dose (mg)\"",
             format = "the format \"{mean:.1f}\" has no statistic")
  for (k in names(whole)) expect_identical(.ai_values_said(whole[[k]], d), whole[[k]], info = k)
  expect_identical(.ai_values_said("no page for \"Seen nowhere\"", d), "no page for (a value)")
})

test_that("tfl_ai_review() says the flag's values by the rule; with no study folder there are none to name", {
  testthat::local_mocked_bindings(.ai_review_yml = function(file, cat) {
    list(rows = list(.rv("A04", NA_character_, "populations", "SAF", "where", args = c("SAFFL", "ADSL", "Yes, q"))),
         kinds = "report", assumptions = NULL)
  })
  f <- withr::local_tempfile(fileext = ".yml", lines = "kind: table")
  r <- tfl_ai_review(f, write = FALSE)
  expect_match(r$message, "has the values (a value), (a value), not Y / N", fixed = TRUE)
})
