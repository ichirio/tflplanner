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
  expect_false(any(grepl("you had changed", msgs)))
  # edited: kept, named, made again
  cat("<!-- my edit -->\n", file = f, append = TRUE)
  msgs <- character()
  r <- catch(tfl_ai_prepare(d))
  expect_true("ai/adam_summary.md" %in% r$written_kept$files)
  expect_true(any(grepl("ai/adam_summary.md", msgs, fixed = TRUE) & grepl("you had changed", msgs)))
  kept <- file.path(d, r$written_kept$backup, "ai", "adam_summary.md")
  expect_true(file.exists(kept))
  expect_match(paste(readLines(kept, warn = FALSE), collapse = "\n"), "my edit", fixed = TRUE)
  expect_no_match(paste(readLines(f, warn = FALSE), collapse = "\n"), "my edit", fixed = TRUE)
  # a stop comes before anything is replaced: add = TRUE with the reports asked for already
  cat("<!-- my edit 2 -->\n", file = f, append = TRUE)
  expect_error(tfl_ai_prepare(d, add = TRUE), "already asked for")
  expect_match(paste(readLines(f, warn = FALSE), collapse = "\n"), "my edit 2", fixed = TRUE)
})

test_that("the check's 'values there are' is said by the same rule", {
  skip_on_cran()
  local_api_run_home()
  d <- api_study()
  msg <- "x: the code list of AETERM have no 'Zzz'. The values there are Headache, Rash, Fell off bike. Change it with y."
  out <- .ai_values_said(msg, d)
  expect_type(out, "character")
  expect_no_match(out, "Fell off bike", fixed = TRUE)
  expect_identical(.ai_values_said("nothing to say", d), "nothing to say")
})
