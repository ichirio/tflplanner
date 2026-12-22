# What goes to the AI names no subject: the ADaM summary, and everything the
# API route sends.  A fictional study; the transport is the mock.

# 40 subjects with every kind of identifier a study has, few enough of each
# for its values and codes to be listed
ident_adsl <- function() {
  a <- utils::head(getExportedValue("tflspec", "adsl"), 40L)
  for (v in names(a)) if (is.factor(a[[v]])) a[[v]] <- as.character(a[[v]])
  k <- seq_len(nrow(a))
  a$SUBJID <- sprintf("SB-77%03d", k)
  a$SUBJIDN <- 77000 + k
  a$SITEID <- sprintf("ST-88%02d", (k - 1L) %/% 8L)
  a$SITEN <- 8800 + (k - 1L) %/% 8L
  a$INVNAM <- sprintf("Dr Fictional %s", LETTERS[(k - 1L) %/% 8L + 1L])
  a$SUBJINIT <- sprintf("QZ%02d", k)
  # (names that say nothing: the label does, or the values themselves)
  a$XCODE <- sprintf("XC-66%02d", k)
  a$XCODEN <- 6600 + k
  a$DOC <- a$INVNAM
  attr(a$DOC, "label") <- "Principal Investigator"
  a$TRTSDTC <- format(a$TRTSDT)
  a
}
ident_said <- function(a) {
  s <- unique(c(a$USUBJID, a$SUBJID, a$SUBJIDN, a$SITEID, a$SITEN, a$INVNAM, a$SUBJINIT, a$XCODE,
                a$XCODEN, format(a$TRTSDT), format(a$RANDDT)))
  s[!is.na(s)]
}
ident_found <- function(a, text) {
  text <- paste(text, collapse = "\n")
  s <- ident_said(a)
  s[vapply(s, function(v) grepl(v, text, fixed = TRUE), NA)]
}

test_that("the ADaM summary lists no value or code of what identifies a subject, a site or an investigator", {
  a <- ident_adsl()
  x <- tfl_ai_adam_summary(list(adsl = a), max_levels = 60L)
  expect_identical(ident_found(a, x$text), character())
  expect_identical(ident_found(a, unlist(x$variables)), character())
  v <- x$variables
  # (they are there, without values; the study's own codes stay)
  ids <- c("USUBJID", "SUBJID", "SUBJIDN", "SITEID", "SITEN", "INVNAM", "SUBJINIT", "XCODE", "XCODEN", "DOC")
  expect_true(all(ids %in% v$variable))
  expect_true(all(is.na(v$codes[v$variable %in% ids])))
  expect_match(v$codes[v$variable == "AGEGR1N"], "1 = ", fixed = TRUE)
  expect_match(v$codes[v$variable == "TRT01AN"], "1 = ", fixed = TRUE)
  expect_false(is.na(v$levels[v$variable == "RACE"]))
  # (a value label, SAS format's or a define's code list, is no way round)
  b <- a
  attr(b$SITEN, "labels") <- stats::setNames(unique(b$SITEN), unique(b$SITEID))
  expect_identical(ident_found(b, tfl_ai_adam_summary(list(adsl = b))$text), character())
  md <- tfl_adam_metadata(datasets = list(ADSL = a), max_levels = 60L)
  expect_identical(ident_found(a, unlist(md)), character())
})

test_that("a define's role and code list: an identifier's codes are not listed", {
  v <- data.frame(dataset = "ADSL", variable = c("WHO", "SEX"), label = c("Who", "Sex"),
                  levels = c("a | b", "F | M"), codes = c("a = b", "F = Female"), stringsAsFactors = FALSE)
  d <- list(ADSL = data.frame(WHO = c("a", "b"), SEX = c("F", "M")))
  def <- list(variables = data.frame(dataset = "ADSL", variable = c("WHO", "SEX"),
                                     role = c("Identifier", "Record Qualifier")))
  got <- .ai_adam_hide(v, d, def)
  expect_identical(is.na(got$codes), c(TRUE, FALSE))
  expect_identical(is.na(got$levels), c(TRUE, FALSE))
})

test_that("what the API route sends holds no subject's ID or date: the request, and the repair after a bad answer", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  a <- ident_adsl()
  haven::write_xpt(a, file.path(d, "adam", "adsl.xpt"))
  tfl_ai_adam_summary(file.path(d, "adam"), file = file.path(d, "ai", "adam_summary.md"))
  seen <- local_api_mock(list(`demographics-1` = list(
    api_reply(draft_reply("T-14-1-1", bad_yml("T-14-1-1"))),
    api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])))))
  suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_gte(length(seen$bodies), 2L)
  sent <- vapply(seen$bodies, function(b) paste(unlist(b), collapse = "\n"), "")
  # (the summary goes with it: the search has something to find in)
  expect_match(sent[[1L]], "SUBJIDN (num)", fixed = TRUE)
  expect_identical(ident_found(a, sent), character())
})
