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

# ---- what the run writes under ai/ (6-6-4-3-2) ------------------------------------

# A listing of the adverse events and a figure with a line a subject, as
# drafts of reports the sample study asks for
subj_listing <- function() {
  c("id: T-14-3-5", "kind: listing", "label: Listing of Serious Adverse Events",
    "template: {name: tflspec_v1/page_standard}",
    "data: [{id: adae_sub, from: ADAE, population: SAF, where: !r 'AESER == \"Y\"', arrange: [TRT01A, USUBJID, ASTDY]}]",
    "content:",
    "  - plan_listing:",
    "      type: multiline",
    "      cols:",
    "        - {fn: listing_col, args: {vars: [TRT01A], label: Treatment, collapse_repeats: true}}",
    "        - {fn: listing_col, args: {vars: [USUBJID], label: Subject, collapse_repeats: true}}",
    "        - {fn: listing_col, args: {vars: [AEBODSYS, AEDECOD], label: SOC / PT}}",
    "        - {fn: listing_col, args: {vars: [ASTDY], label: Start day}}")
}
subj_figure <- function() {
  c("id: F-14-2-2", "kind: figure", "label: ALT by Subject",
    "data: [{id: df, from: ADLB, population: SAF, where: !r 'PARAMCD == \"ALT\"'}]",
    "content:",
    "  - layer_code: {code: !r 'p <- ggplot2::ggplot(df, ggplot2::aes(ADY, AVAL, colour = USUBJID)) + ggplot2::geom_line()'}")
}

# Every file under ai/ that is sent or read: all but the built RTF and PNG
# (they are the reports themselves; the agent is told not to open them)
subj_read_files <- function(d) {
  f <- list.files(file.path(d, "ai"), recursive = TRUE, full.names = TRUE)
  f[!grepl("[.](rtf|png|rds)$", f)]
}
subj_ids <- function() {
  a <- getExportedValue("tflspec", "adsl")
  list(usubjid = as.character(a$USUBJID), subjid = as.character(a$SUBJID))
}
subj_found <- function(ids, text) {
  text <- paste(text, collapse = "\n")
  s <- unique(unlist(ids, use.names = FALSE))
  s[vapply(s, function(v) grepl(paste0("(?<![A-Za-z0-9_])", v, "(?![A-Za-z0-9_])"), text, perl = TRUE), NA)]
}

test_that("no file of ai/ the run writes holds a subject's id: a table, a listing, figures", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
  skip_if_not_installed("ggplot2")
  root <- withr::local_tempdir()
  d <- outs_study(root)
  writeLines(subj_listing(), file.path(d, "ai", "spec", "outputs", "T-14-3-5.yml"))
  res <- suppressMessages(tfl_ai_run(d))
  r <- res$reports
  ids <- subj_ids()
  got <- function(id) r[r$output_id == id, ]
  for (id in c("T-14-1-1", "T-14-3-5", "F-14-2-2")) expect_false(is.na(got(id)$rtf), label = id)
  facts <- function(id) readLines(file.path(d, sub("[.]rtf$", "-facts.txt", got(id)$rtf)), encoding = "UTF-8")
  # the listing: counts, the header, no cell
  l <- facts("T-14-3-5")
  expect_true("The rows are not shown: they are single subjects'." %in% l)
  expect_false(any(grepl("^Rows|The first row|the first \"", l)))
  expect_true(any(grepl("Subject", l[seq_len(12L)], fixed = TRUE)))
  expect_true(any(grepl("rows (and", l, fixed = TRUE)))
  expect_true(any(grepl("^Empty cells, by column: ", l)))
  # the summary table keeps its rows and numbers
  t1 <- facts("T-14-1-1")
  expect_true("Rows:" %in% t1)
  expect_false(any(grepl("rows are not shown", t1)))
  expect_true(any(grepl("[0-9]+ [(][0-9. ]+%?[)]", t1)))
  # the figure from the analyses (Kaplan-Meier): no single subjects
  expect_false(.ai_no_picture %in% facts("F-14-2-2"))
  # ai/status.md: no path of a file of single subjects, the others' as before
  status <- function(id) grep(paste0("| ", id, " |"), readLines(file.path(d, "ai", "status.md"), encoding = "UTF-8"),
                              value = TRUE, fixed = TRUE)
  expect_match(status("T-14-3-5"), "holds single subjects and is not for the agent", fixed = TRUE)
  expect_false(grepl(".rtf", status("T-14-3-5"), fixed = TRUE))
  expect_match(status("T-14-1-1"), "T-14-1-1.rtf", fixed = TRUE)
  expect_match(status("F-14-2-2"), "F-14-2-2.rtf", fixed = TRUE)
  expect_identical(subj_found(ids, unlist(lapply(subj_read_files(d), readLines, warn = FALSE))), character())

  # a line a subject
  writeLines(subj_figure(), file.path(d, "ai", "spec", "outputs", "F-14-2-2.yml"))
  res <- suppressMessages(tfl_ai_run(d))
  r <- res$reports
  expect_false(is.na(got("F-14-2-2")$png))
  f <- facts("F-14-2-2")
  expect_true(.ai_no_picture %in% f)
  expect_true(any(grepl("^- colour: [0-9]+ subjects' ids not shown$", f)))
  expect_match(status("F-14-2-2"), "holds single subjects and is not for the agent", fixed = TRUE)
  expect_false(grepl("F-14-2-2.(rtf|png)", status("F-14-2-2")))
  expect_false(.ai_picture_goes(file.path(d, got("F-14-2-2")$png)))
  expect_identical(subj_found(ids, unlist(lapply(subj_read_files(d), readLines, warn = FALSE))), character())

  # what the API would be sent to review them: no picture of the subjects', no id
  levels <- c(figure = 3L, table = 3L, listing = 3L)
  testthat::local_mocked_bindings(.ai_spec_settings = function(...) list(review = levels), .package = "tflspec")
  rows <- r[r$output_id %in% c("T-14-1-1", "T-14-3-5", "F-14-2-2"), ]
  blocks <- .ai_api_review(d, rows$request[1L], rows)
  expect_false(any(vapply(blocks, function(b) identical(b$type, "image"), NA)))
  expect_identical(subj_found(ids, vapply(blocks, function(b) b$text %||% "", "")), character())
  # ... and the repair
  chk <- list(res = structure(class = c("error", "condition"), list(message = "stopped", call = NULL)))
  expect_identical(subj_found(ids, .ai_api_repair(d, rows$request[1L], chk, NULL, 1L)), character())
})

test_that("an error's text: a subject's id and a quoted value of the data go, the names stay", {
  ids <- c("XYZ-ONC-01-205-0001", "0001", "205")
  known <- "AESER == \"Y\"  Drug X  method: continuous"
  said <- paste0("Column `AESEV` of XYZ-ONC-01-205-0001 (0001) is \"MODERATE ZZ\", not \u2018Placebo Q\u2019; ",
                 "TRT01A \"Drug X\" has 205 rows")
  got <- .ai_no_subjects(said, ids, known)
  expect_identical(got, paste0("Column `AESEV` of <subject> (<subject>) is \"<value>\", not \u2018<value>\u2019; ",
                               "TRT01A \"Drug X\" has 205 rows"))
  # (a package R says is missing is no value of the data)
  p <- "there is no package called \u2018survminer\u2019"
  expect_identical(.ai_no_subjects(p, ids, known), p)
  expect_identical(.ai_no_subjects(NA_character_, ids, known), NA_character_)
  # with no words known (titles, headers), the quoted text stays
  expect_identical(.ai_no_subjects("Listing \"A\" of XYZ-ONC-01-205-0001", ids), "Listing \"A\" of <subject>")
})

test_that("which figures show single subjects", {
  skip_if_not_installed("ggplot2")
  a <- utils::head(getExportedValue("tflspec", "adsl"), 30L)
  ids <- .ai_ids_of(a)
  expect_true(all(c(a$USUBJID, a$SUBJID) %in% ids$subject))
  expect_false(any(c(a$SITEID, format(a$TRTSDT), a$AGE, a$BSLD) %in% ids$subject))
  gg <- function(...) ggplot2::ggplot(...)
  aes <- ggplot2::aes
  # a point a subject; bars of subjects; ids on an axis
  expect_true(.ai_fig_shows(gg(a, aes(AGE, BSLD)) + ggplot2::geom_point(), ids))
  expect_true(.ai_fig_shows(gg(a, aes(USUBJID, AGE)) + ggplot2::geom_col(), ids))
  b <- data.frame(who = a$SUBJID, y = a$AGE)
  expect_true(.ai_fig_shows(gg(b, aes(who, y)) + ggplot2::geom_boxplot(), ids))
  # a box plot by arm, a bar of counts, a line of means
  expect_false(.ai_fig_shows(gg(a, aes(TRT01P, AGE)) + ggplot2::geom_boxplot(), ids))
  expect_false(.ai_fig_shows(gg(a, aes(TRT01P)) + ggplot2::geom_bar(), ids))
  m <- data.frame(STUDYID = "XYZ-ONC-01", visit = 1:3, mean = c(2, 3, 4))
  expect_false(.ai_fig_shows(gg(m, aes(visit, mean)) + ggplot2::geom_line(), ids))
})

test_that("a table that reads records is checked like a listing, ids or not", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
  root <- withr::local_tempdir()
  d <- outs_study(root)
  writeLines(c("id: T-14-3-5", "kind: table",
               "label: ALT by Visit",
               "template: {name: tflspec_v1/t_listing_summary, population: SAF, from: ADLB, by: [TRT01A],",
               "  across: AVISIT, where: !r 'PARAMCD == \"ALT\"'}"),
             file.path(d, "ai", "spec", "outputs", "T-14-3-5.yml"))
  res <- suppressMessages(tfl_ai_run(d, requests = "labs-1"))
  r <- res$reports[res$reports$output_id == "T-14-3-5", ]
  expect_identical(r$rtf_problem, NA_character_)
  f <- readLines(file.path(d, sub("[.]rtf$", "-facts.txt", r$rtf)), encoding = "UTF-8")
  expect_true(.ai_rows_hidden %in% f)
  expect_false(any(grepl("^Rows|The first row|the first \"", f)))
  o <- tflspec::tfl_read_output(file.path(d, "ai", "spec", "outputs", "T-14-3-1.yml"))
  expect_false(.ai_reads_records(o))
  expect_true(.ai_reads_records(list(kind = "table", data = list(source = "dataset", dataset = "ADLB"))))
})

test_that("sites, dates, a row \"1\" or a tick \"24\" hide nothing", {
  skip_if_not_installed("rtfreporter")
  a <- utils::head(getExportedValue("tflspec", "adsl"), 30L)
  ids <- .ai_ids_of(a)
  # subjects by site, and rows that are numbers
  df <- data.frame(Site = unique(as.character(a$SITEID)), stringsAsFactors = FALSE)
  df$n <- as.character(seq_len(nrow(df)))
  doc <- rtfreporter::rtf_document() |> rtfreporter::rtf_tables(list(T1 = df), titles = "Subjects by Site")
  x <- .ai_table_facts(doc, "T-1", ids)
  expect_false(.ai_rows_hidden %in% x)
  expect_true("Rows:" %in% x)
  numbers <- list(subject = c("1", "24", "31"), all = c("1", "24", "31"))
  expect_false(any(.ai_ids_among(c("1", "2", "3", "4"), numbers$subject)))
  expect_false(any(.ai_ids_among(c("0", "12", "24", "36"), numbers$subject)))
  expect_true(all(.ai_ids_among(c("1", "24", "31"), numbers$subject)))
  skip_if_not_installed("ggplot2")
  gg <- function(...) ggplot2::ggplot(...)
  aes <- ggplot2::aes
  v <- data.frame(week = factor(c(0, 12, 24, 36)), mean = 1:4)
  expect_false(.ai_fig_shows(gg(v, aes(week, mean)) + ggplot2::geom_col(), numbers))
  # by date and by site, from summaries
  by_date <- data.frame(ADT = as.Date("2025-01-01") + 0:4, n = 5:9)
  expect_false(.ai_fig_shows(gg(by_date, aes(ADT, n)) + ggplot2::geom_line(), ids))
  by_site <- data.frame(SITEID = df$Site, n = seq_len(nrow(df)))
  expect_false(.ai_fig_shows(gg(by_site, aes(SITEID, n)) + ggplot2::geom_col(), ids))
  # an id of the figure's own (a forest plot's analyses) names no subject
  est <- data.frame(analysis_id = c("A1", "A2"), x = 1:2, y = 1:2)
  expect_false(.ai_fig_shows(gg(est, aes(x, y)) + ggplot2::geom_point(), ids))
})

test_that("a figure left without its picture keeps the arms' ticks and legend", {
  skip_if_not_installed("ggplot2")
  a <- utils::head(getExportedValue("tflspec", "adsl"), 12L)
  ids <- .ai_ids_of(a)
  p <- ggplot2::ggplot(a, ggplot2::aes(TRT01P, AGE, colour = USUBJID)) + ggplot2::geom_point()
  f <- .ai_fig_facts(p, ids)
  expect_true(.ai_no_picture %in% f)
  expect_true(any(grepl("^- x axis: .*ticks: .*Drug X", f)))
  expect_true(any(grepl("^- colour: 12 subjects' ids not shown$", f)))
  expect_identical(subj_found(list(ids$subject), f), character())
})

test_that("a check of the SPEC keeps what it quotes; a build's message loses it", {
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  dir.create(file.path(d, "ai"), recursive = TRUE)
  gate <- .ai_gate(d)
  said <- "method is \"continuous\" or \"categorical\", not \"nonsense\""
  expect_identical(gate(said, quoted = FALSE), said)
  expect_identical(gate(said), "method is \"<value>\" or \"<value>\", not \"<value>\"")
})
