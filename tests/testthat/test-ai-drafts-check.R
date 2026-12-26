# The person's check of the agent's drafts, after the comparison of
# 2026-10-29 (one bad draft stopped every report; the check passed what the
# build refused; a figure's page lost; footnotes over the study's footer;
# an unquoted comma unseen): each report on its own, the check as strict as
# the build, the draft's own file kept.

dc_study <- function(root) {
  .toc_copy("checked", root, function(from) {
    d <- file.path(from, "study")
    dir.create(file.path(d, "adam"), recursive = TRUE)
    for (x in c("adsl", "adae", "adrs", "adlb", "adtte")) {
      haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                       file.path(d, "adam", paste0(x, ".xpt")))
    }
    copy_series_templates(d, series = "tflspec_v1")
    tfl_ai_prepare(unit = "toc", d, system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner"),
                   adam = "adam", quiet = TRUE, size = 3L)
    file.copy(list.files(system.file("ai", "example", "drafts", package = "tflplanner"), full.names = TRUE),
              file.path(d, "ai", "spec", "outputs"), overwrite = TRUE)
  })
}
dc_draft <- function(d, id) file.path(d, "ai", "spec", "outputs", paste0(id, ".yml"))

test_that("one report's mistake stops that report alone: the ARD definition a report at a time", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- dc_study(withr::local_tempdir())
  # T-14-3-1's analysis reads its data and names a population: refused
  o <- tflspec::tfl_read_output(dc_draft(d, "T-14-3-1"))
  o$ard$analyses[[1L]]$population <- "SAF"
  tflspec::tfl_write_output(o, dc_draft(d, "T-14-3-1"))
  withr::local_options(tflspec.outputs_dir = file.path("ai", "spec", "outputs"))
  st <- tflspec::tfl_read_study_spec(d)
  expect_error(tflspec::tfl_ard_code(st, output_id = "T-14-3-1", save = FALSE), "not both")
  expect_error(tflspec::tfl_ard_code(st, save = FALSE), "not both")
  # the other reports' programs are written all the same
  expect_no_error(tflspec::tfl_ard_code(st, output_id = "T-14-1-1", save = FALSE))
  expect_no_error(tflspec::tfl_ard_code(st, output_id = "T-14-3-5", save = FALSE))
  # the check says it of that report, and of no other
  p <- tflspec::tfl_check_spec(st)
  bad <- p[p$level == "error", , drop = FALSE]
  expect_true(all(bad$output_id == "T-14-3-1"))
  expect_true(any(grepl("not both", bad$message)))
  # the drafts' check too: that request alone is an error
  r <- suppressMessages(tfl_ai_collect_answers(d))
  st_ <- stats::setNames(r$reports$status, r$reports$output_id)
  expect_identical(unname(st_[["T-14-3-1"]]), "error")
  expect_true(all(st_[c("T-14-1-1", "T-14-3-5", "T-14-2-1")] %in% c("ok", "warning")))
})

test_that("an analysis data made by code may name its population: the set's subjects in reach as <dataset>_sub", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- dc_study(withr::local_tempdir())
  o <- tflspec::tfl_read_output(dc_draft(d, "T-14-3-1"))
  o$ard$analysis_data <- list(list(
    id = "ae_first", from = "ADAE", population = "SAF",
    code = tflspec::tfl_r(paste("dplyr::distinct(dplyr::filter(adae, USUBJID %in% adsl_sub$USUBJID, TRTEMFL == \"Y\"),",
                                 "USUBJID, .keep_all = TRUE)"))))
  o$ard$analyses <- list(list(id = "AE1", method = "categorical", data = "ae_first", by = list("TRT01A"),
                              variables = list("AESEV"), denominator = "column"))
  o$content <- list(tflspec::tfl_item("table_plan", list(cols = "TRT01A", rows = "AESEV")),
                    tflspec::tfl_item("plan_cells", list(categorical = "{n} ({p:.1f%})")))
  tflspec::tfl_write_output(o, dc_draft(d, "T-14-3-1"))
  withr::local_options(tflspec.outputs_dir = file.path("ai", "spec", "outputs"))
  st <- tflspec::tfl_read_study_spec(d)
  code <- tflspec::tfl_ard_code(st, output_id = "T-14-3-1", save = FALSE)
  expect_true(any(grepl("adsl_sub <- ", code)))
  expect_true(any(grepl("ae_first <- ", code)))
  # the draft's check does not hold the code's columns to the ADaM's variables
  r <- suppressMessages(tfl_ai_collect_answers(d))
  z <- r$reports[r$reports$output_id == "T-14-3-1", ]
  expect_false(grepl("is not a variable", z$problems_text %||% ""))
  expect_true(z$status %in% c("ok", "warning"))
})

test_that("the set a code reads as <dataset>_sub stays an object when another data is the set under a name", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- dc_study(withr::local_tempdir())
  o <- tflspec::tfl_read_output(dc_draft(d, "T-14-3-1"))
  # adsl_saf alone would be made from adsl in one go (no adsl_sub); the
  # code's adsl_sub keeps the set an object of its own
  o$ard$analysis_data <- list(
    list(id = "adsl_saf", from = "ADSL", population = "SAF", derive = tflspec::tfl_r("TRTA = TRT01A"), keep = list("TRTA")),
    list(id = "ae_first", from = "ADAE", population = "SAF",
         code = tflspec::tfl_r(paste("dplyr::distinct(dplyr::filter(adae, USUBJID %in% adsl_sub$USUBJID, TRTEMFL == \"Y\"),",
                                 "USUBJID, .keep_all = TRUE)"))))
  o$ard$analyses <- list(
    list(id = "N", method = "categorical", data = "adsl_saf", by = list(), variables = list("TRTA"), statistics = list("n")),
    list(id = "AE1", method = "categorical", data = "ae_first", by = list("TRT01A"),
         variables = list("AESEV"), denominator = "column"))
  o$content <- list(tflspec::tfl_item("table_plan", list(cols = "TRT01A", rows = "AESEV")),
                    tflspec::tfl_item("plan_cells", list(categorical = "{n} ({p:.1f%})")))
  tflspec::tfl_write_output(o, dc_draft(d, "T-14-3-1"))
  withr::local_options(tflspec.outputs_dir = file.path("ai", "spec", "outputs"))
  st <- tflspec::tfl_read_study_spec(d)
  code <- tflspec::tfl_ard_code(st, output_id = "T-14-3-1", save = FALSE)
  expect_true(any(grepl("adsl_sub <- ", code)))
  expect_true(any(grepl("adsl_saf <- adsl_sub |>", code, fixed = TRUE)))
  ard <- suppressMessages(tflspec::tfl_build_ard(st, dir = d, output_id = "T-14-3-1", save = FALSE))
  expect_true(any(ard$variable == "AESEV"))
})

test_that("a draft that cannot be read stops its report alone: the request's other report is checked", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- dc_study(withr::local_tempdir())
  # one request of two reports: demographics-1 asks T-14-1-1 and T-14-3-1
  cf <- file.path(d, "ai", "requests", "_contexts.rds")
  ctxs <- readRDS(cf)
  ctxs[["demographics-1"]]$ids <- c("T-14-1-1", "T-14-3-1")
  ctxs[["ae-1"]] <- NULL
  saveRDS(ctxs, cf)
  f <- dc_draft(d, "T-14-3-1")
  writeLines(sub("^content:", "content: {", readLines(f, encoding = "UTF-8")), f, useBytes = TRUE)
  r <- suppressMessages(tfl_ai_collect_answers(d))
  z <- r$reports[r$reports$request == "demographics-1", ]
  expect_identical(z$output_id, c("T-14-3-1", "T-14-1-1"))
  expect_identical(z$status[1L], "error")
  expect_match(z$first[1L], "T-14-3-1.yml: the YAML cannot be read", fixed = TRUE)
  expect_true(z$status[2L] %in% c("ok", "warning"))
  expect_match(r$next_steps[["demographics-1"]], "T-14-3-1.yml", fixed = TRUE)
})

test_that("a figure's draft keeps its own file through the check: its page, its footer", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- dc_study(withr::local_tempdir())
  f <- dc_draft(d, "F-14-2-2")
  o <- tflspec::tfl_read_output(f)
  o$page$titles <- list("1" = list(center = "Figure 14.2.2"), "2" = list(center = "Kaplan-Meier Plot of Overall Survival"))
  o$page$footer <- list("1" = list(left = "CI = confidence interval."))
  tflspec::tfl_write_output(o, f)
  r <- suppressMessages(tfl_ai_collect_answers(d))
  expect_true(r$reports$status[r$reports$output_id == "F-14-2-2"] %in% c("ok", "warning"))
  back <- tflspec::tfl_read_output(f)
  expect_identical(back$page$titles[["2"]]$center, "Kaplan-Meier Plot of Overall Survival")
  # the footer line is a body line: the study's configuration prints its own
  # lines below it, so nothing is moved
  expect_identical(names(back$page$footer), "1")
  expect_identical(back$page$footer[["1"]]$left, "CI = confidence interval.")
  # a table's footer lines too, once: the second check leaves them
  t <- tflspec::tfl_read_output(dc_draft(d, "T-14-1-1"))
  t$page$footer <- list("1" = list(left = "Age at informed consent."), "2" = list(left = "Fictional data."))
  tflspec::tfl_write_output(t, dc_draft(d, "T-14-1-1"))
  suppressMessages(tfl_ai_collect_answers(d))
  expect_identical(names(tflspec::tfl_read_output(dc_draft(d, "T-14-1-1"))$page$footer), c("1", "2"))
  suppressMessages(tfl_ai_collect_answers(d))
  expect_identical(names(tflspec::tfl_read_output(dc_draft(d, "T-14-1-1"))$page$footer), c("1", "2"))
})

test_that("a page line with a key that is no cell (an unquoted comma): an error that says to quote", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- dc_study(withr::local_tempdir())
  f <- dc_draft(d, "T-14-1-1")
  o <- tflspec::tfl_read_output(f)
  o$page <- NULL
  tflspec::tfl_write_output(o, f)
  writeLines(c(readLines(f, encoding = "UTF-8"),
               "page:", "  footer:", "    \"5\": {left: MedDRA version 27.0, fictional dictionary.}"), f)
  r <- suppressMessages(tfl_ai_collect_answers(d))
  z <- r$reports[r$reports$output_id == "T-14-1-1", ]
  expect_identical(z$status, "error")
  expect_match(z$problems_text, "must be quoted", fixed = TRUE)
})

test_that("every shipped example draft checks clean: no ERROR or WARNING, built", {
  skip_on_cran()
  skip_if_not_installed("haven")
  # (the example study: its TOC, its five ADaM files, its analysis sets ITT / SAF; the five drafts)
  d <- dc_study(withr::local_tempdir())
  ex <- list.files(system.file("ai", "example", "drafts", package = "tflplanner"))
  expect_length(ex, 5L)
  withr::local_options(tflspec.outputs_dir = file.path("ai", "spec", "outputs"))
  st <- tflspec::tfl_read_study_spec(d)
  p <- suppressWarnings(tflspec::tfl_check_spec(st, build = TRUE))
  # (the rows only the user can settle, tflspec's `settled_by`, are no fault of a draft)
  bad <- p[p$level %in% c("error", "warning") & !p$settled_by %in% "user", , drop = FALSE]
  expect_identical(nrow(bad), 0L, info = paste(bad$output_id, bad$message, collapse = "\n"))
  # the drafts' own check agrees: every report OK
  r <- suppressMessages(tfl_ai_collect_answers(d))
  expect_setequal(r$reports$output_id, sub("[.]yml$", "", ex))
  expect_true(all(r$reports$status == "ok"))
})

test_that("#1185: the last check is kept on disk until a draft changes", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "ai", "spec", "outputs"), recursive = TRUE)
  writeLines("output_id: T-1", file.path(d, "ai", "spec", "outputs", "T-1.yml"))
  expect_null(.ai_check_kept(d))
  co <- list(time = Sys.time(), reports = data.frame(output_id = "T-1", status = "ok"))
  expect_true(.ai_check_keep(d, co))
  k <- .ai_check_kept(d)
  expect_true(k$kept)
  expect_identical(k$reports, co$reports)
  expect_identical(k$time, co$time)
  writeLines("output_id: T-1\ntitle: changed", file.path(d, "ai", "spec", "outputs", "T-1.yml"))
  expect_null(.ai_check_kept(d))
})

test_that("a new study's sample COMPANY: the draft is accepted and the person is told of it", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- dc_study(withr::local_tempdir())
  chk <- .ai_check_drafts(d)
  skip_if_not(exists(".check_settled_by", asNamespace("tflspec")), "this tflspec has no settled_by column")
  # every report OK, no fix text, the word kept apart for the person
  expect_true(all(chk$reports$level == "OK"))
  expect_length(chk$fix, 0L)
  expect_setequal(chk$settled$item, "{COMPANY}")
  expect_false(any(grepl("COMPANY", chk$problems$message, fixed = TRUE)))
  txt <- .ai_settled_text(chk$settled, "en")
  expect_true("## To set by hand" %in% txt)
  expect_true(any(grepl("{COMPANY}", txt, fixed = TRUE)))
  expect_true(any(grepl("\u624b\u3067\u8a2d\u5b9a", .ai_settled_text(chk$settled, "ja"), fixed = TRUE)))
})

test_that("the rows only the user can settle are kept apart; a real warning still sends the draft back", {
  rows <- function(...) {
    p <- tflspec:::.check_rows(...)
    p
  }
  p <- rows(output_id = c("A", "A", "B", "B"), part = c("page", "page", "page", "data"),
            item = c("{COMPANY}", "{STATUS}", "{COMPANY}", "data$population"),
            level = "warning", message = c("sample company", "sample status", "sample company", "a real one"))
  p$settled_by <- c("user", "user", "user", "")
  attr(p, "ids") <- c("A", "B")
  sp <- .ai_split_settled(p)
  expect_identical(sp$rest$item, "data$population")
  expect_identical(sp$settled$item, c("{COMPANY}", "{STATUS}", "{COMPANY}"))
  lv <- tflspec::tfl_check_reports(sp$rest)
  expect_identical(stats::setNames(lv$level, lv$output_id), c(A = "OK", B = "WARNING"))
  # a tflspec without the column: nothing is the user's
  old <- p[, 1:5]
  attr(old, "ids") <- c("A", "B")
  expect_identical(nrow(.ai_split_settled(old)$rest), 4L)
  expect_identical(nrow(.ai_split_settled(old)$settled), 0L)
  expect_identical(.ai_settled_text(.ai_split_settled(old)$settled), character())
})

test_that("what is left for the person to set (ai/status.md) names no subject either", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- dc_study(withr::local_tempdir())
  id <- .ai_subject_ids(d)$all[[1L]]
  p <- tflspec:::.check_rows(output_id = c("T-1", "T-1"), part = c("page", "data"), item = c("{COMPANY}", "where"),
                             level = "warning", message = sprintf(c("sample company %s", "see subject %s"), id))
  p$settled_by <- c("user", "")
  attr(p, "ids") <- "T-1"
  testthat::local_mocked_bindings(tfl_check_spec = function(...) p, .package = "tflspec")
  chk <- .ai_check_drafts(d)
  txt <- .ai_settled_text(chk$settled, "en")
  expect_true(any(grepl("sample company", txt, fixed = TRUE)))
  expect_false(any(grepl(id, c(txt, chk$fix, chk$problems$message), fixed = TRUE)))
})

test_that("6-4-1-7: a check never changes a draft: each stays as the person left it, to the byte, checked and built twice; missing widths are used, not written", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- dc_study(withr::local_tempdir())
  fs <- list.files(file.path(d, "ai", "spec", "outputs"), full.names = TRUE)
  # a comment of one's own, another form, and a table without widths
  for (f in fs) cat("\n# my own note\n", file = f, append = TRUE)
  f1 <- dc_draft(d, "T-14-1-1")
  o <- tflspec::tfl_read_output(f1)
  o$content <- Filter(function(it) !identical(it$fn, "plan_columns"), o$content)
  tflspec::tfl_write_output(o, f1)
  cat("# without widths\n", file = f1, append = TRUE)
  before <- tools::md5sum(fs)
  af <- tflspec::.study_path("assumptions", d)
  for (i in 1:2) {
    r <- suppressMessages(tfl_ai_run(d, requests = tfl_ai_requests(d)$request[1L]))
    expect_identical(tools::md5sum(fs), before)
    # (the check's own list of assumptions: a note in it stays too)
    if (i == 1L) cat("# my own note\n", file = af, append = TRUE)
  }
  expect_true("# my own note" %in% readLines(af))
  k <- r$reports[r$reports$output_id == "T-14-1-1", ]
  expect_identical(k$status, "ok")
  expect_true(file.exists(file.path(d, k$rtf)))
  # the build has the widths: they are the default ones
  a <- tflspec::.ai_folder_assumptions(d)
  expect_true(any(a$output_id == "T-14-1-1" & a$item == "widths"))
})

test_that("6-4-1-7: the overall row's over_variables, left out of a draft: the build has it, the draft not, the copy into the study does", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- dc_study(withr::local_tempdir())
  f <- dc_draft(d, "T-14-3-1")
  x <- readLines(f, encoding = "UTF-8")
  at <- grep("over_variables = TRUE", x, fixed = TRUE)
  expect_length(at, 1L)
  writeLines(c(x[-at], "# my own note"), f)
  before <- tools::md5sum(f)
  req <- tfl_ai_requests(d)
  r <- suppressWarnings(suppressMessages(tfl_ai_run(d, requests = req$request[grepl("T-14-3-1", req$outputs)])))$reports
  k <- r[r$output_id == "T-14-3-1", ]
  expect_identical(k$built, "built")
  expect_identical(tools::md5sum(f), before)
  # (the overall row is in what was built)
  facts <- readLines(file.path(d, sub("[.]rtf$", "-facts.txt", k$rtf)), encoding = "UTF-8")
  expect_true(any(grepl("at least one TEAE", facts, fixed = TRUE)))
  # what the copy will add is said before it (step 4's dialog)
  expect_identical(.ai_adopt_adds(d, "T-14-3-1")$overall, "T-14-3-1")
  suppressMessages(tfl_ai_adopt(d, "T-14-3-1"))
  expect_true(any(grepl("over_variables = TRUE", readLines(file.path(d, "spec", "outputs", "T-14-3-1.yml")), fixed = TRUE)))
})
