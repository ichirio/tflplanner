# The sheets for every request (tfl_ai_prepare(sheets = ), step 1's "Sheets
# for every request"): their text once, in ai/general_sheets.md -- the part of
# a send all requests share -- and a line in each request that names it.

general_said <- "defines the conventions that apply to every table"
general_prepare <- function(env = parent.frame(), ...) {
  skip_if_not_installed("readxl")
  d <- withr::local_tempdir(.local_envir = env)
  k <- .ai_sample_kit(file.path(d, "kit"))
  dir.create(s <- file.path(d, "study"))
  r <- suppressMessages(tfl_ai_prepare(s, k$toc, k$adam, shells = k$shells, study_id = "DMY-001", quiet = TRUE, ...))
  list(dir = s, kit = k, r = r, ai = file.path(s, "ai"))
}
general_text <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

test_that("6-2-3-1-10-1: a sheet chosen for every request reaches each of them: once in the shared part of a send, named in the request", {
  skip_on_cran()
  x <- general_prepare(sheets = "General conventions")
  expect_identical(nrow(x$r$requests), 6L)
  f <- file.path(x$ai, "general_sheets.md")
  expect_match(general_text(f), general_said, fixed = TRUE)
  for (q in file.path(x$dir, x$r$requests$file)) {
    expect_match(general_text(q), "general sheets (General conventions) are in `general_sheets.md`", fixed = TRUE, info = q)
    expect_no_match(general_text(q), general_said, fixed = TRUE)
  }
  # the API's shared block, the same for each kind of request
  sys <- lapply(c("table", "listing", "figure"), function(k) .ai_api_system(x$dir, k)[[1L]])
  expect_match(sys[[1L]]$text, general_said, fixed = TRUE)
  expect_identical(sys[[2L]], sys[[1L]])
  expect_identical(sys[[3L]], sys[[1L]])
  # (the workbook's text in ai/ is whole, not the chosen sheet alone)
  expect_match(general_text(file.path(x$ai, "toc_shell.md")), "Listing 16.2.7.1", fixed = TRUE)
  # none: the file is gone, no request names it
  r <- suppressMessages(tfl_ai_prepare(x$dir, x$kit$toc, x$kit$adam, shells = x$kit$shells, sheets = character(), quiet = TRUE,
                                       overwrite = TRUE))
  expect_false(file.exists(f))
  for (q in file.path(x$dir, r$requests$file)) expect_no_match(general_text(q), "general_sheets.md", fixed = TRUE, info = q)
  expect_error(suppressMessages(tfl_ai_prepare(x$dir, x$kit$toc, x$kit$adam, shells = x$kit$shells, sheets = "Nope", dry_run = TRUE)),
               "no sheet 'Nope'")
})

test_that("6-2-3-1-10-1: the body that is sent has the sheet's text once, for each kind of request and each way of grouping", {
  skip_on_cran()
  x <- general_prepare(sheets = "General conventions")
  conn <- list(name = "claude", kind = "anthropic", model = "claude-sonnet-5-5")
  body_text <- function(b) paste(c(vapply(b$system, function(s) s$text, ""), b$messages[[1L]]$content[[1L]]$text), collapse = "\n")
  for (how in list(list(unit = "sheet", size = 1L), list(unit = "sheet", size = 3L), list(unit = "toc", size = 1L), list(unit = "toc", size = 3L))) {
    say <- paste(how$unit, how$size)
    suppressMessages(do.call(tfl_ai_prepare, c(list(x$dir, x$kit$toc, x$kit$adam, shells = x$kit$shells, sheets = "General conventions",
                                                    quiet = TRUE, overwrite = TRUE), how)))
    q <- tfl_ai_requests(x$dir)
    # (a listing is a request of the tables' kind)
    expect_setequal(unique(q$type), c("table", "figure"))
    expect_true(any(grepl("16.2.7.1", q$outputs, fixed = TRUE)), info = say)
    systems <- lapply(q$type, function(k) .ai_api_system(x$dir, k))
    for (i in seq_len(nrow(q))) {
      b <- .ai_api_first(x$dir, conn, systems[[i]], q$request[i], "medium", 1000L)
      n <- lengths(regmatches(body_text(b), gregexpr(general_said, body_text(b), fixed = TRUE)))
      expect_identical(n, 1L, info = paste(say, q$request[i]))
      # in the block all requests share, which the cache keeps
      expect_match(b$system[[1L]]$text, general_said, fixed = TRUE, info = paste(say, q$request[i]))
      expect_identical(b$system[[1L]], systems[[1L]][[1L]])
    }
  }
})

test_that("a line of the person's own in decisions.md stands in a request as it was written", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "ai"))
  own <- "- 割合は小数 1 桁。Zero counts: \"0\" alone (no percentage)"
  writeLines(enc2utf8(c("# Decisions", "", own, "- D1 [T-1] missing: a row (person)", "- Q2 (T-1): the arms as planned")),
             file.path(d, "ai", "decisions.md"), useBytes = TRUE)
  b <- .ai_decisions_block(d, "T-1")
  expect_identical(grep("^- ", b, value = TRUE), c(own, "- D1 [T-1] missing: a row", "- Q2 [T-1] the arms as planned"))
})

test_that("6-2-3-1-10-2: the shells' general sheet is one for every request by itself; the argument wins", {
  skip_on_cran()
  x <- general_prepare()
  expect_identical(nrow(x$r$requests), 6L)
  expect_match(general_text(file.path(x$ai, "general_sheets.md")), general_said, fixed = TRUE)
  expect_match(general_text(file.path(x$dir, x$r$requests$file[1L])), "general sheets (General conventions) are in", fixed = TRUE)
  suppressMessages(tfl_ai_prepare(x$dir, x$kit$toc, x$kit$adam, shells = x$kit$shells, sheets = character(), quiet = TRUE,
                                  overwrite = TRUE))
  expect_false(file.exists(file.path(x$ai, "general_sheets.md")))
  # by its name, no shell, not of the TOC's workbook when the shells are apart, not hidden
  s <- data.frame(sheet = c("TOC", "Notes", "General conventions", "Revision history", "Legend", "Abbreviations", "T-DM"),
                  role = c("toc", "other", "other", "other", "shell", "other", "shell"),
                  hidden = c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE), book = c("t.xlsx", "t.xlsx", rep("s.xlsx", 5L)))
  expect_identical(.ai_general_sheets(s), "General conventions")
  s$book <- "t.xlsx"
  expect_identical(.ai_general_sheets(s), c("Notes", "General conventions"))
})

