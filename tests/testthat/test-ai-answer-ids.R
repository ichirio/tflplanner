# A tester's answer read as it came (#365): a report number as the TOC writes
# it ("Table 14.1.1") made the file's id, an answer's report named another
# way taken as the one asked; a table with no column key, an overall row no
# analysis makes, and the next step when the answer has none of the reports

prep_example <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE, showWarnings = FALSE)
  for (x in c("adsl", "adae", "adrs", "adlb")) {
    df <- getExportedValue("tflspec", x)
    for (v in names(df)) if (is.factor(df[[v]])) df[[v]] <- as.character(df[[v]])
    haven::write_xpt(df, file.path(d, "adam", paste0(x, ".xpt")))
  }
  ex <- system.file("ai", "example", package = "tflplanner")
  tfl_ai_study_init(d, adam = "adam", study_id = "XYZ-ONC-01", overwrite = TRUE)
  suppressMessages(tfl_ai_write_requests(unit = "toc", d, tfl_ai_read_shell(file.path(ex, "onco_toc_shell.xlsx")),
                                         tfl_ai_adam_summary(file.path(d, "adam")), size = 3L, overwrite = TRUE))
  d
}
answer_of <- function(name) {
  readLines(test_path("fixtures", "answers-toc", paste0(name, ".md")),
            encoding = "UTF-8")
}
put <- function(d, name, lines) {
  ai_drafts_from_answer(d, lines, "table")
}
row_of <- function(res, id) res$reports[res$reports$output_id == id, , drop = FALSE]

test_that(".ai_file_id(): letters, digits, . _ - only; an id that is one stays", {
  expect_identical(.ai_file_id(c("T-14-1-1", "Table 15.3.1.3.13.a", " Table  14.1.1 ")),
                   c("T-14-1-1", "Table-15.3.1.3.13.a", "Table-14.1.1"))
  expect_identical(.ai_file_id("Table　１４.1.1"), "Table-14.1.1")
})

test_that("a draft's report number as the TOC writes it is the report asked for; one asked for by no request is not", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- prep_example(withr::local_tempdir())
  ai_drafts_from_fixtures(d, only = "demographics-1")
  f <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  x <- readLines(f, encoding = "UTF-8")
  # "Table 14.1.1" (a space: the number as written)
  writeLines(sub("id: T-14-1-1", "id: Table 14.1.1", x, fixed = TRUE), f)
  res <- suppressMessages(tfl_ai_collect_answers(d))
  expect_identical(row_of(res, "T-14-1-1")$status, "ok")
  expect_true(file.exists(file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")))
  # a draft whose report is none of those asked: not ok, and the next step is not "done"
  writeLines(sub("id: T-14-1-1", "id: T-99-9-9", x, fixed = TRUE), f)
  res <- suppressMessages(tfl_ai_collect_answers(d))
  expect_false(identical(row_of(res, "T-14-1-1")$status, "ok"))
  expect_false(grepl("done", res$next_steps[["demographics-1"]], fixed = TRUE))
})

test_that("check: a table with no column key is an error; an overall row no analysis makes, a warning", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- prep_example(withr::local_tempdir())
  ae <- answer_of("ae-1")
  # no cols in table_plan
  put(d, "ae-1", sub("table_plan: {cols: TRT01A, rows:", "table_plan: {rows:", ae, fixed = TRUE))
  res <- suppressMessages(tfl_ai_collect_answers(d))
  r <- res$reports[res$reports$request == "ae-1", , drop = FALSE]
  expect_identical(unique(r$status), "error")
  expect_match(r$first[1L], "has no `cols`", fixed = TRUE)
  rep <- paste(readLines(file.path(d, "ai", "repairs", "ae-1.md"), encoding = "UTF-8"), collapse = "\n")
  expect_match(rep, "one arm too", fixed = TRUE)
  # the overall row without over_variables: an assumption says that it is
  # added (#366); the draft is left as it is (6-4-1-7: test-ai-drafts-check.R)
  put(d, "ae-1", sub(", args: !r over_variables = TRUE}", "}", ae, fixed = TRUE))
  res <- suppressMessages(tfl_ai_collect_answers(d))
  r <- res$reports[res$reports$request == "ae-1", , drop = FALSE]
  expect_identical(unique(r$status), "ok")
  has <- function(...) any(grepl("over_variables = TRUE", readLines(file.path(d, ...), encoding = "UTF-8"), fixed = TRUE))
  expect_false(has("ai", "spec", "outputs", "T-14-3-1.yml"))
  asm <- readLines(file.path(d, "spec", "_assumptions.yml"), encoding = "UTF-8")
  expect_true(any(grepl("tflspec added over_variables = TRUE", asm, fixed = TRUE)))
  # a hand-written spec keeps the check's warning (tfl_ai_check() alone)
  ctx <- readRDS(file.path(d, "ai", "requests", "_contexts.rds"))[["ae-1"]]$context
  a <- tfl_ai_parse(paste(sub(", args: !r over_variables = TRUE}", "}", ae, fixed = TRUE),
                          collapse = "\n"), "table")
  pr <- tfl_ai_check(a, ctx)
  expect_true(any(pr$severity == "warning" & grepl("over_variables", pr$problem, fixed = TRUE)))
  # as the example has it: ok
  put(d, "ae-1", ae)
  res <- suppressMessages(tfl_ai_collect_answers(d))
  expect_identical(unique(res$reports$status[res$reports$request == "ae-1"]), "ok")
})
