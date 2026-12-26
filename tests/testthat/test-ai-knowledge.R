# The STAT know-how (inst/ai/knowledge/, spec 6-8): its index lists every
# entry, each entry has the four sections, and the agent's instructions and
# the chat kit point to the index.

know_dir <- function() system.file("ai", "knowledge", package = "tflplanner")

test_that("6-8-1, 6-8-1-2: the index lists every entry; each has the four sections, a fictional example", {
  idx <- readLines(file.path(know_dir(), "index.md"), warn = FALSE, encoding = "UTF-8")
  rows <- grep("^\\| (table|listing|figure|any) \\|", idx, value = TRUE)
  files <- sub("^.*`([^`]+[.]md)` \\|$", "\\1", rows)
  # (6-8-1-6: no usage of the packages; the installed manuals win on it)
  expect_true(any(grepl("holds no usage of rtfreporter, tflspec or tflplanner", idx, fixed = TRUE)))
  # (the pack may have no entries yet: an empty table, no entry files)
  expect_setequal(files, setdiff(list.files(know_dir(), "[.]md$"), "index.md"))
  for (f in files) {
    x <- readLines(file.path(know_dir(), f), warn = FALSE, encoding = "UTF-8")
    h <- grep("^## ", x, value = TRUE)
    expect_identical(sub(" .*$", "", sub("^## ", "", h)),
                     c("場面", "判断", "STAT", "例"), info = f)
    ex <- x[seq(grep("^## 例", x), length(x))]
    expect_true(any(grepl("DMY-001|SAMPLE-01", ex)), info = f)
  }
})

test_that("6-8-1-1: AGENTS.md and the chat kit point to knowledge/index.md and ship the entries", {
  d <- withr::local_tempdir()
  copy_init_series(d)
  .ai_agent_files(d)
  ag <- paste(readLines(file.path(d, "ai", "AGENTS.md"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(ag, "`knowledge/index.md`", fixed = TRUE)
  expect_setequal(list.files(file.path(d, "ai", "knowledge")), list.files(know_dir()))
  k <- withr::local_tempdir()
  kit <- suppressMessages(tflplanner_ai_manual(k, overwrite = TRUE))
  expect_true("08_stat_knowhow.md" %in% basename(kit))
  start <- paste(readLines(file.path(k, "00_START_HERE.md"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(start, "knowledge/index.md", fixed = TRUE)
  kh <- readLines(file.path(k, "08_stat_knowhow.md"), warn = FALSE, encoding = "UTF-8")
  expect_identical(sum(startsWith(kh, "<!-- knowledge/")), length(list.files(know_dir())))
})
