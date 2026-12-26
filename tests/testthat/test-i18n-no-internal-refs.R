# The texts the app shows carry no internal reference: no requirement or
# story ID (SR0237, ST0012), no canon note (any case), no dated 正本 note
# (正本 2026-11-16, 正本 11-16), no full date (2026-11-16); 正本 alone
# is ordinary Japanese (the master copy).  Read column by column: the
# screen texts' rows (inst/i18n/strings/*.csv, en and ja) and the other CSV
# files of inst/ whose columns are shown to the user or the AI.  A column that holds a
# value (an example, a default) would be left out here by its name.

ui_ref_pattern <- "SR[0-9]{4}|ST[0-9]{4}|(?i:canon)|\u6b63\u672c\\s?(20[0-9]{2}-)?[0-9]{2}-[0-9]{2}|20[0-9]{2}-[0-9]{2}-[0-9]{2}"

# inst/ CSV files other than the screen texts, and their text columns
# (character(): the file holds no text a user reads)
ui_csv_text_cols <- list(
  "review/ai_rules.csv" = c("message", "hint"),
  "review/rules.csv" = c("message", "hint"),
  "ard_search/fn_keywords.csv" = c("keyword", "note_ja", "note_en"),
  "ai/r_allowlist.csv" = "note",
  # Monday's example study (fictional): the records of its AI proposal -- when it was adopted (a time stamp),
  # the ids of its assumptions, the table of contents it was made from. No text the app shows; read for
  # SR/ST numbers and canon notes: none.
  "monday/DMY-TALK/ai/adopted.csv" = character(),
  "monday/DMY-TALK/ai/assumption_ids.csv" = character(),
  "monday/DMY-TALK/ai/manifest.csv" = character())

test_that("no screen text (en or ja) nor other user text in inst/ carries an internal reference", {
  root <- system.file(package = "tflplanner")
  strings <- list.files(file.path(root, "i18n", "strings"), "[.]csv$", full.names = TRUE)
  expect_gt(length(strings), 10L)
  files <- c(stats::setNames(rep(list(c("en", "ja")), length(strings)),
                             file.path("i18n", "strings", basename(strings))),
             ui_csv_text_cols)
  # (every CSV of inst/ is read or listed here: a new one is not missed)
  all_csv <- list.files(root, "[.]csv$", recursive = TRUE)
  all_csv <- all_csv[!grepl("^(tests|testthat)/", all_csv)]
  # (the finished sample study's ARD files are its results, not text of the app)
  all_csv <- all_csv[!grepl("^sample/[^/]+/results/", all_csv)]
  expect_identical(setdiff(all_csv, names(files)), character())
  bad <- character()
  for (f in names(files)) {
    d <- utils::read.csv(file.path(root, f), stringsAsFactors = FALSE, encoding = "UTF-8",
                         colClasses = "character")
    expect_true(all(files[[f]] %in% names(d)), info = f)
    for (k in files[[f]]) {
      hit <- which(grepl(ui_ref_pattern, d[[k]], perl = TRUE))
      bad <- c(bad, sprintf("%s [%s] row %d: %s", f, k, hit + 1L, d[[k]][hit]))
    }
  }
  expect(length(bad) == 0L, paste0("internal references in UI text:\n", paste0("  ", bad, collapse = "\n")))
})
