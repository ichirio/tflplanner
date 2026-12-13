# The screen texts' rows (inst/i18n/strings/*.csv) against what the app can
# show: every tflspec text the app shows has its Japanese, and every row's
# English is a text the app can show (helper-i18n-coverage.R).

test_that("every tflspec text the app shows has a row with its Japanese", {
  skip_if_not_installed("tflspec")
  tx <- .i18n_tflspec_texts()
  # (the kinds the app shows: the schema's, the definitions', the templates')
  expect_true(all(c("schema", "defs", "template") %in% tx$kind))
  s <- .strings()
  miss <- tx[!tx$text %in% s$en[nzchar(s$ja)], , drop = FALSE]
  expect_identical(paste(miss$where, miss$text, sep = ": "), character())
})

# Rows kept although no code shows their text as a whole: each with why
.i18n_kept_rows <- c(
  # the start of a longer text tflspec has now (args.csv, the reports'
  # tokens): `git grep -F` finds it, so it is not removed by that rule
  "arg-hint:The subject key, e.g. USUBJID; subjects are counted once." = "part of a tflspec text",
  "arg-hint:What a percentage divides by: the population, or cards' row / column / cell." =
    "part of a tflspec text",
  "arg-hint:Which of the variables to report (default: all of them)." = "part of a tflspec text",
  "arg-hint:TRUE: also the missing counts of each variable." = "part of a tflspec text",
  "arg-hint:The levels of the hierarchy, outermost first: AEBODSYS then AEDECOD." =
    "part of a tflspec text",
  "arg-hint:The levels of the hierarchy to report (default: all)." = "part of a tflspec text",
  "arg-hint:Columns to analyse within, like by, but only the combinations the data have (e.g. a parameter by visit)." =
    "part of a tflspec text",
  "(none here)" = "part of a tflspec comment",
  # words a comment or a longer text of tflplanner / rtfreporter has
  "as generated" = "part of a tflplanner comment",
  "Check the definition" = "part of a tflplanner function's title",
  # rows whose screen is gone or not wired yet (a comment or NEWS.md only
  # mentions them): kept, not removed
  "Prepare" = "no code shows it now (last code change 540b6d3e); kept per the PM rule: keep what exists",
  "Make the ARD again" = "no code shows it now (last code change c3468894); kept per the PM rule: keep what exists",
  "Table builder (beta)" = "no code shows it now (last code change 385fcf4b); kept per the PM rule: keep what exists",
  "Apply to the analysis" = "no code shows it now (last code change 3ddaec75); kept per the PM rule: keep what exists",
  "Generate this table's ARD" = "no code shows it now (last code change 33458d37); kept per the PM rule: keep what exists",
  "company template" = "no code shows it now (last code change 263ca07f); kept per the PM rule: keep what exists",
  "Repeated within (strata)" = "no code shows it now (last code change 1fa1254e); kept per the PM rule: keep what exists",
  "(reworked by its own code)" = "no code shows it now (last code change b88ea381); kept per the PM rule: keep what exists",
  "Column variables" = "no code shows it now (last code change 4cb05870); kept per the PM rule: keep what exists",
  "User code (write the ggplot yourself)" = "no code shows it now (last code change b88ea381); kept per the PM rule: keep what exists",
  "User code" = "no code shows it now (last code change b88ea381); kept per the PM rule: keep what exists",
  "Details (the sheet)" = "no code shows it now (last code change 6e2c9656); kept per the PM rule: keep what exists",
  "Run together with other analyses..." = "no code shows it now (last code change 77acb657); kept per the PM rule: keep what exists",
  "Delete the analysis..." = "no code shows it now (last code change 0ede5103); kept per the PM rule: keep what exists",
  "Give it a name..." = "no code shows it now (last code change d8749953); kept per the PM rule: keep what exists",
  "SDTM / ADaM / other" = "no code shows it now (last code change f5913ee5); kept per the PM rule: keep what exists",
  "Edit..." = "no code shows it now (last code change f0431c2e); kept per the PM rule: keep what exists",
  "Back to the pattern" = "no code shows it now (last code change 59462b4b); kept per the PM rule: keep what exists",
  "the date and time" = "no code shows it now (last code change b6c85838); kept per the PM rule: keep what exists",
  "The header's {OUTPUT_TITLE}" = "no code shows it now (last code change b6c85838); kept per the PM rule: keep what exists",
  "the TOC taken in" = "no code shows it now (last code change b6c85838); kept per the PM rule: keep what exists",
  "the report's section" = "no code shows it now (last code change b6c85838); kept per the PM rule: keep what exists",
  "The any-event row" = "no code shows it now (last code change ef1417b3); kept per the PM rule: keep what exists",
  "Put it back" = "no code shows it now (last code change ef1417b3); kept per the PM rule: keep what exists",
  "Shell sheets to add" = "no code shows it now (last code change 5fcea695); kept per the PM rule: keep what exists",
  "Reports a request holds" = "no code shows it now (last code change 5fcea695); kept per the PM rule: keep what exists",
  "Common instructions" = "no code shows it now (last code change 5fcea695); kept per the PM rule: keep what exists",
  "Sheets to add to every request" = "no code shows it now (only its row; kept per the PM rule: keep what exists)",
  "Start from the data" = "no code shows it now (last code change 8053ec00); kept per the PM rule: keep what exists")

test_that("every row's English is a text the app can show", {
  skip_if_not_installed("tflspec")
  skip_if_not_installed("rtfreporter")
  s <- .strings()
  used <- .i18n_keys_used(s$en)
  # (a kept row is one no code has: once code has it again, it leaves the list)
  kept <- names(.i18n_kept_rows)
  expect_identical(setdiff(kept, s$en[!used]), character())
  expect_identical(setdiff(s$en[!used], kept), character())
})
