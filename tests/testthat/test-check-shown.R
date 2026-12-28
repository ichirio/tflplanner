# The Check screen lists tflspec's warnings and the "not checked" note, not its
# other notes (4-2-1-2-4, 4-2-1-2-5; R/check_bg.R: .check_kinds, .check_pairs).
# The rows are made here as tfl_check_findings() gives them (fictional).

skip_on_cran()

# a row of tfl_check_findings(): `rule` as the check gives it, `level` the review's
ck_row <- function(rule, level = "check", id = "T-1", message = "a finding", template = "%s", args = message) {
  .rv(rule, output_id = id, level = level, area = "ard", message = message, template = template, args = args)
}
ck_rows <- function(...) .review_bind(list(...))

# the check run for one report with `rows` as its findings, and the rows the app is given
ck_given <- function(rows) {
  local_home()
  s <- suppressMessages(sample_study_copy())
  id <- s$planner$outputs$output_id[1L]
  real <- tflspec::tfl_check_findings
  testthat::local_mocked_bindings(
    tfl_check_findings = function(study, output_id = NULL, ...) {
      if (identical(output_id, id)) rows(id) else real(study, output_id = output_id, ...)
    }, .package = "tflspec")
  seen <- new.env()
  seen$given <- list()
  job <- list(n = 1L, study = s, lang = "en", options = list(), check = list(first = id))
  .check_bg_run(job, new.env(), made = NA, every = 0, give = function(x) seen$given[[length(seen$given) + 1L]] <- x)
  list(id = id, last = seen$given[[length(seen$given)]])
}

test_that("a warning, the not-checked note and an error are listed; another note is not", {
  r <- ck_rows(ck_row("CHECK", "error", message = "stops"), ck_row("CHECKW", message = "a warning, no K-number"),
               ck_row("K41", message = "SR1554 case"), ck_row("K42", message = "not checked"),
               ck_row("CHECK", message = "a note"), ck_row("K38", message = "a note with a number"))
  s <- .check_shown(r)
  expect_setequal(s$message, c("stops", "a warning, no K-number", "SR1554 case", "not checked"))
  expect_identical(setdiff(unique(.check_kind(r)), "note"), c("error", "warning", "not_checked"))
  # (the reason stands beside each kind)
  expect_true(all(nzchar(vapply(.check_kinds, function(k) k$why, ""))))
})

test_that("SR1553 and SR1554 warnings reach the screen's data, level check, with their rule", {
  g <- ck_given(function(id) ck_rows(ck_row("K40", id = id, message = "then twice"), ck_row("K41", id = id, message = "set unread")))
  r <- g$last$rows
  expect_setequal(r$rule[r$output_id %in% g$id], c("K40", "K41"))
  expect_true(all(r$level[r$output_id %in% g$id] == "check"))
})

test_that("SR1556 reaches the screen's data: a warning with no number of its own", {
  g <- ck_given(function(id) ck_rows(ck_row("CHECKW", id = id, message = "data row `adae_rows` (ADAE) reads every subject")))
  r <- g$last$rows
  k <- r[r$output_id %in% g$id & r$rule %in% "CHECKW", , drop = FALSE]
  expect_identical(nrow(k), 1L)
  expect_identical(k$level, "check")
})

test_that("not checked shows at once as a note of the screen's level check, not folded", {
  g <- ck_given(function(id) ck_rows(ck_row("K42", id = id, message = "Not checked: N.")))
  r <- g$last$rows
  k <- r[r$rule %in% "K42", , drop = FALSE]
  expect_identical(nrow(k), 1L)
  expect_identical(k$level, "check")
  expect_identical(k$output_id, g$id)
  # (an error and a warning stand beside it in the same list, one list: nothing is opened to see it)
  expect_false(any(r$rule %in% "CHECK" & r$level %in% "check"))
})

test_that("the not-checked sentence is in Japanese from the app's word lists", {
  tpl <- "Not checked: %s. The check could not run %s: %s. Preview the report to see whether it holds."
  r <- .review_language(ck_row("K42", template = tpl, args = c("N and the counts", "analysis X: `f(a)`", "boom"),
                               message = sprintf(tpl, "N and the counts", "analysis X: `f(a)`", "boom")), "ja")
  expect_match(r$message, "次の点は確認できませんでした：N と件数", fixed = TRUE)
  expect_match(r$message, "プレビューして、止まらないか確かめてください。", fixed = TRUE)
  tpl2 <- "An error in the check of %s (not a fault of the report): %s."
  r2 <- .review_language(ck_row("K42", template = tpl2, args = c("worst value", "boom"),
                                message = sprintf(tpl2, "worst value", "boom")), "ja")
  expect_match(r2$message, "最も悪い値 のチェックを実行できませんでした（帳票の誤りではありません）：boom", fixed = TRUE)
})

test_that("pairs: one matter is one row where the review's rule says it, both where they differ", {
  expect_true(all(nzchar(.check_pairs$why)))
  # the check's note of a condition it could not run, and the review's A02 for the same report: A02 stands alone
  r <- ck_rows(ck_row("K42", id = "T-1", message = "Not checked"), ck_row("A02", level = "error", id = "T-1", message = "cannot be evaluated"),
               ck_row("K42", id = "T-2", message = "Not checked, no A02 here"))
  d <- .check_drop_said(r)
  expect_setequal(d$message, c("cannot be evaluated", "Not checked, no A02 here"))
  # A13 and the n-subjects warning, R05, C02, C03 are different things of one place: both stand
  for (rv in c("A13", "R05", "C02", "C03")) {
    both <- ck_rows(ck_row("CHECKW", message = "check's"), ck_row(rv, level = "check", message = "review's"))
    expect_identical(nrow(.check_drop_said(both)), 2L, info = rv)
    expect_identical(.check_pairs$keep[.check_pairs$review == rv], "both", info = rv)
  }
})

test_that("the names of the checks and tflspec's own reason are in the screen's language, R's words stay", {
  a <- .not_checked_words(c("N and the counts, empty groups", "`f(a)`", "it uses `f`, which the check does not know; boom"), "ja")
  expect_identical(a[1L], "N と件数、レコードの無い群")
  expect_match(a[3L], "`f`", fixed = TRUE)
  expect_match(a[3L], "; boom", fixed = TRUE)
  expect_no_match(a[3L], "does not know", fixed = TRUE)
  expect_identical(.not_checked_words("a check nobody named", "ja"), "a check nobody named")
  # every name tflspec has is there in Japanese
  skip_if_not(exists(".nc_names", envir = asNamespace("tflspec"), inherits = FALSE))
  for (n in get(".nc_names", envir = asNamespace("tflspec"))) expect_false(identical(tr(n, "ja"), n), info = n)
})
