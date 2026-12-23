# What tflspec's check would stop on, in the study review (4-2-1-2,
# R/check_bg.R): a report at a time, the one shown first; a report's rows are
# kept and made again only when it, or what it reads of the study, changes.

skip_on_cran()

# the check run here: list(asked = the reports checked in turn (".study": the
# study's own), given = what the app is given), `kept` as the worker keeps it
.chk_run <- function(s, kept, first = NULL, made = NA, stop_after = Inf) {
  seen <- new.env()
  seen$asked <- character()
  seen$given <- list()
  real <- tflspec::tfl_check_findings
  testthat::local_mocked_bindings(
    tfl_check_findings = function(study, output_id = NULL, ...) {
      seen$asked <- c(seen$asked, if (length(output_id)) output_id else ".study")
      real(study, output_id = output_id, ...)
    }, .package = "tflspec")
  job <- list(n = 1L, study = s, lang = "en", options = list(), check = list(first = first))
  .check_bg_run(job, kept, made = made, every = 0,
                give = function(x) seen$given[[length(seen$given) + 1L]] <- x,
                stop_now = function() length(seen$asked) >= stop_after)
  as.list(seen)
}
.chk_last <- function(x) x$given[[length(x$given)]]

# a table of the sample whose table_plan card gets an argument it does not have
.chk_fault <- function(p, id) .spec_set_item(p, id, "table_plan", list(colz = 2))
.chk_table <- function(p) {
  ids <- p$outputs$output_id
  ids[vapply(ids, function(id) {
    o <- p$spec$outputs[[id]]
    identical(report_info(p, id)$type, "table") && !is.null(o) && !inherits(o$content, "tfl_r")
  }, NA)][1L]
}

test_that("every report is checked once, the one shown first; an edited report alone again", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  ids <- s$planner$outputs$output_id
  kept <- new.env()
  a <- .chk_run(s, kept, first = ids[3L])
  expect_identical(a$asked, c(ids[3L], ids[-3L], ".study"))
  z <- .chk_last(a)
  expect_identical(z$left, 0L)
  expect_identical(z$total, length(ids) + 1L)
  expect_identical(nrow(z$rows), 0L)
  # nothing changed: nothing checked, the rows given all the same
  b <- .chk_run(s, kept)
  expect_identical(b$asked, character())
  expect_length(b$given, 1L)
  # an edit not saved: that report alone, its fault a row of the review
  id <- .chk_table(s$planner)
  s2 <- s
  s2$planner <- .chk_fault(s$planner, id)
  d <- .chk_run(s2, kept)
  expect_identical(d$asked, id)
  r <- .chk_last(d)$rows
  expect_gt(nrow(r), 0L)
  expect_true(all(r$output_id %in% id))
  expect_match(r$message, "colz", all = FALSE)
  expect_true(all(r$level %in% "error"))
  expect_true(all(c("message_en", "hint", "rule") %in% names(r)))
  # ... and gone when it is taken back
  e <- .chk_run(s, kept)
  expect_identical(e$asked, id)
  expect_identical(nrow(.chk_last(e)$rows), 0L)
})

test_that("a newer study stops the check, which goes on from what is kept", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  ids <- s$planner$outputs$output_id
  kept <- new.env()
  a <- .chk_run(s, kept, stop_after = 2)
  expect_identical(a$asked, ids[1:2])
  expect_identical(.chk_last(a)$left, length(ids) - 1L)
  b <- .chk_run(s, kept)
  expect_identical(b$asked, c(ids[-(1:2)], ".study"))
  # a report removed: its rows go with it
  p <- remove_output(s$planner, ids[1L])
  s$planner <- p
  .chk_run(s, kept)
  expect_false(ids[1L] %in% names(kept$rows))
})

test_that("the session's worker gives the review first, then the errors of the check", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  id <- .chk_table(s$planner)
  s$planner <- .chk_fault(s$planner, id)
  w <- .review_bg_new()
  on.exit(.review_bg_stop(w))
  n <- .review_bg_send(w, s, "en", check = list(first = id))
  res <- x <- NULL
  for (i in seq_len(1200L)) {
    if (is.null(res)) res <- .review_bg_take(w)
    y <- .check_bg_take(w)
    if (!is.null(y)) {
      # (never before the review's own rows)
      expect_true(!is.null(res) || length(list.files(w$dir, "^res-")) > 0L)
      x <- y
    }
    if (!is.null(x) && x$left == 0L) break
    Sys.sleep(0.1)
  }
  expect_identical(res$n, n)
  expect_identical(x$n, n)
  expect_identical(x$path, s$path)
  expect_true(id %in% x$rows$output_id)
})

test_that("a row of the check goes to its place", {
  p <- list()
  go <- function(id, area, sheet) .review_target(
    data.frame(output_id = id, area = area, sheet = sheet, row = "", field = ""), p)
  expect_identical(go("T1", "spec", "report")$go, "content")
  expect_identical(go("T1", "table", "")$go, "content")
  expect_identical(go("T1", "table", "digits")$go, "tables")
  expect_identical(go("T1", "program", "")$go, "report_spec")
  expect_identical(go(NA_character_, "spec", "study")$nav$nav, "study")
})
