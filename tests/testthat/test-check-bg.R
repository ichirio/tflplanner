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
  expect_setequal(b$given[[1L]]$done, c(ids, ".study"))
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
  expect_identical(.chk_last(a)$done, ids[1:2])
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
  on.exit(.review_bg_stop(w), add = TRUE)
  n <- .review_bg_send(w, s, "en", check = list(first = id))
  res <- x <- NULL
  # (what the worker left and said, where a step of it failed)
  facts <- function() paste(c(
    paste("alive:", .review_bg_alive(w), " sent:", w$n, " taken:", w$got), list.files(w$dir),
    tryCatch(readLines(file.path(w$dir, "stderr.txt")), error = function(e) "no stderr.txt")), collapse = "\n")
  for (i in seq_len(1200L)) {
    if (is.null(res)) res <- .review_bg_take(w)
    y <- .check_bg_take(w)
    if (!is.null(y)) {
      # (never before the review's own rows)
      expect_true(!is.null(res) || length(list.files(w$dir, "^res-")) > 0L, info = facts())
      x <- y
    }
    if (!is.null(x) && x$left == 0L) break
    Sys.sleep(0.1)
  }
  expect_identical(res$n, n, info = facts())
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

# the sample with one line of a report's file changed by hand
.chk_file <- function(s, id, from, to) {
  f <- file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
  was <- readLines(f, encoding = "UTF-8")
  now <- sub(from, to, was)
  stopifnot(!identical(was, now))
  writeLines(enc2utf8(now), f, useBytes = TRUE)
  function() writeLines(enc2utf8(was), f, useBytes = TRUE)
}

test_that("a file that does not read stands in the review till it is mended", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  rows <- function(x) {
    r <- study_review(x, data = "cached", ard = TRUE, lang = "en")
    paste(r$rule, r$output_id, r$message)
  }
  before <- rows(s)
  mend <- .chk_file(s, "T-14-1-1", "^template:", "templat:")
  s2 <- suppressMessages(open_study(s$path))
  ids <- s2$planner$outputs$output_id
  r <- .check_files(s2$spec, ids)
  expect_identical(nrow(r), 1L)
  expect_identical(r$output_id, "T-14-1-1")
  expect_identical(r$level, "error")
  expect_match(r$message, "templat", fixed = TRUE)
  expect_match(r$row, "T-14-1-1.yml", fixed = TRUE)
  expect_identical(.review_target(r, s2$planner)$nav$nav, "study")
  shiny::testServer(server_for(s$meta$study_id), {
    session$setInputs(`review-light` = 1)
    r <- session$userData$check_now()
    expect_true(any(r$output_id %in% "T-14-1-1" & r$level %in% "error" &
                      grepl("templat", r$message, fixed = TRUE)))
    # that row alone for the report, and no rule judges the others from
    # the spec that was not read (R06: "no template" of a template figure)
    expect_identical(sum(r$output_id %in% "T-14-1-1"), 1L)
    expect_false(any(r$rule %in% "R06"))
  })
  # mended and read again: gone, and the review's rows are those of before
  # (the study opened "as last saved" has the same planner and no spec: its
  # rows are not the mended study's)
  mend()
  s3 <- suppressMessages(open_study(s$path))
  expect_null(.check_files(s3$spec, ids))
  expect_identical(rows(s3), before)
  # (a file of no report is the study's row)
  z <- .check_files(list(status = "invalid", problems = .spec_problems("study.yml", "`id`: no value")), ids)
  expect_true(is.na(z$output_id))
  expect_identical(z$row, "study.yml")
})

test_that("a wrong argument in a file that reads is found by the check of its report", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  mend <- .chk_file(s, "F-14-2-4", "^  by: ", "  byy: ")
  s2 <- suppressMessages(open_study(s$path))
  kept <- new.env()
  r <- .chk_last(.chk_run(s2, kept))$rows
  expect_identical(unique(r$output_id), "F-14-2-4")
  expect_match(r$message, "byy", fixed = TRUE, all = FALSE)
  mend()
  b <- .chk_run(suppressMessages(open_study(s$path)), kept)
  expect_true("F-14-2-4" %in% b$asked)
  expect_identical(nrow(.chk_last(b)$rows), 0L)
})

test_that("a column the data lacks is one row, the check's, once its report is checked", {
  row <- function(rule, id, field = "variables") .rv_row(rule, output_id = id, sheet = "analyses",
                                                         row = "AGEX", field = field, args = rule,
                                                         level = "error", template = "%s")
  r <- .review_bind(list(row("A01", "T1"), row("A01", "T2"), row("A01", "T1", "by"), row("A02", "T1")))
  at <- .review_place(row("CHECK", "T1"))
  z <- .check_drop_same(r, at)
  expect_identical(nrow(z), 3L)
  expect_false(any(z$rule == "A01" & z$output_id == "T1" & z$field == "variables"))
  # not checked yet: as it was; to be checked by a check that runs, its rows of
  # these rules wait for the check's
  expect_identical(.check_drop_same(r, character()), r)
  w <- .check_drop_same(r, character(), "T1")
  expect_identical(paste(w$rule, w$output_id), c("A02 T1", "A01 T2"))
})

test_that("a report with no label is one row, the check's, once it is checked", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  f <- list.files(file.path(s$path, "spec", "outputs"), "^F-14-2-4[.]yml$", recursive = TRUE, full.names = TRUE)
  x <- readLines(f, encoding = "UTF-8")
  writeLines(x[!grepl("^label:", x)], f, useBytes = TRUE)
  s <- suppressMessages(open_study(s$path))
  k <- .chk_last(.chk_run(s, new.env()))
  found <- k$rows[k$rows$output_id %in% "F-14-2-4", ]
  expect_match(found$message, "no `label:`", fixed = TRUE, all = FALSE)
  r <- .review_bind(list(.rv_row("R01", output_id = "F-14-2-4", sheet = "titles", args = "F-14-2-4"),
                         .rv_row("R01", output_id = "T1", sheet = "titles", args = "T1")))
  expect_identical(.check_drop_same(r, k$places)$output_id, "T1")
  expect_identical(.check_drop_same(r, character()), r)
})

test_that("an analysis's error of a template report goes to the analysis step", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  shiny::testServer(server_for(s$meta$study_id), {
    step <- NULL
    session$sendInputMessage <- function(inputId, message) {
      if (identical(inputId, "step")) step <<- message$value
    }
    session$setInputs(target = "F-14-2-4")
    session$userData$review_jump(data.frame(output_id = "F-14-2-4", area = "ard", sheet = "analyses",
                                            row = "HR", field = "variables"))
    session$flushReact()
    expect_identical(step, "ard")
  })
})

test_that("a package a report needs and this PC lacks is a row of the Check, in the user's language (SR1439)", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  id <- .chk_table(s$planner)
  s$planner$spec$outputs[[id]] <- tflspec::tfl_output(id, "table", label = "AE", template = list(
    name = "tflspec_v1/t_hierarchy", args = list(population = "SAF", by = "TRT01A", ref_group = "Control")))
  rows <- function(there) {
    testthat::local_mocked_bindings(.needs_installed = function(pkg) there, .package = "tflspec")
    r <- .chk_last(.chk_run(s, new.env(), first = id))$rows
    r[r$output_id %in% id & grepl("ratesci", r$message, fixed = TRUE), ]
  }
  r <- rows(FALSE)
  expect_identical(nrow(r), 1L)
  expect_identical(c(r$level, r$area), c("error", "program"))
  expect_match(r$message, "install.packages(\"ratesci\")", fixed = TRUE)
  expect_identical(nrow(rows(TRUE)), 0L)
  ja <- .review_language(r, "ja")
  expect_match(ja$message, "ratesci パッケージが必要", fixed = TRUE)
})
