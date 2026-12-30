# The app's light review made by the session's worker, an R process of its
# own (R/review_bg.R, #1203): its rows are the session's study_review()'s
# after each kind of edit, and nothing on the screen waits for them.

# (slow: its tests write study folders and start R processes -- run on CI
# and locally with NOT_CRAN=true, not in CRAN's check)
skip_on_cran()

# the worker's rows for the study, waited for
.bg_rows <- function(w, s, lang = "en") {
  n <- .review_bg_send(w, s, lang)
  for (i in seq_len(1200L)) {
    res <- .review_bg_take(w)
    if (!is.null(res) && res$n == n) return(res)
    Sys.sleep(0.1)
  }
  stop("The review's worker gave no rows in 120 s.")
}

# The edits: a card's (plan_digits), a report's description, its analysis
# set changed, its code of its own, a dataset the catalog does not have, a
# report removed, and the study's: an analysis set its reports read taken
# off the populations
.bg_edits <- function(p) {
  ids <- p$outputs$output_id
  tab <- ids[vapply(ids, function(id) {
    o <- p$spec$outputs[[id]]
    identical(report_info(p, id)$type, "table") && !is.null(o) &&
      !inherits(o$content, "tfl_r")
  }, NA)][1L]
  other <- setdiff(ids, tab)
  list(
    card = function(p) .spec_set_item(p, tab, "plan_digits", list(AGE = 1L),
                                      below_args = "rounding"),
    description = function(p) {
      p$outputs$description[p$outputs$output_id == other[1L]] <- "An edited description"
      p
    },
    population = function(p) {
      pops <- p$ard$populations$population_id
      now <- report_population(p, other[2L])
      set_report_population(p, other[2L], setdiff(pops, now)[1L])
    },
    code = function(p) set_step_code(p, other[3L], "content", "x <- 1"),
    datasets = function(p) set_report_datasets(p, other[4L], c("ADSL", "ADNONE")),
    removed = function(p) remove_output(p, other[5L]),
    populations = function(p) {
      used <- vapply(p$outputs$output_id, function(id) report_population(p, id), "")
      gone <- used[!is.na(used)][1L]
      p$ard$populations <- p$ard$populations[p$ard$populations$population_id != gone, ,
                                             drop = FALSE]
      p
    })
}

test_that("rows that cannot be read, or a study that cannot be sent: the review is made here", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  want <- .review_bg_job(list(n = 1L, study = s, lang = "en", home = tflplanner_home(), options = list()))$rows
  # (no process: what it would leave is put there)
  w <- .review_bg_new()
  on.exit(.review_bg_stop(w), add = TRUE)
  local_mocked_bindings(.review_bg_start = function(w) dir.create(w$dir, showWarnings = FALSE),
                        .review_bg_alive = function(w) FALSE)
  n <- .review_bg_send(w, s)
  writeLines("not an rds file", file.path(w$dir, "res-1.rds"))
  expect_message(res <- .review_bg_take(w), "could not be read (res-1.rds)", fixed = TRUE)
  expect_identical(res$n, n)
  expect_identical(res$rows$message, want$message)
  expect_false(.review_bg_pending(w))
  # job.rds cannot be put there: a folder with a file stands in its place
  unlink(file.path(w$dir, "job.rds"))
  dir.create(file.path(w$dir, "job.rds"))
  file.create(file.path(w$dir, "job.rds", "x"))
  expect_message(n <- .review_bg_send(w, s), "could not be sent", fixed = TRUE)
  res <- .review_bg_take(w)
  expect_identical(res$n, n)
  expect_identical(res$rows$message, want$message)
})

test_that("the worker's rows are the session's study_review() after each kind of edit", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  w <- .review_bg_new()
  on.exit(.review_bg_stop(w), add = TRUE)
  res <- .bg_rows(w, s)
  expect_null(res$error)
  expect_identical(res$path, s$path)
  expect_equal(res$rows, study_review(s, data = "cached", ard = TRUE, lang = "en"))
  edits <- .bg_edits(s$planner)
  for (e in names(edits)) {
    s$planner <- edits[[e]](s$planner)
    res <- .bg_rows(w, s)
    expect_equal(res$rows, study_review(s, data = "cached", ard = TRUE, lang = "en"),
                 label = paste("the worker's rows after the", e, "edit"))
  }
  # (the edits gave rows of their own: the comparison is not of empty sets)
  expect_true(all(c("R05", "R08") %in% res$rows$rule))
  # the app's language: its messages
  res <- .bg_rows(w, s, lang = "ja")
  expect_equal(res$rows, study_review(s, data = "cached", ard = TRUE, lang = "ja"))
  # a worker that has ended with a review still to make: made in the
  # session
  w2 <- .review_bg_new()
  w2$n <- 1L
  w2$job <- list(n = 1L, study = s, lang = "en", home = tflplanner_home(), options = list())
  res <- .review_bg_take(w2)
  expect_identical(res$n, 1L)
  expect_equal(res$rows, study_review(s, data = "cached", ard = TRUE, lang = "en"))
  expect_false(.review_bg_pending(w2))
})

test_that("in the app a check asked for is the worker's; an edit while it runs leaves its report not known", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  withr::local_options(tflplanner.review_background = TRUE)
  # (what the worker gives is held back while the test looks at the screen
  # that waits for it: a slow computer has it before it has looked)
  held <- TRUE
  take <- .review_bg_take
  check <- .check_bg_take
  local_mocked_bindings(.review_bg_take = function(w) if (!held) take(w),
                        .check_bg_take = function(w) if (!held) check(w))
  shiny::testServer(server_for(s$meta$study_id), {
    state <- session$userData$check_state
    rows <- session$userData$check_now
    known <- function() setdiff(shiny::isolate(session$userData$review_counts())$output_id, ".study")
    rv <- session$userData$rv
    # (the list's counts, sent into its rows)
    counts <- NULL
    session$sendCustomMessage <- function(type, message) {
      if (identical(type, "rp-review") && identical(message$box, "rp-list")) counts <<- message
    }
    settle <- function() {
      held <<- FALSE
      on.exit(held <<- TRUE)
      for (i in seq_len(1200L)) {
        session$elapse(300)
        if (!state()$running) return(TRUE)
        Sys.sleep(0.1)
      }
      FALSE
    }
    ids <- s$planner$outputs$output_id
    session$setInputs(nav = "make", target = ids[1L])
    session$elapse(2100)
    expect_false(state()$running)
    session$setInputs(`review-light` = 1)
    # sent to the worker, not made here: nothing known meanwhile
    expect_true(state()$running)
    expect_null(rows())
    expect_match(output$`rp-list`$html, "Not checked", fixed = TRUE)
    edits <- .bg_edits(rv$p)
    now <- edits$description(rv$p)
    edited <- ids[now$outputs$description != rv$p$outputs$description]
    rv$p <- now
    session$flushReact()
    expect_true(settle())
    # (the study as it was when asked)
    want <- study_review(s, data = "cached", ard = TRUE, lang = "en")
    expect_true(all(want$message %in% rows()$message))
    expect_setequal(known(), setdiff(ids, edited))
    expect_setequal(setdiff(names(counts$n), ".study"), setdiff(ids, edited))
    # an edit after it: the rows stay, nothing runs
    was <- rows()
    rv$p <- edits$populations(rv$p)
    session$flushReact()
    session$elapse(2100)
    expect_false(state()$running)
    expect_identical(rows(), was)
    expect_identical(known(), character())
    # asked again: the study as it is now, a row of it gone to
    session$setInputs(`review-light` = 2)
    expect_identical(rows(), was)
    expect_true(settle())
    expect_true("R05" %in% rows()$rule)
    expect_setequal(known(), ids)
    k <- which(rows()$rule == "R05")[1L]
    expect_no_error(session$userData$review_jump(rows()[k, , drop = FALSE]))
  })
})
