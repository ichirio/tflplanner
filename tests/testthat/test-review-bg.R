# The app's light review made by the session's worker, an R process of its
# own (R/review_bg.R, #1203): its rows are the session's study_review()'s
# after each kind of edit, an edit does not wait for them, the last rows
# are kept till the new ones come.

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

test_that("in the app an edit does not wait for the review: the last rows kept till the worker's come", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  old <- options(tflplanner.review_background = TRUE)
  on.exit(options(old), add = TRUE)
  # (the worker's rows held back while the test looks at the screen that waits
  # for them: a slow computer has them before it has looked)
  held <- TRUE
  take <- .review_bg_take
  local_mocked_bindings(.review_bg_take = function(w) if (!held) take(w))
  shiny::testServer(server_for(s$meta$study_id), {
    review_now <- session$userData$review_now
    waiting <- session$userData$review_waiting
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
        if (!waiting()) return(TRUE)
        Sys.sleep(0.1)
      }
      FALSE
    }
    here <- function() {
      st <- open_study(s$path)
      st$planner <- rv$p
      study_review(st, data = "cached", ard = TRUE, lang = "en")
    }
    session$setInputs(nav = "make")
    session$elapse(2100)
    # sent to the worker, not made here: the list's counts "..." meanwhile
    expect_true(waiting())
    expect_match(output$`rp-list`$html, "The reports are being checked", fixed = TRUE)
    expect_true(settle())
    r1 <- review_now()
    expect_s3_class(r1, "tfl_review")
    expect_equal(r1, here())
    expect_type(counts$n, "list")
    expect_null(counts$wait)
    # an edit: the review sent once the edits pause, the last rows shown
    # meanwhile
    edits <- .bg_edits(rv$p)
    rv$p <- edits$populations(rv$p)
    session$flushReact()
    session$elapse(2100)
    expect_true(waiting())
    expect_identical(review_now(), r1)
    expect_true(settle())
    r2 <- review_now()
    expect_true("R05" %in% r2$rule)
    expect_equal(r2, here())
    # the worker's rows come while a report is being opened: the counts are
    # the old ones till it is open, then the new ones
    hold <- get("review_hold", envir = environment(waiting))
    rv$p <- edits$datasets(rv$p)
    session$flushReact()
    session$elapse(2100)
    expect_true(waiting())
    was <- counts
    hold(TRUE)
    expect_true(settle())
    expect_identical(review_now(), r2)
    expect_identical(counts, was)
    hold(FALSE)
    session$flushReact()
    r3 <- review_now()
    expect_equal(r3, here())
    expect_false(identical(r3, r2))
    n <- .review_counts(r3)
    n <- n[n$error + n$check + n$hand > 0L, ]
    expect_setequal(names(counts$n), n$output_id)
    expect_false(identical(counts, was))
    # a row of the worker's, gone to
    k <- which(r2$rule == "R05")[1L]
    expect_no_error(session$userData$review_jump(r2[k, , drop = FALSE]))
  })
})
