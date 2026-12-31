# The report list's rows an edit at a time (R/report_marks.R): what is kept
# is what working all of them out gives, and anything a row reads that
# changed is seen.

test_that("an edit of one report works out its row alone, and gives the rows a whole pass gives", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_sample_study())
  ids <- s$planner$outputs$output_id
  asked <- list()
  real <- .report_marks_rows
  testthat::local_mocked_bindings(.report_marks_rows = function(study, ids, ard) {
    asked <<- c(asked, list(ids))
    real(study, ids, ard)
  })
  same <- function(m) expect_equal(m$d, real(s, ids, TRUE))
  m <- .report_marks_next(s)
  expect_identical(asked, list(ids))
  same(m)
  # nothing changed: nothing worked out
  asked <- list()
  m <- .report_marks_next(s, was = m)
  expect_length(asked, 0L)
  same(m)
  # a report's title; its analysis (the report and those that read its ARD)
  k <- 1L
  id <- ids[k]
  s$planner <- .set_report_label(s$planner, id, "Another title")
  m <- .report_marks_next(s, was = m)
  expect_identical(asked, list(id))
  same(m)
  expect_identical(m$d$title[k], real(s, id, TRUE)$title)
  asked <- list()
  a <- which(s$planner$ard$analyses$output_id %in% ids)
  makes <- unique(s$planner$ard$analyses$output_id[a])
  need <- Filter(function(i) any(setdiff(makes, i) %in% .report_ard_ids(s$planner, i)), ids)
  from <- if (length(need)) intersect(.report_ard_ids(s$planner, need[1L]), makes)[1L] else makes[1L]
  r <- match(from, s$planner$ard$analyses$output_id)
  an <- ard_rows(s$planner, "analyses", "")
  an$label[r] <- "Another label"
  s$planner <- set_ard_rows(s$planner, "analyses", "", an)
  m <- .report_marks_next(s, was = m)
  expect_true(from %in% asked[[1L]])
  if (length(need)) expect_true(need[1L] %in% asked[[1L]])
  expect_lt(length(asked[[1L]]), length(ids))
  same(m)
})

test_that("a change of anything shared works out every row", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_sample_study())
  ids <- s$planner$outputs$output_id
  n <- 0L
  real <- .report_marks_rows
  testthat::local_mocked_bindings(.report_marks_rows = function(study, ids, ard) {
    n <<- length(ids)
    real(study, ids, ard)
  })
  m <- .report_marks_next(s)
  all_again <- function(study, ..., what) {
    n <<- 0L
    got <- .report_marks_next(study, ..., was = m)
    expect_identical(n, nrow(study$planner$outputs), info = what)
    expect_equal(got$d, real(study, study$planner$outputs$output_id, TRUE), info = what)
  }
  with_p <- function(f) {
    x <- s
    x$planner <- f(x$planner)
    x
  }
  all_again(with_p(function(p) {
    d <- ard_rows(p, "populations", "")
    d$label[1L] <- "Another set"
    set_ard_rows(p, "populations", "", d)
  }), what = "an analysis set")
  all_again(with_p(function(p) {
    .spec_set_study_value(p, c("settings", "treatment"), "TRT02A")
  }), what = "a setting of the study")
  all_again(with_p(function(p) {
    p$spec$study$dir <- paste0(p$spec$study$dir, "/")
    p
  }), what = "the study's spec")
  x <- s
  x$meta$title <- "Another title"
  all_again(x, what = "the study's fields")
  all_again(s, ver = 2L, what = "what the caller counts")
  # a file of the series is every report's
  m <- .report_marks_next(s)
  f <- list.files(file.path(s$path, "spec", "series"), recursive = TRUE, full.names = TRUE)[1L]
  Sys.setFileTime(f, Sys.time() + 60)
  all_again(s, what = f)
  # a report's own file -- its program, its definition -- is its row's (and
  # theirs that read its ARD)
  one <- ids[1L]
  for (f in c(file.path(s$path, study_layout()[["programs_tfl"]], report_info(s$planner, one)$program),
              file.path(s$path, "spec", "outputs", paste0(one, ".yml")))) {
    expect_true(file.exists(f), info = f)
    m <- .report_marks_next(s)
    Sys.setFileTime(f, Sys.time() + 60)
    n <- 0L
    got <- .report_marks_next(s, was = m)
    expect_true(n >= 1L && n < length(ids), info = f)
    expect_equal(got$d, real(s, ids, TRUE), info = f)
  }
  m <- .report_marks_next(s)
  log <- file.path(s$path, study_layout()[["logs_preview"]], "new.log")
  dir.create(dirname(log), recursive = TRUE, showWarnings = FALSE)
  writeLines("Error", log)
  all_again(s, what = "a preview's log")
  # what cannot be told apart is worked out too
  testthat::local_mocked_bindings(.body_changed_reports = function(a, b) stop("no"))
  m <- .report_marks_next(s)
  all_again(with_p(function(p) {
    .set_report_label(p, p$outputs$output_id[1L], "x")
  }), what = "a comparison that stops")
})

test_that("the base kept for a report's next edit gives what a new one gives", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
  p <- s$planner
  n <- 0L
  real <- .spec_bridge
  testthat::local_mocked_bindings(.spec_bridge = function(...) {
    n <<- n + 1L
    real(...)
  })
  clear <- function() rm(list = ls(.spec_cut_cache), envir = .spec_cut_cache)
  id <- p$outputs$output_id[1L]
  sync <- function(p) .spec_sync_run(p, p$spec$meta, only = id)
  k <- 1L
  clear()
  for (i in 1:3) {
    p$outputs$description[k] <- paste("Title", i)
    n <- 0L
    got <- sync(p)
    expect_identical(n, if (i == 1L) 2L else 1L)
    clear()
    want <- sync(p)
    expect_identical(got$spec[c("outputs", "text", "where")], want$spec[c("outputs", "text", "where")])
    expect_identical(attr(got, "changed"), attr(want, "changed"))
  }
  # the series' copy changed: bridged again
  f <- list.files(file.path(s$path, "spec", "series"), recursive = TRUE, full.names = TRUE)[1L]
  Sys.setFileTime(f, Sys.time() + 60)
  p$outputs$description[k] <- "Title 4"
  n <- 0L
  sync(p)
  expect_identical(n, 2L)
})

test_that("a pass that could not read a run's record is not kept", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_sample_study())
  n <- 0L
  real <- .report_run_light
  bad <- TRUE
  testthat::local_mocked_bindings(.report_run_light = function(study, ids) {
    n <<- n + 1L
    if (bad) stop("cannot open the file") else real(study, ids)
  })
  expect_message(m <- .report_marks_next(s), "cannot open the file")
  bad <- FALSE
  m <- .report_marks_next(s, was = m)
  expect_identical(n, 2L)
  expect_equal(m$d, .report_marks_rows(s, s$planner$outputs$output_id, TRUE))
  n <- 0L
  .report_marks_next(s, was = m)
  expect_identical(n, 0L)
})

test_that("a file a program sources from another folder of the study counts", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_sample_study())
  dir.create(file.path(s$path, "macros"))
  f <- file.path(s$path, "macros", "x.R")
  writeLines("x <- 1", f)
  prog <- list.files(file.path(s$path, study_layout()[["programs_tfl"]]), "[.]R$", full.names = TRUE)
  if (!length(prog)) {
    dir.create(file.path(s$path, study_layout()[["programs_tfl"]]), recursive = TRUE, showWarnings = FALSE)
    prog <- file.path(s$path, study_layout()[["programs_tfl"]], "mine.R")
  }
  cat("source(\"macros/x.R\")\n", file = prog[1L], append = TRUE)
  m <- .report_marks_next(s)
  n <- 0L
  real <- .report_marks_rows
  testthat::local_mocked_bindings(.report_marks_rows = function(study, ids, ard) {
    n <<- length(ids)
    real(study, ids, ard)
  })
  m <- .report_marks_next(s, was = m)
  expect_identical(n, 0L)
  writeLines(c("x <- 1", "y <- 2"), f)
  .report_marks_next(s, was = m)
  expect_identical(n, nrow(s$planner$outputs))
})

test_that("a template argument's edit works out that report's row alone; a change outside, every row", {
  home <- local_home()
  st <- suppressMessages(tflplanner::create_sample_study(run = FALSE, home = home))
  all <- st$planner$outputs$output_id
  target <- all[vapply(all, function(i) identical(.tpl_of(st$planner, i)$name, "tflspec_v1/t_dm_baseline"), NA)][[1L]]
  kept <- new.env()
  asked <- list()
  rows <- .report_marks_rows
  marks <- .report_marks_next
  testthat::local_mocked_bindings(
    .report_marks_rows = function(study, ids, ard) {
      asked <<- c(asked, list(ids))
      kept$study <- study
      kept$ard <- ard
      rows(study, ids, ard)
    },
    .report_marks_next = function(...) kept$last <- marks(...))
  shiny::testServer(server_for(st$meta$study_id), {
    rv <- session$userData$rv
    session$setInputs(target = target, nav = "make", step = "content", content_nav = "content")
    tpl_cards_html(output)
    expect_identical(sort(unlist(asked)), sort(all))
    asked <<- list()
    was <- rv$p
    session$setInputs(`tpl_tflspec_v1_t_dm_baseline__total_label` = "All subjects")
    expect_false(identical(rv$p, was))
    expect_identical(asked, list(target))
    # the kept rows are the ones a whole pass gives
    full <- rows(kept$study, all, kept$ard)
    expect_identical(as.list(kept$last$d), as.list(full)[names(kept$last$d)])
    # a run ended, a file written: every row
    asked <<- list()
    rv$status_ver <- rv$status_ver + 1L
    session$flushReact()
    expect_identical(sort(unlist(asked)), sort(all))
  })
})

test_that("another package, code option or catalog works out every row", {
  home <- local_home()
  s <- sample_study_copy(home)
  m <- .report_marks_next(s)
  outside <- .marks_outside()
  asked <- NULL
  rows <- .report_marks_rows
  testthat::local_mocked_bindings(.report_marks_rows = function(study, ids, ard) {
    asked <<- ids
    rows(study, ids, ard)
  })
  .report_marks_next(s, was = m)
  expect_null(asked)
  testthat::local_mocked_bindings(.marks_outside = function() c(outside, "another"))
  .report_marks_next(s, was = m)
  expect_identical(sort(asked), sort(s$planner$outputs$output_id))
})

test_that("a report added, copied or removed is worked out with those that read it, no other", {
  home <- local_home()
  s <- sample_study_copy(home)
  ids <- s$planner$outputs$output_id
  m <- .report_marks_next(s)
  asked <- character()
  real <- .report_marks_rows
  testthat::local_mocked_bindings(.report_marks_rows = function(study, ids, ard) {
    asked <<- c(asked, ids)
    real(study, ids, ard)
  })
  step <- function(p, changed) {
    s$planner <<- p
    asked <<- character()
    m <<- .report_marks_next(s, was = m)
    expect_identical(sort(asked), sort(changed))
    expect_equal(m$d, real(s, s$planner$outputs$output_id, TRUE))
  }
  # its title in the list, which the SPEC keeps in the TOC
  e <- .toc_entries(s$planner)
  e[[ids[2L]]]$label <- "Another title"
  step(.spec_set_toc(s$planner, e), ids[2L])
  step(suppressWarnings(.spec_add_output(s$planner, tflspec::tfl_output(
    "T-NEW", "table", label = "A new one", template = list(name = "tflspec_v1/t_summary",
                                                    args = list(by = "TRT01A", continuous = "AGE", population = "SAF"))))), "T-NEW")
  step(copy_output(s$planner, ids[1L], "T-COPY"), "T-COPY")
  step(remove_output(s$planner, "T-COPY"), character())
  # a table others print numbers from: they are worked out as it goes
  reads <- lapply(stats::setNames(nm = s$planner$outputs$output_id), function(i)
    setdiff(.report_ard_ids(s$planner, i), i))
  from <- unlist(reads, use.names = FALSE)[1L]
  expect_false(is.na(from))
  step(suppressWarnings(remove_output(s$planner, from)),
       names(reads)[vapply(reads, function(r) from %in% r, NA)])
})
