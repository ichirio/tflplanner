# A study opened: the first screen makes what it shows; what another tab
# shows is made when that tab is opened, a little at a time

# what is waiting to run next (later::later()) is run, `n` times
run_later <- function(session, n = 20L) {
  for (i in seq_len(n)) {
    later::run_now(0.06)
    session$flushReact()
  }
}

test_that("a study opened: no mark, no ARD, no count of the data is worked out before the tab that shows it", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  n <- c(marks = 0L, facts = 0L, ard = 0L, styles = 0L)
  count <- function(what, f) {
    force(f)
    function(...) {
      n[[what]] <<- n[[what]] + 1L
      f(...)
    }
  }
  .report_facts_last$of <- NULL
  local_mocked_bindings(
    .report_marks_rows = count("marks", .report_marks_rows), .report_rows = count("facts", .report_rows),
    .ard_status = count("ard", .ard_status), .pgs_style_names = count("styles", .pgs_style_names),
    .runs_state_bg_running = function(...) TRUE, .runs_state_saved = function(...) FALSE)
  shiny::testServer(server_for(s$meta$study_id), {
    session$setInputs(nav = "study")
    session$flushReact()
    expect_identical(n[c("marks", "facts", "styles")], c(marks = 0L, facts = 0L, styles = 0L))
    # (a test's session draws the hidden tabs' outputs too, a page does not:
    # what they asked is not the study's list's)
    n[["ard"]] <<- 0L
    # the study's list: each report's row, once; no mark, and its ARD's state
    # told after it is drawn
    said <- NULL
    session$sendCustomMessage <- function(type, message) if (identical(type, "ard-tips")) said <<- message
    session$setInputs(nav = "outputs")
    session$flushReact()
    expect_identical(n[["ard"]], 0L)
    expect_null(said)
    expect_identical(n[["marks"]], 0L)
    expect_identical(n[["facts"]], 1L)
    run_later(session)
    st <- suppressMessages(ard_status(shiny::isolate(session$userData$rv$study)))
    expect_setequal(names(said), st$output_id)
    expect_identical(unlist(said[st$output_id], use.names = FALSE),
                     paste("ARD:", unname(.ard_state_labels[st$state])))
    # Make a report: every report's mark, once, the rows as they are
    session$setInputs(nav = "make", step = "content", target = "T-14-1-1")
    session$flushReact()
    expect_gt(n[["marks"]], 0L)
    expect_identical(n[["facts"]], 1L)
    expect_identical(n[["styles"]], 0L)
    session$setInputs(step = "page")
    expect_gt(n[["styles"]], 0L)
  })
})

test_that("marks made ahead, a few reports at a time: none for a report not come to; the last call gives them all", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  ids <- s$planner$outputs$output_id
  whole <- .report_marks_next(s)
  m <- .report_marks_next(s, secs = 0)
  passes <- 1L
  while (length(m$todo)) {
    done <- !ids %in% m$todo
    expect_true(all(is.na(m$d$state[!done])))
    expect_identical(m$d$state[done], whole$d$state[done])
    expect_identical(m$d[c("output_id", "title", "population", "datasets")],
                     whole$d[c("output_id", "title", "population", "datasets")])
    m <- .report_marks_next(s, was = m, secs = 0)
    passes <- passes + 1L
  }
  expect_gt(passes, 1L)
  expect_equal(m$d, whole$d)
  # an edit in between: that report's row is of the new definition
  m <- .report_marks_next(s, secs = 0)
  s$planner$outputs$description[1L] <- "Another title"
  while (length(m$todo)) m <- .report_marks_next(s, was = m, secs = 0)
  expect_equal(m$d, .report_marks_next(s)$d)
  # a run or a file changed in between: begun again, none kept
  m <- .report_marks_next(s, secs = 0)
  n <- length(m$todo)
  m <- .report_marks_next(s, ver = "another", was = m, secs = 0)
  expect_length(m$todo, n)
  # the list opened before all are made: the rest at once
  m <- .report_marks_next(s, secs = 0)
  m <- .report_marks_next(s, was = m)
  expect_length(m$todo, 0L)
  expect_equal(m$d, .report_marks_next(s)$d)
})

test_that("a first mark that cannot be read: the pass ends, and the next one works all out again", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  bad <- TRUE
  real <- .report_marks_rows
  local_mocked_bindings(.report_marks_rows = function(study, ids, ard) {
    d <- real(study, ids, ard)
    if (bad) attr(d, "failed") <- TRUE
    d
  })
  m <- .report_marks_next(s, secs = 0)
  bad <- FALSE
  k <- 0L
  while (length(m$todo) && k < 100L) {
    m <- .report_marks_next(s, was = m, secs = 0)
    k <- k + 1L
  }
  expect_lt(k, 100L)
  expect_null(m$files)
  expect_false(is.null(.report_marks_next(s, was = m)$files))
})

test_that("Make a report's list has every mark when it is first drawn, made ahead or not, and is not drawn again", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  n <- 0L
  real <- .report_marks_rows
  local_mocked_bindings(.report_marks_rows = function(study, ids, ard) {
    n <<- n + length(ids)
    real(study, ids, ard)
  })
  for (ahead in c(FALSE, TRUE)) {
    n <- 0L
    shiny::testServer(server_for(s$meta$study_id), {
      session$setInputs(nav = "study")
      session$setInputs(nav = "outputs")
      if (ahead) run_later(session, 60L)
      ids <- shiny::isolate(session$userData$rv$p)$outputs$output_id
      if (ahead) expect_identical(n, length(ids))
      sent <- 0L
      session$sendCustomMessage <- function(type, message) if (identical(type, "rp-marks")) sent <<- sent + 1L
      session$setInputs(nav = "make", side = TRUE)
      h <- output$`rp-list`$html
      expect_length(gregexpr("rp-mark ", h, fixed = TRUE)[[1L]], length(ids))
      run_later(session)
      expect_identical(output$`rp-list`$html, h)
      expect_identical(sent, 0L)
      expect_identical(n, length(ids))
    })
  }
})

test_that("the rows kept without their marks are made again for another definition or copy of the series", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  n <- 0L
  real <- .report_rows
  local_mocked_bindings(.report_rows = function(...) {
    n <<- n + 1L
    real(...)
  })
  .report_facts_last$of <- NULL
  p <- s$planner
  expect_true(all(is.na(.report_facts_kept(p)$state)))
  .report_facts_kept(p)
  expect_identical(n, 1L)
  p$outputs$description[1L] <- "Another title"
  .report_facts_kept(p)
  expect_identical(n, 2L)
  f <- list.files(.series_copy_root(p$spec$study$dir), "[.]yml$", recursive = TRUE, full.names = TRUE)[1L]
  cat("\n# another\n", file = f, append = TRUE)
  .report_facts_kept(p)
  expect_identical(n, 3L)
})

test_that("the search for old code text reads a template's definitions only for a map under a step's name", {
  n <- 0L
  real <- .tpl_params
  local_mocked_bindings(.tpl_params = function(...) {
    n <<- n + 1L
    real(...)
  })
  o <- function(...) list(id = "T-1", template = c(list(name = "tflspec_v1/t_dm_baseline"), list(...)))
  .deparsed_args(list(o(args = list(by = "TRT01A")), o(by = "TRT01A", categorical = "SEX")))
  expect_identical(n, 0L)
  .deparsed_args(list(o(content = list(by = "TRT01A"))))
  expect_identical(n, 1L)
})

test_that("the programs' states: a process is started only when the record does not vouch for a report", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  warm <- TRUE
  started <- 0L
  running <- FALSE
  asked <- 0L
  saved <- FALSE
  local_mocked_bindings(
    .runs_state_saved = function(...) saved,
    .runs_state_warm = function() {
      asked <<- asked + 1L
      warm
    },
    .runs_state_bg_start = function(s) {
      started <<- started + 1L
      running <<- TRUE
    },
    .runs_state_bg_running = function(...) running,
    study_status = function(...) stop("asked too early"))
  open <- function(warm_now, go) {
    warm <<- warm_now
    started <<- 0L
    running <<- FALSE
    asked <<- 0L
    shiny::testServer(server_for(s$meta$study_id), {
      wait <- logical()
      session$sendCustomMessage <- function(type, message) if (identical(type, "rp-runs-wait")) wait <<- c(wait, message)
      session$setInputs(nav = "study")
      go(session, output, function() wait)
    })
  }
  behind <- function(session, output, wait) {
    session$setInputs(nav = "outputs")
    run_later(session, 60L)
  }
  open(TRUE, behind)
  expect_identical(started, 0L)
  expect_identical(asked, 1L)
  open(FALSE, behind)
  expect_identical(started, 1L)
  expect_identical(asked, 1L)
  # the Runs tab opened first: it looks itself, and waits with the ring
  open(FALSE, function(session, output, wait) {
    session$setInputs(nav = "results")
    expect_identical(wait(), TRUE)
  })
  expect_identical(started, 1L)
  # the programs saved are the definition's: the list does not wait
  saved <- TRUE
  open(FALSE, function(session, output, wait) {
    session$setInputs(nav = "results")
    expect_identical(wait(), FALSE)
  })
  # (the process still works for the figures' setup file; no figure: none)
  expect_identical(started, 1L)
  local_mocked_bindings(.fig_setup_ids = function(...) character())
  open(FALSE, behind)
  expect_identical(started, 0L)
})

test_that("what every study reads is read a piece at a time, once, and one that stops is left to who needs it", {
  old <- .warm_shared_env$left
  on.exit(.warm_shared_env$left <- old)
  n <- 0L
  .warm_shared_env$left <- list(a = function() n <<- n + 1L, b = function() stop("no"), c = function() n <<- n + 1L)
  expect_false(.warm_shared_one())
  expect_identical(n, 1L)
  expect_false(.warm_shared_one())
  expect_true(.warm_shared_one())
  expect_identical(n, 2L)
  expect_true(.warm_shared_one())
  expect_identical(n, 2L)
  # a study open: its own copy's templates are read, not the installed ones
  .warm_shared_env$left <- list(b = function() n <<- n + 1L, templates = function() stop("read"))
  expect_false(.warm_shared_one(study = TRUE))
  expect_true(.warm_shared_one(study = TRUE))
  expect_identical(n, 3L)
  expect_identical(names(.warm_shared_env$left), "templates")
})

test_that("a definition's fingerprints made ahead are those asked for later: none is made again", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  ids <- .ard_report_ids(s$planner)
  .ard_hash_cache$of <- NULL
  want <- .ard_hash_variants(s, ids)
  .ard_hash_cache$of <- NULL
  parts <- .ard_hash_parts(s)
  expect_length(.for_a_while(parts, .ard_hash_part, secs = 0), length(parts) - 1L)
  expect_length(.for_a_while(parts, .ard_hash_part, secs = 600), 0L)
  n <- 0L
  hash <- tflspec::tfl_ard_spec_hash
  local_mocked_bindings(tfl_ard_spec_hash = function(...) {
    n <<- n + 1L
    hash(...)
  }, .package = "tflspec")
  expect_identical(.ard_hash_variants(s, ids), want)
  expect_identical(n, 0L)
})

test_that("packages are loaded each after what it imports, an unknown one left out", {
  local_mocked_bindings(loadedNamespaces = function() character(), .package = "base")
  p <- .pkgs_leaf_first(c("shiny", "no.such.package"))
  expect_false("no.such.package" %in% p)
  expect_identical(p[length(p)], "shiny")
  expect_lt(match("rlang", p), match("later", p, nomatch = length(p) + 1L))
  expect_false(anyDuplicated(p) > 0L)
})
