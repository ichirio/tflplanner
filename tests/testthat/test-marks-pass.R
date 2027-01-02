# What the report list's marks read is worked out once a pass, not once a
# report (.report_run_state(), .fig_ard_why()): the marks are the same ones.

test_that("a report's row: its own cells over the base row's, as taken from the data frame", {
  skip_on_cran()
  local_home()
  p <- suppressMessages(create_sample_study(run = FALSE))$planner
  by_rows <- function(d, id) {
    row <- d[is.na(d$output_id), , drop = FALSE][1L, , drop = FALSE]
    own <- d[!is.na(d$output_id) & d$output_id == id, , drop = FALSE]
    if (nrow(own)) for (cn in names(own)) if (!is.na(own[[cn]][1L])) row[[cn]] <- own[[cn]][1L]
    as.list(row)
  }
  d <- p$sheets$report
  ids <- p$outputs$output_id
  d$program[match(ids[1L], d$output_id)] <- "own.R"
  no_base <- d[!is.na(d$output_id), , drop = FALSE]
  twice <- rbind(d, transform(d[nrow(d), ], program = "second.R"))
  for (x in list(d, no_base, twice, d[0L, , drop = FALSE])) {
    for (id in c(ids, "NO-SUCH")) expect_identical(.resolve_row_now(x, id), by_rows(x, id))
  }
})

test_that("a sheet cut to a report's rows is the one the data frame gives", {
  d <- data.frame(output_id = c(NA, "A", "B", "A"), n = 1:4, f = factor(c("x", "y", "x", NA)),
                  l = I(list(1, "b", NULL, 4)), row.names = c("p", "q", "r", "s"))
  attr(d, "of") <- "a sheet"
  m <- d
  m$m <- matrix(1:8, 4L)
  for (x in list(d, m, d[0L, , drop = FALSE])) for (i in list(integer(), 2L, c(1L, 4L), seq_len(nrow(x)))) {
    if (length(i) && !nrow(x)) next
    y <- x[i, , drop = FALSE]
    rownames(y) <- NULL
    expect_identical(.rows_at(x, i), y)
  }
})

test_that("the fingerprints are worked out in one go for all reports; one that cannot be leaves the others' marks", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
  ids <- .ard_report_ids(s$planner)
  n <- 0L
  real <- .ard_hash_variants
  testthat::local_mocked_bindings(.ard_hash_variants = function(study, ids) {
    n <<- n + 1L
    real(study, ids)
  })
  want <- .fig_ard_why(s, ids, roots = stats::setNames(rep(s$path, length(ids)), ids))
  expect_identical(n, 1L)
  expect_named(want, ids)
  # (all are NA when one stops, .ard_hashes(): then each is worked out alone,
  # and is what it was)
  all <- real(s, ids)
  expect_false(anyNA(unlist(all)))
  hashes <- .ard_hashes
  testthat::local_mocked_bindings(.ard_hashes = function(ard, ids, ...) {
    if (length(ids) > 1L) stop("one cannot be worked out")
    hashes(ard, ids, ...)
  })
  expect_identical(real(s, ids), all)
  n <- 0L
  expect_identical(.fig_ard_why(s, ids, roots = stats::setNames(rep(s$path, length(ids)), ids)), want)
  expect_identical(n, 1L + length(ids))
})

test_that("reports with no ARD are no error of a pass: it is kept, and an edit of one reads its row alone", {
  local_home()
  p <- add_output(new_planner(), "T1", type = "table", description = "one")
  new_study("NONE", planner = add_output(p, "T2", type = "table", description = "two"))
  s <- open_study("NONE")
  expect_identical(nrow(.latest_attempt(s, character(), "ard")), 0L)
  expect_identical(NROW(.ard_status(s, "run", only = "T1")), 0L)
  expect_silent(was <- .report_marks_next(s))
  expect_false(is.null(was$files))
  asked <- NULL
  real <- .report_marks_rows
  testthat::local_mocked_bindings(.report_marks_rows = function(study, ids, ard) {
    asked <<- ids
    real(study, ids, ard)
  })
  s$planner <- .pgs_set_line(s$planner, "T1", "titles", "1", center = "A title")
  expect_silent(now <- .report_marks_next(s, was = was))
  expect_identical(asked, "T1")
  expect_false(is.null(now$files))
})

test_that("a run's record that does not read: an edit looks at that file alone and makes one row, however many reports", {
  skip_on_cran()
  looks <- character()
  made <- list()
  look <- .record_look
  rows <- .report_marks_rows
  testthat::local_mocked_bindings(
    .record_look = function(f) {
      looks <<- c(looks, f)
      look(f)
    },
    .report_marks_rows = function(study, ids, ard) {
      made <<- c(made, list(ids))
      rows(study, ids, ard)
    })
  n_looks <- vapply(c(8L, 37L), function(n) {
    local_home()
    ids <- sprintf("T%02d", seq_len(n))
    p <- new_planner()
    for (i in ids) p <- add_output(p, i, process_code = "x <- 1")
    s <- new_study(paste0("MP", n), planner = p)
    t0 <- Sys.time() + 600
    for (k in seq_len(n)) fake_run(s$path, sprintf("20260101_1000%02d_one", k), "tfl", ids[k], finished = t0 - 100 + k)
    f <- file.path(s$path, "runs", sprintf("20260101_1000%02d_one", n), "run.csv")
    writeLines(character(), f)
    was <- suppressMessages(.report_marks_next(s))
    expect_identical(was$d$state, rep("not known", n))
    looks <<- character()
    made <<- list()
    # (the pass after the first "not known")
    s$planner <- .set_report_label(s$planner, "T01", "Another title")
    .report_marks_next(s, was = was)
    expect_identical(made, list("T01"))
    expect_identical(basename(dirname(unique(looks))), basename(dirname(f)))
    length(looks)
  }, 0L)
  expect_identical(n_looks[1L], n_looks[2L])
  expect_lte(n_looks[1L], 4L)
})
