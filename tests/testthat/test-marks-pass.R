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
    p$sheets$report <- x
    for (id in c(ids, "NO-SUCH")) expect_identical(.resolve_row(p, "report", id), by_rows(x, id))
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
