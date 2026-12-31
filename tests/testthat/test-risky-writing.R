# The risky ways of writing in R/ counted per file, against the numbers kept in
# risky-writing.csv (file, kind, n): more is red, with the file, the line and
# the rule's words.  Fewer is red on a developer's PC -- `rw_lower("R",
# "tests/testthat/risky-writing.csv", planner_kinds, planner_words)` lowers the
# numbers, none is raised by hand -- and only said on CI, where several PRs
# that each take some away would make next red by their order.  A place that is
# right carries `# safe: <reason>` on its line or the line above.

test_that("risky writing in R/ is no more than the kept numbers (and no fewer off CI)", {
  src <- testthat::test_path("..", "..", "R")
  skip_if_not(dir.exists(src), "the package's R/ sources are not here (an installed check)")
  r <- rw_check(src, testthat::test_path("risky-writing.csv"), planner_kinds, planner_words)
  expect_length(r$unknown_kind, 0L)
  expect(length(r$more) == 0L, paste(r$more, collapse = "\n"))
  if (nzchar(Sys.getenv("CI")) && !identical(Sys.getenv("RW_FEWER_RED"), "true")) {
    if (length(r$fewer)) message("risky-writing: fewer than kept:\n", paste(r$fewer, collapse = "\n"))
    succeed()
  } else {
    expect(length(r$fewer) == 0L, paste(r$fewer, collapse = "\n"))
  }
})

test_that("a planner's tables are counted, the objects are not", {
  d <- tempfile("rw")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  writeLines(c("f <- function(p, s, o) {",
               "  p$outputs$section[1L] <- NA",
               "  a <- s$planner$ard$analyses",
               "  b <- p$spec$outputs[[1L]]$ard",
               "  o$ard$analyses <- a",
               "  # safe: an import reads a table",
               "  e <- p$sheets$cells",
               "  .spec_sync(p)",
               "  g <- 'p$sheets'  # p$lf",
               "  tflspec::tfl_ard_spec(b)",
               "}"), file.path(d, "a.R"))
  s <- rw_scan(d, planner_kinds, planner_words)
  s <- s[s$kind == "tables", ]
  expect_identical(sort(s$line[s$counted]), c(2L, 3L, 8L, 10L))
  expect_identical(s$line[!s$counted], 7L)
})

test_that("the writes into a planner's rows are counted on their own; reading them, and the objects, are not", {
  d <- tempfile("rw")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  writeLines(c("f <- function(p, s, o, x) {",
               "  p$outputs$section[p$outputs$output_id == 'T1'] <- NA",
               "  s$planner$sheets$cells <- x",
               "  p[['lf']]$listings <- x",
               "  names(p$sheets) <- x",
               "  p <- set_sheet_rows(p, 'cells', 'T1', x)",
               "  p$study <- x",
               "  a <- p$sheets$cells",
               "  x[p$outputs$output_id] <- 1",
               "  p$spec$outputs[[1L]] <- o",
               "  o$ard$analyses <- x",
               "  # safe: the rows made from the object",
               "  p$sheets$cells <- x",
               "  if (nrow(p$sheets$cells)) o <- x",
               "}"), file.path(d, "a.R"))
  s <- rw_scan(d, planner_kinds, planner_words)
  s <- s[s$kind == "table_writes", ]
  expect_identical(sort(s$line[s$counted]), 2:7)
  expect_identical(s$line[!s$counted], 13L)
})
