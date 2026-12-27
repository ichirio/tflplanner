# The header's text of the analysis set ({OUTPUT_POPULATION}): a TOC taken in
# does not write the set's own label into the report.
skip_on_cran()

test_that("4-2-3-2: a TOC taken in writes its text of the set only when it is not the set's label", {
  local_home()
  suppressMessages(.create_sample01(run = FALSE))
  p <- open_study("SAMPLE-01")$planner
  f <- tempfile(fileext = ".csv")
  writeLines(c("No.,Kind,Title,Population",
               "T-14-1-1,Table,Demographic Characteristics,Safety Analysis Set",
               "T-14-1-2,Table,Demographic Characteristics,All Treated Subjects"), f)
  sp <- tflspec::tfl_read_toc(f, map = c(output_id = "No.", type = "Kind", title = "Title", population = "Population"))
  q <- toc_apply(p, sp, toc_changes(p, sp), populations = c("T-14-1-1" = "SAF", "T-14-1-2" = "SAF"))
  text <- function(x, id) {
    tk <- x$sheets$tokens
    tk$value[tk$output_id %in% id & tk$name %in% "OUTPUT_POPULATION"]
  }
  expect_identical(text(q, "T-14-1-1"), character())
  expect_identical(text(q, "T-14-1-2"), "All Treated Subjects")
  # the header prints the TOC's text all the same
  expect_identical(text(.with_population_tokens(q), "T-14-1-1"), "Safety Analysis Set")
})
