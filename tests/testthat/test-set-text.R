# The header's text of the analysis set ({OUTPUT_POPULATION}) against the set
# the report's data carry: the page step says a written text that is not the
# set's label, and a TOC taken in does not write the label itself.
skip_on_cran()

st_field <- function(p, id = "T-14-1-1") as.character(.page_report_info_ui(p, .pgs_spec(p), id, identity))

test_that("4-2-3-2: the page step says a written text that is not the data's set, and a text over data of no set", {
  local_home()
  suppressMessages(.create_sample01(run = FALSE))
  p <- open_study("SAMPLE-01")$planner
  says <- "The header prints the text written here."
  # nothing written, or the label itself: nothing to say
  expect_no_match(st_field(p), says, fixed = TRUE)
  w <- .pgs_set_token(p, "T-14-1-1", "OUTPUT_POPULATION", "Safety Analysis Set")
  expect_no_match(st_field(w), says, fixed = TRUE)
  # another set chosen, then none
  d <- .adata_rows(w, "T-14-1-1")
  to <- function(pop) set_analysis_data(w, "T-14-1-1", d$data_id, from = d$from, population_id = pop, old = d$data_id)
  expect_match(st_field(to("SCRF")), "The data's analysis set is \"Screen Failures\".", fixed = TRUE)
  expect_match(st_field(to("SCRF")), says, fixed = TRUE)
  expect_match(st_field(to(NA)), "The data has no analysis set.", fixed = TRUE)
  # data of two sets: its own text is the one it needs
  two <- set_analysis_data(to("SCRF"), "T-14-1-1", "adsl_den", from = "ADSL", population_id = "SAF")
  expect_no_match(st_field(two), says, fixed = TRUE)
})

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
  expect_identical(.report_info_tokens(q, "T-14-1-1")[["OUTPUT_POPULATION"]], "Safety Analysis Set")
})
