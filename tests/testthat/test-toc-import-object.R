# A TOC taken in changes the study's SPEC (tflplanner#1513, step 5): the new
# reports and the keys of their lines of spec/toc.yml in one change, titles
# and footnotes on the report's page; what the TOC does not speak of stays.
skip_on_cran()

ti_file <- function(rows) {
  f <- tempfile(fileext = ".csv")
  writeLines(c("No.,Kind,Title,Population,Footnotes", rows), f)
  f
}
ti_map <- c(output_id = "No.", type = "Kind", title = "Title",
            population = "Population", footnote = "Footnotes")
ti_toc <- function(rows) tflspec::tfl_read_toc(ti_file(rows), map = ti_map)
ti_files <- function(s) {
  f <- c("study.yml", file.path("spec", c("data.yml", "options.yml", "defaults.yml", "toc.yml")))
  f <- f[file.exists(file.path(s$path, f))]
  stats::setNames(lapply(f, function(r) readLines(file.path(s$path, r), encoding = "UTF-8", warn = FALSE)), f)
}
# the TOC taken in, the study saved and opened again
ti_cycle <- function(s, sp, ...) {
  s$planner <- toc_apply(s$planner, sp, toc_changes(s$planner, sp), ...)
  s <- suppressMessages(save_study(s))
  list(study = s, again = suppressMessages(open_study(s$meta$study_id)))
}

test_that("a TOC taken into an empty study: its reports, titles and footnotes are the SPEC's, saved and opened again", {
  local_home()
  s <- new_study("TI-EMPTY", planner = new_planner())
  sp <- ti_toc(c("T-1,Table,Demographics,Safety Population,Note A | Note B",
                 "L-1,Listing,Adverse events,,",
                 "F-1,,Mean by visit,,"))
  r <- ti_cycle(s, sp)
  p <- r$again$planner
  expect_identical(p$outputs$output_id, c("T-1", "L-1", "F-1"))
  expect_identical(vapply(p$outputs$output_id, function(i) report_info(p, i)$type, ""),
                   c("T-1" = "table", "L-1" = "listing", "F-1" = "figure"))
  expect_identical(p$outputs$description, c("Demographics", "Adverse events", "Mean by visit"))
  expect_identical(sheet_rows(p, "footnotes", "T-1")$left, c("Note A", "Note B"))
  # (the reports are the SPEC's: a file each, a line each in the TOC)
  expect_setequal(names(p$spec$outputs), c("T-1", "L-1", "F-1"))
  expect_identical(.toc_ids(p$spec$study$toc$outputs), c("T-1", "L-1", "F-1"))
})

test_that("one intake is one change of the TOC's text, and the reports it does not speak of stay as they are, comments too", {
  home <- local_home()
  s <- suppressMessages(create_sample_study(run = FALSE, home = home))
  f <- file.path(s$path, "spec", "toc.yml")
  y <- readLines(f, encoding = "UTF-8")
  at <- grep("id: T-14-1-2$", y)
  y <- append(y, c("    # asked for by the medical writer", "    owner: planning"), at)
  writeLines(y, f, useBytes = TRUE)
  s <- suppressMessages(open_study(s$path, home = home))
  p <- s$planner
  before <- p$spec$text[["spec/toc.yml"]]
  ids <- p$outputs$output_id
  sp <- ti_toc(c("T-14-1-2,Table,Demographics (changed),Safety Population,",
                 "NEW-1,Table,A new table,Safety Population,Note A",
                 "NEW-2,Listing,A new listing,,"))
  n <- 0L
  old <- .spec_set_toc
  testthat::local_mocked_bindings(.spec_set_toc = function(...) {
    n <<- n + 1L
    old(...)
  })
  q <- toc_apply(p, sp, toc_changes(p, sp))
  # (the new reports in one change, the changed label in another; a TOC that
  # adds only reports is one)
  expect_lte(n, 3L)
  after <- q$spec$text[["spec/toc.yml"]]
  expect_true(all(c("    # asked for by the medical writer", "    owner: planning") %in% after))
  # every line the TOC does not speak of is as it was
  gone <- setdiff(before, after)
  expect_true(all(grepl("label: ", gone)))
  expect_identical(q$outputs$output_id, c(ids, "NEW-1", "NEW-2"))
  # the reports it does not name are the same objects
  other <- setdiff(ids, "T-14-1-2")
  expect_identical(q$spec$outputs[other], p$spec$outputs[other])
  # (a label the report has stays when no TOC was taken in before; a new report's label is the TOC's)
  expect_identical(q$outputs$description[q$outputs$output_id == "T-14-1-2"], p$outputs$description[p$outputs$output_id == "T-14-1-2"])
  expect_identical(q$outputs$description[q$outputs$output_id == "NEW-1"], "A new table")
  expect_identical(sheet_rows(q, "footnotes", "NEW-1")$left, "Note A")
})

test_that("a report's own page is kept; a title the TOC changed is changed on the page, one edited here stays", {
  local_home()
  s <- new_study("TI-PAGE", planner = new_planner())
  sp1 <- ti_toc(c("T-1,Table,Demographics,Safety Population,Note A", "T-2,Table,Disposition,All Subjects,"))
  s$planner <- toc_apply(s$planner, sp1, toc_changes(s$planner, sp1))
  last <- toc_snapshot(sp1, toc_title_offset(s$planner))
  p <- set_page_arg(s$planner, "T-1", "rtf_page", "orientation", "portrait")
  p <- set_page_line(p, "T-2", "footnotes", "1", left = "Source: ADSL")
  sp2 <- ti_toc(c("T-1,Table,Demographic characteristics,Safety Population,Note A (updated)",
                  "T-2,Table,Disposition,All Subjects,"))
  q <- toc_apply(p, sp2, toc_changes(p, sp2, last), last = last)
  expect_identical(page_arg(q, "T-1", "rtf_page", "orientation"), "portrait")
  expect_identical(sheet_rows(q, "footnotes", "T-1")$left, "Note A (updated)")
  expect_identical(q$outputs$description[1L], "Demographic characteristics")
  expect_identical(q$spec$outputs[["T-2"]], p$spec$outputs[["T-2"]])
})

test_that("a row that cannot be a report is refused with its reason, and nothing is written", {
  local_home()
  s <- new_study("TI-REFUSE", planner = add_output(new_planner(), "T-1"))
  p <- s$planner
  sp <- ti_toc(c("T-2,Table,Disposition,All Subjects,", "t-2,Table,Disposition again,All Subjects,"))
  e <- tryCatch(toc_apply(p, sp, toc_changes(p, sp)), error = identity)
  expect_s3_class(e, "tflplanner_said")
  expect_match(conditionMessage(e), "T-2 is in the TOC twice|t-2 is in the TOC twice")
  sp <- ti_toc(c("T-3,Table,Vital signs,Safety Population,"))
  ch <- toc_changes(p, sp)
  e <- tryCatch(toc_apply(p, sp, ch, types = c("T-3" = "slideshow")), error = identity)
  expect_s3_class(e, "tflplanner_said")
  expect_match(conditionMessage(e), "'slideshow' is not a kind of report")
  # (a report the list has: refused by its ID)
  sp <- ti_toc(c("T-1,Table,Demographics,Safety Population,"))
  ch <- toc_changes(p, sp)
  ch$reports$status <- "new"
  expect_error(toc_apply(p, sp, ch), "already on the list")
  # nothing was written
  s2 <- suppressMessages(save_study(s))
  expect_identical(ti_files(s2)[["spec/toc.yml"]], ti_files(s)[["spec/toc.yml"]])
  expect_identical(p$outputs$output_id, "T-1")
})

test_that("a TOC taken in tells how far it is: one count a new report, the last is all of them", {
  local_home()
  s <- new_study("TI-TICK", planner = new_planner())
  sp <- ti_toc(c("T-1,Table,One,,", "T-2,Table,Two,,", "L-1,Listing,Three,,"))
  seen <- list()
  p <- toc_apply(s$planner, sp, toc_changes(s$planner, sp), tick = function(i, n) seen[[length(seen) + 1L]] <<- c(i, n))
  expect_identical(seen, list(c(1L, 3L), c(2L, 3L), c(3L, 3L)))
  expect_identical(p$outputs$output_id, c("T-1", "T-2", "L-1"))
})
