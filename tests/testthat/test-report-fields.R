# A report's own code, its rework, its datasets and its figure's ARD source are
# the report's object (tflplanner#1513, step 3): each field changed, emptied,
# saved and opened again says on the screen what the file says; no other
# report's file is touched.

fields_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))
}
texts <- function(p, except) {
  t <- p$spec$text
  t[setdiff(names(t), grep(except, names(t), value = TRUE))]
}
saved_again <- function(s, p) {
  s$planner <- p
  home <- getOption("tflplanner.home")
  s <- suppressMessages(save_study(s, home = home))
  list(s = s, again = suppressMessages(open_study("SAMPLE-01", home = home))$planner)
}

test_that("a figure's own code: changed, emptied, saved, opened again; the others' files stay", {
  skip_on_cran()
  s <- fields_sample()
  id <- "F-14-2-1"
  p0 <- s$planner
  p <- set_step_code(p0, id, "content", "plot <- ggplot2::ggplot()\ncontent <- plot")
  expect_identical(step_code(p, id, "content"), "plot <- ggplot2::ggplot()\ncontent <- plot")
  expect_s3_class(.spec_output(p, id)$content, "tfl_r")
  expect_identical(as.character(.spec_output(p, id)$content), step_code(p, id, "content"))
  expect_identical(texts(p, "F-14-2-1"), texts(p0, "F-14-2-1"))
  r <- saved_again(s, p)
  expect_identical(step_code(r$again, id, "content"), step_code(p, id, "content"))
  expect_true(any(grepl("ggplot2::ggplot()", readLines(file.path(s$path, "spec", "outputs", "F-14-2-1.yml")), fixed = TRUE)))
  # emptied: the step is the definition again
  q <- set_step_code(p, id, "content", "")
  expect_true(is.na(step_code(q, id, "content")))
  expect_false(.is_code_step(q, id, "content"))
  r2 <- saved_again(r$s, q)
  expect_true(is.na(step_code(r2$again, id, "content")))
  # not saved: the file is as it was
  expect_identical(readLines(file.path(s$path, "spec", "outputs", "F-14-2-2.yml")),
                   readLines(file.path(r2$s$path, "spec", "outputs", "F-14-2-2.yml")))
})

test_that("a table's data code and its rework: changed, emptied, saved, opened again", {
  skip_on_cran()
  s <- fields_sample()
  id <- "T-14-1-1"
  p0 <- s$planner
  p <- set_step_code(p0, id, "data", "data <- ard")
  expect_identical(step_code(p, id, "data"), "data <- ard")
  expect_identical(.spec_output(p, id)$data$source, "code")
  expect_identical(texts(p, id), texts(p0, id))
  r <- saved_again(s, p)
  expect_identical(step_code(r$again, id, "data"), "data <- ard")
  q <- set_step_code(r$again, id, "data", NA)
  expect_true(is.na(step_code(q, id, "data")))
  expect_false(identical(.spec_output(q, id)$data$source, "code"))
  # the rework
  w <- set_report_process_code(r$again, id, "data <- data[data$n > 0, ]")
  expect_identical(w$outputs$process_code[match(id, w$outputs$output_id)], "data <- data[data$n > 0, ]")
  expect_s3_class(.spec_output(w, id)$data$steps[[1L]], "tfl_r")
  r2 <- saved_again(r$s, w)
  expect_identical(r2$again$outputs$process_code[match(id, r2$again$outputs$output_id)], "data <- data[data$n > 0, ]")
  e <- set_report_process_code(r2$again, id, "")
  expect_true(is.na(e$outputs$process_code[match(id, e$outputs$output_id)]))
  expect_null(.spec_output(e, id)$data$steps)
})

test_that("a figure's ARD source: set, changed, emptied, saved, opened again", {
  skip_on_cran()
  s <- fields_sample()
  id <- "F-14-2-1"
  p0 <- s$planner
  p <- set_fig_ard_source(p0, id, "table:T-14-1-1")
  expect_identical(.fig_ard_source(p, id), list(kind = "table", id = "T-14-1-1"))
  expect_identical(.spec_output(p, id)$page$report$ard_source, "table:T-14-1-1")
  expect_identical(texts(p, id), texts(p0, id))
  r <- saved_again(s, p)
  expect_identical(.fig_ard_source(r$again, id)$kind, "table")
  expect_true(any(grepl("ard_source: table:T-14-1-1", readLines(file.path(s$path, "spec", "outputs", "F-14-2-1.yml")), fixed = TRUE)))
  q <- use_imported_ard(r$again, id, "x.rds")
  expect_identical(.fig_ard_source(q, id), list(kind = "import", file = "x.rds"))
  z <- set_fig_ard_source(q, id, NULL)
  expect_identical(.fig_ard_source(z, id)$kind, "none")
  expect_null(.spec_output(z, id)$page$report$ard_source)
  r2 <- saved_again(r$s, z)
  expect_identical(.fig_ard_source(r2$again, id)$kind, "none")
  expect_false(any(grepl("ard_source", readLines(file.path(s$path, "spec", "outputs", "F-14-2-1.yml")), fixed = TRUE)))
})

test_that("a report's datasets are its line of the TOC; emptied, saved, opened again", {
  skip_on_cran()
  s <- fields_sample()
  id <- "T-14-1-1"
  p0 <- s$planner
  p <- set_report_datasets(p0, id, c("adsl", "ADAE"))
  expect_identical(report_datasets(p, id), c("ADSL", "ADAE"))
  r <- saved_again(s, p)
  expect_identical(report_datasets(r$again, id), c("ADSL", "ADAE"))
  q <- set_report_datasets(r$again, id, character())
  expect_identical(length(report_datasets(q, id)), 0L)
  r2 <- saved_again(r$s, q)
  expect_identical(length(report_datasets(r2$again, id)), 0L)
})

test_that("a report on a template and a report in a shared file are refused, never written in the rows", {
  skip_on_cran()
  s <- fields_sample()
  p <- s$planner
  tpl <- .tpl_report_ids(p)
  skip_if(!length(tpl))
  expect_error(set_step_code(p, tpl[[1L]], "content", "x <- 1"), "its content comes from its template", fixed = TRUE)
  # (the ARD it reads is on its page, the report's own: taken, its template left)
  a <- set_fig_ard_source(p, tpl[[1L]], "own")
  expect_identical(.spec_output(a, tpl[[1L]])$page$report$ard_source, "own")
  expect_identical(.spec_output(a, tpl[[1L]])$template, .spec_output(p, tpl[[1L]])$template)
  rows <- p$sheets$report
  q <- p
  q$spec$where[["F-14-2-2"]] <- q$spec$where[["F-14-2-1"]]
  expect_error(set_step_code(q, "F-14-2-1", "content", "x <- 1"), "shares its file")
  expect_identical(q$sheets$report, rows)
  expect_error(set_report_datasets(p, "NO-SUCH", "ADSL"), "No report")
})

test_that("half typed R is kept as the person's text, not lost and not an error", {
  skip_on_cran()
  s <- fields_sample()
  p <- set_step_code(s$planner, "F-14-2-1", "content", "x <- c(1,")
  expect_identical(step_code(p, "F-14-2-1", "content"), "x <- c(1,")
  q <- set_report_process_code(p, "T-14-1-1", "data <- data[data$n >")
  expect_identical(q$outputs$process_code[match("T-14-1-1", q$outputs$output_id)], "data <- data[data$n >")
  r <- set_step_code(q, "T-14-1-1", "data", "d <- (")
  expect_identical(step_code(r, "T-14-1-1", "data"), "d <- (")
})

test_that("the refusals are classed errors, and the old-study migration says it and goes on", {
  skip_on_cran()
  s <- fields_sample()
  q <- s$planner
  q$spec$where[["F-14-2-2"]] <- q$spec$where[["F-14-2-1"]]
  e <- tryCatch(set_step_code(q, "F-14-2-1", "content", "x <- 1"), error = identity)
  expect_s3_class(e, "tflplanner_said")
  expect_match(conditionMessage(e), "shares its file")
  expect_message(m <- .migrate_step_code(q, list(`F-14-2-1` = "plot <- ggplot2::ggplot()"), user = "F-14-2-1"),
                 "not moved into the report")
  expect_identical(m$spec$outputs[["F-14-2-1"]], q$spec$outputs[["F-14-2-1"]])
})

test_that("a plain planner with no SPEC keeps the rows, and nobody else assigns these columns", {
  p <- add_output(new_planner(), "F-1", type = "figure")
  p <- set_step_code(p, "F-1", "content", "content <- 1")
  expect_identical(step_code(p, "F-1", "content"), "content <- 1")
  p <- set_fig_ard_source(p, "F-1", "own")
  expect_identical(.fig_ard_source(p, "F-1")$kind, "own")
  p <- set_report_datasets(p, "F-1", "adsl")
  expect_identical(report_datasets(p, "F-1"), "ADSL")
  # (R/: the rows of these facts are set in the writers' plain branch, the old-study migration
  # (step_code.R) and, until their steps, copy_output() and the rename's reference (planner.R, fig_ard.R))
  src <- list.files(testthat::test_path("..", "..", "R"), "[.]R$", full.names = TRUE)
  if (!length(src)) skip("no R/ folder")
  hits <- unlist(lapply(src, function(f) {
    l <- readLines(f, warn = FALSE)
    g <- grep("(data_code|content_code)\\[[^]]*\\] <-|outputs\\$process_code\\[[^]]*\\] <-|outputs\\$datasets\\[[^]]*\\] <-|\\$ard_source\\[[^]]*\\] <-", l)
    if (length(g)) paste0(basename(f), ":", g)
  }))
  expect_true(all(sub(":.*", "", hits) %in% c("fig_ard.R", "step_code.R", "report_fields.R", "planner.R")), info = paste(hits, collapse = " "))
})

test_that("a report's description is written into its object: changed, emptied, saved, opened again", {
  skip_on_cran()
  s <- fields_sample()
  id <- "T-14-1-1"
  p0 <- s$planner
  of <- function(p) p$outputs$description[match(id, p$outputs$output_id)]
  toc <- function(p) .toc_entries(p)[[id]]$label
  p <- .set_report_description(p0, id, "A new description")
  expect_identical(of(p), "A new description")
  expect_identical(toc(p), "A new description")
  expect_identical(.spec_output(p, id)$label, "A new description")
  # no other report's file is touched
  expect_identical(texts(p, "T-14-1-1[.]yml|toc[.]yml"), texts(p0, "T-14-1-1[.]yml|toc[.]yml"))
  r <- saved_again(s, p)
  expect_identical(of(r$again), "A new description")
  expect_identical(.spec_output(r$again, id)$label, "A new description")
  # the same words again: nothing is written
  expect_identical(.set_report_description(r$again, id, "A new description")$spec$text, r$again$spec$text)
  # emptied: gone from the line and from the file
  q <- .set_report_description(r$again, id, "")
  expect_true(is.na(of(q)))
  expect_null(toc(q))
  expect_true(is.na(.spec_output(q, id)$label %||% NA))
  r2 <- saved_again(r$s, q)
  expect_true(is.na(of(r2$again)))
  expect_true(is.na(.spec_output(r2$again, id)$label %||% NA))
})

# A field the report cannot take says why and leaves the session and the
# report as they were; a save afterwards works
test_that("R code typed where a report has none is refused on the screen, not the end of the session", {
  skip_on_cran()
  s <- fields_sample()
  # a table whose data steps are calls: no rework of R over them
  o <- .spec_output(s$planner, "T-14-1-1")
  o$data$steps <- list(tflspec::tfl_item("dplyr::slice_head", list(n = 100L)))
  s$planner <- .spec_set_report(s$planner, "T-14-1-1", o)
  suppressMessages(save_study(s))
  words <- new.env()
  testthat::local_mocked_bindings(showNotification = function(ui, ...) words$said <- paste(ui, collapse = " "),
                                  .package = "shiny")
  refused <- function(rv, session, target, step, input, value, why) {
    open_report(session, target, step = step)
    session$flushReact()
    before <- .spec_output(rv$p, target)
    words$said <- ""
    do.call(session$setInputs, stats::setNames(list(value), input))
    expect_match(words$said, why)
    expect_identical(.spec_output(rv$p, target), before)
  }
  shiny::testServer(server_for("SAMPLE-01"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make")
    refused(rv, session, "T-14-1-1", "content", "process_code", "data <- head(data)", "not R code|R のコードではない")
    # a figure's analysis data is rows, not code
    refused(rv, session, "F-14-2-1", "ard", "dc_code", "d <- adsl", "analysis data|解析データ")
    # the session goes on: another field is taken, and the study saves
    session$setInputs(description = "typed after the refusals")
    expect_identical(rv$p$outputs$description[match("F-14-2-1", rv$p$outputs$output_id)],
                     "typed after the refusals")
    st <- rv$study
    st$planner <- rv$p
    expect_error(suppressMessages(save_study(st)), NA)
  })
})
