# The rows of a template's report are its template's: not edited in place in
# the sheets of the ARD definition (tflplanner#1513, first half).

tr_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))
}

test_that("a template report's rows are refused in the sheets, whole or its own, and the others are taken", {
  skip_on_cran()
  p <- tr_sample()$planner
  id <- "F-14-2-4"
  expect_false(is.null(.tpl_of(p, id)))
  d <- p$ard$analyses
  i <- which(d$output_id == id)[1L]
  e <- d
  e$label[i] <- "Another label"
  # the sheet of every report, and the report's own
  expect_error(set_ard_rows(p, "analyses", "", e), id, class = "tflplanner_tpl_rows")
  expect_error(set_ard_rows(p, "analyses", id, e[e$output_id %in% id, ]), class = "tflplanner_tpl_rows")
  # a row taken away, a row added
  expect_error(set_ard_rows(p, "analyses", "", d[-i, ]), class = "tflplanner_tpl_rows")
  expect_error(set_ard_rows(p, "analyses", "", rbind(d, d[i, ])), class = "tflplanner_tpl_rows")
  # its data: by the sheet, by the form's functions
  a <- p$ard$analysis_data
  k <- which(a$output_id == id)[1L]
  b <- a
  b$where[k] <- "AGE > 1"
  expect_error(set_ard_rows(p, "analysis_data", id, b[b$output_id %in% id, ]), class = "tflplanner_tpl_rows")
  expect_error(set_analysis_data(p, id, "more", "ADSL"), class = "tflplanner_tpl_rows")
  # put back as they are: taken, nothing changed
  expect_identical(set_ard_rows(p, "analyses", "", d)$ard$analyses, d)
  # a report of its own cards: as before
  j <- which(d$output_id == "T-14-1-1")[1L]
  f <- d
  f$label[j] <- "Another label"
  expect_identical(set_ard_rows(p, "analyses", "", f)$ard$analyses$label[j], "Another label")
  # the words, in the page's language
  err <- tryCatch(set_ard_rows(p, "analyses", "", e), error = identity)
  expect_match(.error_text(err), "Report F-14-2-4 has its data and analyses from the template", fixed = TRUE)
  expect_match(.error_text(err, function(x) tr(x, "ja")), "\u5e33\u7968 F-14-2-4", fixed = TRUE)
})
