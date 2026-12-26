# A code SPEC figure report drawn by a content function's card
# (`- km_curves: {...}`): a save keeps it, the checks do not call it an
# error (and say a real problem), and the program is tflspec's call.
# Fictional data only (the sample study).

# The sample study with a figure report F-9 that has the card: written the way
# tflspec writes a series figure template out (tfl_template_to_spec()), added
# to the TOC, taken in
fk_study <- function(extra = list(), env = parent.frame()) {
  skip_if_not(exists(".fig_content_card", envir = asNamespace("tflspec"), inherits = FALSE),
              "tflspec has no content function card yet")
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  f <- file.path(s$path, "spec", "outputs", "F-9.yml")
  writeLines(c("id: F-9", "kind: figure", "label: KM by arm",
               "data:", "  - id: adsl_sub", "    population: SAF",
               "template:", "  name: tflspec_v1/f_km_fn",
               "  population: SAF", "  param: OS", "  time_unit: months", "  by: TRT01A"), f)
  # (the study reads only its own copy of the template)
  invisible(tfl_copy_templates(s$path, series = test_series))
  spec <- tflspec::tfl_template_to_spec(tflspec::tfl_read_output(f),
                                        tflspec::tfl_read_study_spec(s$path))
  spec$content[[1L]]$args <- c(spec$content[[1L]]$args, extra)
  tflspec::tfl_write_output(spec, f)
  cat("  - id: F-9\n    kind: figure\n    label: KM by arm\n",
      file = file.path(s$path, "spec", "toc.yml"), append = TRUE)
  list(study = suppressMessages(reload_from_spec(s$meta$study_id, home = home)),
       home = home, file = f, card = spec$content[[1L]], template = spec$template)
}

test_that("a save writes the card back as it was (an edit of the report)", {
  skip_on_cran()
  k <- fk_study()
  s <- k$study
  # the report's description edited, as the GUI does on a save of the figure
  i <- match("F-9", s$planner$outputs$output_id)
  s$planner$outputs$description[i] <- "KM by arm (changed)"
  s <- suppressMessages(save_study(s, home = k$home))
  expect_true(s$files$status[match(normalizePath(k$file, "/"), normalizePath(s$files$file, "/"))] %in%
                c("written", "unchanged"))
  txt <- readLines(k$file)
  expect_false("figure:" %in% txt)
  expect_true("  - km_curves:" %in% txt)
  back <- tflspec::tfl_read_output(k$file)
  expect_length(back$content, 1L)
  expect_identical(back$content[[1L]]$fn, "km_curves")
  expect_identical(back$content[[1L]]$args, k$card$args)
  # (a code SPEC report names its kind's style as its template, as
  # tfl_template_to_spec() wrote it: kept)
  expect_identical(back$template, k$template)
  # and it still reads back into the planner
  s2 <- suppressMessages(open_study(s$path, home = k$home))
  expect_true("F-9" %in% s2$planner$outputs$output_id)
  expect_identical(.fig_card_name(.fig_list(s2$planner, "F-9")), "km_curves")
})

test_that("the checks pass a card report, and say an argument the function does not take", {
  skip_on_cran()
  k <- fk_study()
  fig_rows <- function(s) {
    r <- .check_spec(s, "F-9")
    r[grepl("figure", r$column) | grepl("F-9", r$file), , drop = FALSE]
  }
  expect_identical(nrow(fig_rows(k$study)), 0L)
  expect_identical(nrow(tflspec::tfl_check_spec(tflspec::tfl_read_study_spec(k$study$path),
                                                output_id = "F-9")), 0L)
  # an argument km_curves() does not take: tflspec's check says it
  k2 <- tryCatch(fk_study(list(colour = "red")), error = function(e) e)
  msg <- if (inherits(k2, "error")) conditionMessage(k2) else
    paste(fig_rows(k2$study)$message, collapse = "\n")
  expect_match(msg, "km_curves() takes no argument colour", fixed = TRUE)
})

test_that("the program calls the figure content, the model's fit first", {
  skip_on_cran()
  k <- fk_study()
  code <- program_code(k$study$planner, "F-9")
  fit <- grep("km_fit <-", code, fixed = TRUE)
  call <- grep("^content <- km_curves\\(", code)
  expect_length(call, 1L)
  expect_true(length(fit) >= 1L && fit[1L] < call)
  expect_match(paste(code, collapse = "\n"), "Surv(AVAL, CNSR == 0) ~ TRT01A", fixed = TRUE)
  expect_match(paste(code, collapse = "\n"), "time_unit = \"months\"", fixed = TRUE)
  # not the designer's empty plot
  expect_false(any(grepl("^plot <- ggplot\\(\\)", code)))
  expect_true(any(grepl("rtf_figures(content)", code, fixed = TRUE)))
  # it reads as R
  expect_no_error(parse(text = code))
})
