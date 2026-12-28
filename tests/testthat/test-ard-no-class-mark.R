# Neither the class `tfl_ard_spec` nor the mark `tflspec_subjects_in` decides anything in R/:
# a definition is made into its inner form where it is read (.ard_given()), by its content.

test_that("no code in R/ asks the class tfl_ard_spec or the mark tflspec_subjects_in", {
  skip_on_cran()
  dir <- normalizePath(file.path(testthat::test_path(), "..", "..", "R"), mustWork = FALSE)
  skip_if_not(dir.exists(dir))
  hits <- character()
  walk <- function(e, f) {
    if (is.call(e)) {
      head <- if (is.symbol(e[[1L]])) as.character(e[[1L]]) else ""
      args <- as.list(e)[-1L]
      strs <- Filter(is.character, args)
      if (head %in% c("inherits", "attr", "class", "is") && any(unlist(strs) %in% c("tfl_ard_spec", "tflspec_subjects_in")) &&
          !(head == "attr" && length(e) == 4L)) hits <<- c(hits, f)
      if (identical(head, "attr") && any(unlist(strs) %in% "tflspec_subjects_in")) hits <<- c(hits, f)
      for (i in seq_along(e)) if (!identical(e[[i]], quote(expr = ))) walk(e[[i]], f)
    } else if (is.pairlist(e) || is.expression(e)) {
      for (i in seq_along(e)) if (!identical(e[[i]], quote(expr = ))) walk(e[[i]], f)
    }
  }
  for (f in list.files(dir, "[.]R$", full.names = TRUE)) {
    for (e in parse(f, keep.source = FALSE)) walk(e, basename(f))
  }
  expect_identical(unique(hits), character())
})
