# Unsaved changes taken back in a new session: the study whole, or nothing

test_that("a draft taken back keeps what the study has from its series; no program but the changed report's is written anew", {
  skip_on_cran()
  home <- withr::local_tempdir()
  withr::local_options(tflplanner.home = home)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  suppressMessages(save_study(s, home = home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  was <- s$planner$spec$study
  expect_gt(length(was$series_tokens), 0L)
  md5 <- function() {
    f <- list.files(file.path(s$path, "programs"), "[.]R$", recursive = TRUE)
    stats::setNames(unname(tools::md5sum(file.path(s$path, "programs", f))), f)
  }
  before <- md5()
  # a report added, in the spec only the draft holds
  id <- Filter(function(i) !is.null(.tpl_of(s$planner, i)), s$planner$outputs$output_id)[[1L]]
  tp <- .tpl_of(s$planner, id)
  s$planner <- .spec_add_output(s$planner, tflspec::tfl_output("T-NEW", s$planner$spec$outputs[[id]]$kind,
                                                               template = list(name = tp$name, args = tp$args)))
  .write_draft(s, home)
  d <- .read_draft("SAMPLE-01", home)
  expect_null(attr(d, "unread"))
  now <- d$planner$spec$study
  for (k in setdiff(names(was), "toc")) expect_identical(now[[k]], was[[k]], info = k)
  # taken back in a new session (as the app does) and saved
  s2 <- suppressMessages(open_study("SAMPLE-01", home = home))
  s2$planner <- .study_spec_keys(d$planner)
  suppressMessages(save_study(s2, home = home))
  after <- md5()
  expect_true("tfl/T-NEW.R" %in% names(after))
  same <- setdiff(names(before), "batch.R")
  expect_identical(after[same], before[same])
})

test_that("a draft whose spec cannot be read is not taken back in part: said, and kept", {
  skip_on_cran()
  home <- withr::local_tempdir()
  withr::local_options(tflplanner.home = home)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  s$planner$spec$text[["spec/toc.yml"]] <- "a: [1"
  .write_draft(s, home)
  f <- .draft_file("SAMPLE-01", home)
  bytes <- readLines(f, warn = FALSE)
  d <- .read_draft("SAMPLE-01", home)
  expect_null(d$planner$spec)
  expect_type(attr(d, "unread"), "character")
  kept <- .keep_draft_aside("SAMPLE-01", home)
  expect_false(file.exists(f))
  expect_match(basename(kept), "^draft-unread-")
  expect_identical(readLines(kept, warn = FALSE), bytes)
})
