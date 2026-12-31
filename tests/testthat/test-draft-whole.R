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

test_that("a draft over files changed by hand since: its reports' templates and arguments are taken back, or asked about", {
  skip_on_cran()
  # `by_hand`: the reports whose files a hand changes after the draft;
  # `after`: what the user does, and what the study then is
  drafted <- function(by_hand, after) {
    home <- local_home()
    suppressMessages(sample_study_copy(home))
    s <- suppressMessages(open_study("SAMPLE-01", home = home))
    suppressMessages(save_study(s, home = home))
    s <- suppressMessages(open_study("SAMPLE-01", home = home))
    id <- Filter(function(i) !is.null(.tpl_of(s$planner, i)), s$planner$outputs$output_id)[[1L]]
    tp <- .tpl_of(s$planner, id)
    args <- tp$args
    args$x_label <- "Left unsaved"
    s$planner <- .write_report_population(s$planner, id, NULL, output = .tpl_output(s$planner, id, args))
    s$planner <- .spec_add_output(s$planner, tflspec::tfl_output("T-NEW", s$planner$spec$outputs[[id]]$kind,
                                                                 template = list(name = tp$name, args = args)))
    .write_draft(s, home)
    for (i in if (by_hand %in% c("same", "other place")) id else by_hand) {
      f <- file.path(s$path, "spec", "outputs", paste0(i, ".yml"))
      y <- readLines(f, encoding = "UTF-8", warn = FALSE)
      # (the very argument the draft changed, too)
      if (identical(by_hand, "same")) y <- sub("x_label: .*", "x_label: By hand", y)
      writeLines(c(y[!startsWith(y, "note:")], "note: by hand"), f, useBytes = TRUE)
    }
    shiny::testServer(server_for("SAMPLE-01"), {
      session$flushReact()
      rv <- session$userData$rv
      # (first the files' changes taken in, as the app asks)
      expect_true(rv$adopting)
      expect_no_warning(session$setInputs(adopt_parts = rv$study$spec$parts, adopt_ok = 1))
      expect_no_warning(after(session, rv))
      session$setInputs(save = 1)
    })
    s <- suppressMessages(open_study("SAMPLE-01", home = home))
    note <- function(i) s$planner$spec$outputs[[i]]$note
    list(label = .tpl_of(s$planner, id)$args$x_label, said = args$x_label,
         new = .tpl_of(s$planner, "T-NEW"), name = tp$name, args = args, note = note, id = id)
  }
  # another report's file: both the draft's and the hand's
  r <- drafted("T-14-1-2", function(session, rv) {
    expect_false(is.null(rv$draft))
    session$setInputs(draft_restore = 1)
  })
  expect_identical(r$label, r$said)
  expect_identical(r$new$name, r$name)
  expect_identical(r$new$args$x_label, r$said)
  expect_match(paste(unlist(r$note("T-14-1-2")), collapse = " "), "by hand")
  # the same report's file, another place in it: both, nothing asked
  r <- drafted("other place", function(session, rv) session$setInputs(draft_restore = 1))
  expect_identical(r$label, r$said)
  expect_match(paste(unlist(r$note(r$id)), collapse = " "), "by hand")
  # the same argument of it: asked, and the draft's kept when so answered
  r <- drafted("same", function(session, rv) session$setInputs(merge_mine = 1))
  expect_identical(r$label, r$said)
  expect_identical(r$new$name, r$name)
  # ... or the file's
  r <- drafted("same", function(session, rv) session$setInputs(merge_files = 1))
  expect_identical(r$label, "By hand")
  expect_match(paste(unlist(r$note(r$id)), collapse = " "), "by hand")
})

test_that("a study with template reports left without saving, its report list edited: offered back when opened again", {
  skip_on_cran()
  home <- local_home()
  suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  suppressMessages(save_study(s, home = home))
  new_study("S2", planner = add_output(new_planner(), "B", process_code = "b <- 2", description = "second"))
  # (the draft has the edit in the files' text)
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  s$planner <- .set_report_label(s$planner, s$planner$outputs$output_id[1], "left unsaved")
  .write_draft(s, home)
  d <- .read_draft("SAMPLE-01", home)
  expect_null(attr(d, "unread"))
  expect_match(paste(d$planner$spec$text[["spec/toc.yml"]], collapse = " "), "left unsaved", fixed = TRUE)
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    expect_false(is.null(rv$draft))
    expect_no_warning(session$setInputs(draft_restore = 1))
    expect_identical(rv$p$outputs$description[1], "left unsaved")
    session$setInputs(save = 1)
  })
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  expect_identical(s$planner$outputs$description[1], "left unsaved")
  expect_length(list.files(dirname(.draft_file("SAMPLE-01", home)), "^draft"), 0L)
  # a report only taken out
  s$planner <- .spec_set_output(s$planner, "T-14-1-2", NULL)
  .write_draft(s, home)
  d <- .read_draft("SAMPLE-01", home)
  expect_null(attr(d, "unread"))
  expect_false("T-14-1-2" %in% names(d$planner$spec$outputs))
})
