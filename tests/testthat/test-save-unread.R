# A study open as last saved because its files, which nobody changed, are not
# read by the packages installed now (8-4-8-1): nothing writes the study, by
# whatever way, until they are put right

skip_on_cran()
skip_if_quick()  # slow: it writes and opens the sample study (helper.R)

# the sample study as an older tflspec saved it: a report with an argument its
# template no longer takes, and a line of the person's own
.su_study <- function(env = parent.frame()) {
  home <- local_home(env)
  suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  suppressMessages(save_study(s, home = home))
  r <- "spec/outputs/F-14-2-3.yml"
  good <- readLines(file.path(s$path, r), encoding = "UTF-8")
  bad <- c("# a line of the person's own", append(good, "  gone_arg: yes", grep("^  name: ", good)[1L]))
  writeLines(bad, file.path(s$path, r), useBytes = TRUE)
  f <- .state_file("SAMPLE-01", home)
  st <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  st$made_by$tflspec <- "0.0.1"
  st$files[[r]] <- as.list(.spec_fingerprints(s$path)[[r]])
  st$text[[r]] <- as.list(bad)
  writeLines(enc2utf8(.json(st)), f, useBytes = TRUE)
  list(home = home, path = s$path, file = file.path(s$path, r), good = good, state = f)
}
.su_open <- function(x) suppressMessages(open_study("SAMPLE-01", home = x$home))
# every file of the study, the hidden folders' too, byte for byte
.su_bytes <- function(x) {
  f <- list.files(x$path, all.files = TRUE, recursive = TRUE)
  lapply(stats::setNames(file.path(x$path, f), f), function(i) readBin(i, "raw", file.size(i)))
}
.su_edited <- function(p, id = p$outputs$output_id[1L]) {
  p <- .set_report_label(p, id, "Edited")
  p
}

test_that("8-4-8-1: a study whose files are not read is written by no function", {
  x <- .su_study()
  was <- .su_bytes(x)
  state <- readLines(x$state)
  s <- .su_open(x)
  expect_identical(s$spec$status, "invalid")
  refused <- function(expr) {
    e <- tryCatch(suppressMessages(expr), error = identity)
    expect_s3_class(e, "tflplanner_spec_invalid")
    expect_match(conditionMessage(e), "gone_arg", fixed = TRUE)
    expect_identical(.su_bytes(x), was)
    expect_identical(readLines(x$state), state)
  }
  mine <- s
  # the report itself edited: written whole, its template, the line and the
  # comment went
  mine$planner <- .su_edited(s$planner, "F-14-2-3")
  refused(save_study(mine, home = x$home, base = s))
  mine$planner <- .su_edited(s$planner)
  refused(save_study(mine, home = x$home))
  refused(save_study(mine, home = x$home, base = s))
  refused(save_study(mine, home = x$home, spec = "overwrite"))
  # one more report (every report's file is written then)
  mine$planner <- add_output(s$planner, "NEW-1", process_code = "a <- 1", description = "New")
  refused(save_study(mine, home = x$home, base = s))
  mine <- s
  mine$meta$title <- "Another title"
  refused(save_study(mine, home = x$home, base = s))
  # its files written again from the last save: no file was changed, they are it
  refused(write_spec("SAMPLE-01", home = x$home))
  # a trial run: refused before its folder is made
  refused(.trial_begin(s, "T-14-1-1", NULL, "T-14-1-1", "local"))
  # read again, as after an AI's reports are taken in
  refused(.ai_reload_study("SAMPLE-01", FALSE, home = x$home))
  # a run writes the programs that are not the SPEC's: a report's, its ARD's,
  # the official run's own
  ids <- c("T-14-1-1", "F-14-2-3")
  unlink(file.path(x$path, "programs", c("ard", "tfl"), "T-14-1-1.R"))
  write("# an older one", file.path(x$path, "programs", "batch.R"), append = TRUE)
  was <- .su_bytes(x)
  refused(run_study(s, ids))
  refused(update_study_ard(s, "T-14-1-1"))
  refused(run_batch(s, only = ids))
  refused(run_batch(s, exclude = ids, data = TRUE))
})

test_that("8-4-8-1: an import into a study whose files are not read writes the file it brings, no other", {
  x <- .su_study()
  out <- file.path(x$home, "copy")
  suppressMessages(export_spec_files("SAMPLE-01", out, home = x$home))
  copy <- file.path(out, "spec", "outputs", "F-14-2-3.yml")
  was <- .su_bytes(x)
  # the copy as it is, and one with another report changed: not read either
  g <- file.path(out, "spec", "outputs", "T-14-1-3.yml")
  y <- readLines(g, encoding = "UTF-8")
  writeLines(c(y[!startsWith(y, "note:")], "note: by hand"), g, useBytes = TRUE)
  e <- tryCatch(suppressMessages(import_spec_files("SAMPLE-01", out, home = x$home)), error = identity)
  expect_s3_class(e, "error")
  expect_match(conditionMessage(e), "gone_arg", fixed = TRUE)
  expect_identical(.su_bytes(x), was)
  # the report put right in the copy: taken in, the study is read again
  writeLines(x$good, copy, useBytes = TRUE)
  suppressMessages(import_spec_files("SAMPLE-01", out, home = x$home))
  now <- .su_bytes(x)
  same <- grepl("^spec/outputs/", names(was)) & !basename(names(was)) %in% c("F-14-2-3.yml", "T-14-1-3.yml")
  expect_identical(now[names(was)[same]], was[same])
  expect_identical(readLines(x$file, encoding = "UTF-8"), x$good)
  expect_identical(.su_open(x)$spec$status, "same")
})

test_that("8-4-8-1: in the app no way in saves a study whose files are not read, and the edit stays", {
  x <- .su_study()
  suppressMessages(new_study("OTHER", planner = add_output(new_planner(), "A", process_code = "a <- 1", description = "a")))
  was <- .su_bytes(x)
  shown <- character()
  local_mocked_bindings(showModal = function(ui, ...) shown <<- c(shown, as.character(ui)), .package = "shiny")
  closed <- 0L
  real <- later::later
  local_mocked_bindings(later = function(func, ...) {
    if (any(grepl("stopApp", deparse(func), fixed = TRUE))) closed <<- closed + 1L else real(func, ...)
  }, .package = "later")
  suppressWarnings(shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    way <- function(name, ..., edit = TRUE) {
      if (edit) rv$p <- .su_edited(rv$saved)
      session$flushReact()
      shown <<- character()
      session$setInputs(...)
      expect_match(paste(shown, collapse = ""), "gone_arg", fixed = TRUE, info = name)
      expect_identical(.su_bytes(x), was, info = name)
      expect_identical(rv$study$meta$study_id, "SAMPLE-01", info = name)
      if (edit) expect_identical(rv$p$outputs$description[1L], "Edited", info = name)
    }
    way("Save", save = 1)
    # the report not read itself edited: written whole, its template and lines went
    rv$p <- .su_edited(rv$saved, "F-14-2-3")
    way("Save of the report itself", save = 2, edit = FALSE)
    expect_identical(rv$p$outputs$description[rv$p$outputs$output_id == "F-14-2-3"], "Edited")
    # another report chosen, "Save" answered
    ids <- rv$p$outputs$output_id
    session$setInputs(target = ids[1L])
    rv$p <- .su_edited(rv$saved)
    session$setInputs(target = ids[2L])
    way("the report switched", switch_save = 1)
    expect_identical(session$userData$current(), ids[1L])
    # another study opened, "Save" answered
    session$setInputs(studies_rows_current = 1:2, studies_dbl = list(row = 1), open_study = 1)
    way("the study switched", open_save = 1)
    way("Save and close", close_save = 1)
    expect_identical(closed, 0L)
    # Study settings
    rv$meta$title <- "Another title"
    way("the study's settings", save = 3, edit = FALSE)
    expect_identical(rv$meta$title, "Another title")
    rv$meta <- rv$saved_meta
    # the official run: with an edit it saves first; without, and a report left
    # out, it writes the runner
    ticks <- list(batch_parts = "all", batch_reports = ids[1L], batch_code = TRUE, batch_data = FALSE)
    do.call(session$setInputs, ticks)
    way("a run with unsaved changes", batch_run = 1)
    rv$p <- rv$saved
    session$flushReact()
    write("# an older one", file.path(x$path, "programs", "batch.R"), append = TRUE)
    was <<- .su_bytes(x)
    way("a run", batch_run = 2, edit = FALSE)
    expect_null(rv$job)
    # the builder's Trial run says the same and starts nothing (.su_bytes()
    # would see trial/)
    session$setInputs(nav = "make", target = "T-14-1-1")
    way("a trial run", trial_run = 1)
    expect_length(.trial_runs(), 0L)
    # the edit is in the draft too
    rv$p <- .su_edited(rv$saved)
    session$elapse(5000)
    expect_identical(.read_draft("SAMPLE-01", x$home)$planner$outputs$description[1L], "Edited")
    # the file put right and read again: saved, the edit in it
    writeLines(x$good, x$file, useBytes = TRUE)
    session$setInputs(spec_reload = 1)
    expect_identical(rv$p$outputs$description[1L], "Edited")
    session$setInputs(save = 4)
    expect_false(session$userData$dirty())
  }))
  s <- .su_open(x)
  expect_identical(s$spec$status, "same")
  expect_identical(s$planner$outputs$description[1L], "Edited")
  expect_identical(readLines(x$file, encoding = "UTF-8"), x$good)
})

test_that("8-4-8-1: a report that waits for a required value, its study made with another version: opened, saved, finished", {
  home <- local_home()
  suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  s$planner <- .spec_add_output(s$planner, tflspec::tfl_output("F-NEW", "figure", template = .tpl_write_args(
    list(name = "tflspec_v1/f_rate_plot"), list(from = "ADAE", population = "SAF", by = "TRT01A", ref_group = "Control"))))
  suppressMessages(save_study(s, home = home))
  f <- .state_file("SAMPLE-01", home)
  st <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  st$made_by$tflspec <- "0.0.1"
  writeLines(enc2utf8(.json(st)), f, useBytes = TRUE)
  suppressWarnings(shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    expect_identical(rv$study$spec$status, "same")
    expect_setequal(.tpl_missing_report(rv$p, "F-NEW"), c("row_var", "events"))
    # another report edited: saved
    rv$p <- .su_edited(rv$p)
    session$setInputs(save = 1)
    expect_false(session$userData$dirty())
    # the value given: saved, nothing missing
    args <- .tpl_of(rv$p, "F-NEW")$args
    args$row_var <- "AEBODSYS"
    rv$p <- .write_report_population(rv$p, "F-NEW", NULL, output = .tpl_output(rv$p, "F-NEW", args))
    session$setInputs(save = 2)
    expect_false(session$userData$dirty())
  }))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  expect_identical(s$spec$status, "same")
  expect_identical(s$planner$outputs$description[1L], "Edited")
  expect_length(.tpl_missing_report(s$planner, "F-NEW"), 0L)
  expect_identical(.tpl_of(s$planner, "F-NEW")$args$row_var, "AEBODSYS")
})

test_that("8-4-8-1: neither the files nor a copy of them reads: only why is shown, nothing is saved, no file touched", {
  x <- .su_study()
  st <- jsonlite::fromJSON(x$state, simplifyVector = FALSE)
  st$text <- NULL
  writeLines(enc2utf8(.json(st)), x$state, useBytes = TRUE)
  was <- .su_bytes(x)
  s <- .su_open(x)
  expect_length(output_ids(s$planner), 0L)
  expect_message(.spec_note(s), "F-14-2-3.yml: .*gone_arg")
  expect_error(save_study(s, home = x$home, spec = "overwrite"), "gone_arg", class = "tflplanner_spec_invalid")
  shown <- character()
  local_mocked_bindings(showModal = function(ui, ...) shown <<- c(shown, as.character(ui)), .package = "shiny")
  suppressWarnings(shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    session$userData$rv$meta$title <- "Another title"
    for (click in 1:2) {
      if (click == 2L) session$setInputs(save = 1)
      txt <- paste(shown, collapse = "")
      expect_match(txt, .no_copy_words, fixed = TRUE)
      expect_match(txt, "F-14-2-3.yml", fixed = TRUE)
      expect_no_match(txt, "spec_writeback", fixed = TRUE)
      shown <<- character()
    }
    expect_length(output_ids(session$userData$rv$p), 0L)
    # the file put right: what was typed is not lost by reading it again; put back, the study is there
    writeLines(x$good, x$file, useBytes = TRUE)
    session$setInputs(spec_reload = 1)
    expect_identical(session$userData$rv$meta$title, "Another title")
    session$userData$rv$meta <- session$userData$rv$saved_meta
    session$setInputs(spec_reload = 2)
    expect_true("F-14-2-3" %in% output_ids(session$userData$rv$p))
  }))
  now <- .su_bytes(x)
  expect_identical(now[basename(names(now)) != "F-14-2-3.yml"], was[basename(names(was)) != "F-14-2-3.yml"])
})
