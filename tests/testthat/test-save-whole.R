# What a person did is saved, still there to save, or asked about: a report
# held back, unsaved edits that are no report's, files whose last save says
# nothing of them (tflplanner#1513, step 7)

skip_on_cran()
skip_if_quick()  # slow: it writes and opens the sample study (helper.R)

.sw_study <- function(env = parent.frame()) {
  home <- local_home(env)
  suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  suppressMessages(save_study(s, home = home))
  suppressMessages(open_study("SAMPLE-01", home = home))
}
.sw_file <- function(s, id) file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
.sw_note <- function(p, id, text) {
  o <- .spec_now(p)$outputs[[id]]
  o$note <- text
  .spec_set_output(p, id, o)
}
.sw_by_hand <- function(s, id, line = "note: by hand") {
  f <- .sw_file(s, id)
  y <- readLines(f, encoding = "UTF-8")
  writeLines(c(y[!startsWith(y, "note:")], line), f, useBytes = TRUE)
}
# the program of `id` cannot be written
.sw_refuse <- function(id, env = parent.frame()) {
  real <- .program_code_last
  local_mocked_bindings(.program_code_last = function(p, output_id, ...) {
    if (identical(output_id, id)) stop("the program of ", id, " stops") else real(p, output_id, ...)
  }, .package = "tflplanner", .env = env)
}
.sw_old_state <- function(home, change) {
  f <- .state_file("SAMPLE-01", home)
  st <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  writeLines(enc2utf8(.json(change(st))), f, useBytes = TRUE)
}
.sw_dialogs <- function(env = parent.frame()) {
  shown <- new.env()
  local_mocked_bindings(showModal = function(ui, ...) shown$last <- as.character(ui),
                        showNotification = function(ui, ...) shown$said <- c(shown$said, paste(as.character(ui), collapse = " ")),
                        .package = "shiny", .env = env)
  shown
}
dm <- "T-14-1-3"
km <- "F-14-2-3"

test_that("a renamed report held back leaves the old one's file and entry as they are, and is still there to save", {
  s <- .sw_study()
  was <- readLines(.sw_file(s, dm))
  toc <- readLines(file.path(s$path, "spec", "toc.yml"))
  dlg <- .sw_dialogs()
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    rv$p <- .sw_note(rename_output(rv$p, dm, "T-X"), km, "Another's")
    # (a function: its frame ends, and the stand-in with it)
    save_refused <- function() {
      .sw_refuse("T-X", env = environment())
      session$setInputs(save = 1)
    }
    save_refused()
    expect_identical(readLines(.sw_file(s, dm)), was)
    expect_identical(readLines(file.path(s$path, "spec", "toc.yml")), toc)
    expect_false(file.exists(.sw_file(s, "T-X")))
    expect_true("note: Another's" %in% readLines(.sw_file(s, km)))
    expect_match(paste(dlg$said, collapse = " "), "Report T-X was not saved, the rest was", fixed = TRUE)
    # nobody else saved
    expect_false(any(grepl("Changes others saved", dlg$said, fixed = TRUE)))
    expect_true(session$userData$dirty())
    # the draft has it at once
    d <- .read_draft("SAMPLE-01")
    expect_identical(.renames(d$planner), stats::setNames("T-X", dm))
    expect_false(dm %in% output_ids(d$planner))
    session$setInputs(save = 2)
    expect_false(session$userData$dirty())
  })
  expect_false(file.exists(.sw_file(s, dm)))
  expect_true(file.exists(.sw_file(s, "T-X")))
})

# the question after a save that held report `id` back
# (it names the report also when nothing else was to be saved)
.sw_asked <- function(dlg, id, go = "Open anyway") {
  expect_match(dlg$last, "held_go", fixed = TRUE)
  expect_match(dlg$last, go, fixed = TRUE)
  expect_match(dlg$last, sprintf("Report %s can't be saved: ", id), fixed = TRUE)
  expect_match(dlg$last, sprintf("the program of %s stops", id), fixed = TRUE)
  # (once: not in a notification too)
  expect_false(any(grepl(sprintf("the program of %s stops", id), dlg$said, fixed = TRUE)))
  dlg$last <- ""
}

test_that("another study asked for with a report held back: asked, back stays, go on opens it and keeps the change", {
  s <- .sw_study()
  suppressMessages(new_study("S2", planner = add_output(new_planner(), "B", process_code = "b <- 2", description = "second")))
  dlg <- .sw_dialogs()
  .sw_refuse(dm)
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    rv$p <- .sw_note(.sw_note(rv$p, dm, "Mine"), km, "Another's")
    session$setInputs(nav = "studies", studies_rows_selected = match("S2", list_studies()$study_id), open_study = 1)
    session$setInputs(open_save = 1)
    .sw_asked(dlg, dm)
    # not answered, or "Go back": as it was
    expect_identical(rv$study$meta$study_id, "SAMPLE-01")
    expect_true("note: Another's" %in% readLines(.sw_file(s, km)))
    expect_true(session$userData$dirty())
    session$setInputs(held_back = 1)
    # (nothing to go on to any more)
    session$setInputs(held_go = 1)
    expect_identical(rv$study$meta$study_id, "SAMPLE-01")
    dlg$said <- NULL
    # (the rest is saved by now: nothing more was)
    session$setInputs(open_save = 2)
    .sw_asked(dlg, dm)
    session$setInputs(held_go = 2)
    expect_identical(rv$study$meta$study_id, "S2")
    # opened again: the change is offered back
    session$setInputs(studies_rows_selected = match("SAMPLE-01", list_studies()$study_id), open_study = 2)
    expect_identical(rv$study$meta$study_id, "SAMPLE-01")
    expect_identical(rv$draft$planner$spec$outputs[[dm]]$note, "Mine")
    session$setInputs(draft_restore = 1)
    expect_identical(rv$p$spec$outputs[[dm]]$note, "Mine")
  })
})

test_that("closing with a report held back: asked, also after the question about programs that stop", {
  s <- .sw_study()
  dlg <- .sw_dialogs()
  .sw_refuse(dm)
  closed <- 0L
  real <- later::later
  local_mocked_bindings(later = function(func, ...) {
    if (any(grepl("stopApp", deparse(func), fixed = TRUE))) closed <<- closed + 1L else real(func, ...)
  }, .package = "later")
  stops <- data.frame()
  local_mocked_bindings(.newly_stopping = function(...) stops)
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    rv$p <- .sw_note(rv$p, dm, "Mine")
    rv$p <- .sw_note(rv$p, km, "Another's")
    session$setInputs(close_app = 1, close_save = 1)
    .sw_asked(dlg, dm, "Close anyway")
    expect_identical(closed, 0L)
    # a program that would stop, and the report held back
    rv$p <- .sw_note(rv$p, km, "Another's again")
    stops <<- data.frame(id = km, program = "x.R", reason = "no value")
    session$setInputs(close_save = 2)
    expect_match(dlg$last, "save_stops_ok", fixed = TRUE)
    session$setInputs(save_stops_ok = 1)
    .sw_asked(dlg, dm, "Close anyway")
    expect_identical(closed, 0L)
    session$setInputs(held_go = 1)
    expect_identical(closed, 1L)
  })
  expect_identical(.read_draft("SAMPLE-01")$planner$spec$outputs[[dm]]$note, "Mine")
})

test_that("another report asked for with one held back: asked, the change stays whatever is answered", {
  s <- .sw_study()
  dlg <- .sw_dialogs()
  .sw_refuse(dm)
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    session$setInputs(target = dm)
    rv$p <- .sw_note(.sw_note(rv$p, dm, "Mine"), km, "Another's")
    session$setInputs(target = km)
    session$setInputs(switch_save = 1)
    .sw_asked(dlg, dm)
    expect_identical(session$userData$current(), dm)
    session$setInputs(held_back = 1)
    expect_identical(session$userData$current(), dm)
    # (the page has its chooser back on the open report; asked for again)
    session$setInputs(target = dm)
    session$setInputs(target = km)
    session$setInputs(switch_save = 2)
    .sw_asked(dlg, dm)
    session$setInputs(held_go = 1)
    expect_identical(session$userData$current(), km)
    expect_identical(rv$p$spec$outputs[[dm]]$note, "Mine")
    expect_true(session$userData$dirty())
  })
})

test_that("a run needs the reports saved: with one held back it does not start, and nothing is asked", {
  s <- .sw_study()
  dlg <- .sw_dialogs()
  .sw_refuse(dm)
  ran <- 0L
  local_mocked_bindings(run_batch = function(...) ran <<- ran + 1L)
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    rv$p <- .sw_note(.sw_note(rv$p, dm, "Mine"), km, "Another's")
    session$setInputs(batch_parts = "all", batch_reports = c(dm, km), batch_run = 1)
    expect_true("note: Another's" %in% readLines(.sw_file(s, km)))
    expect_identical(ran, 0L)
    expect_no_match(paste(dlg$last, ""), "held_go", fixed = TRUE)
    expect_true(any(grepl(sprintf("Report %s was not saved", dm), dlg$said, fixed = TRUE)))
  })
})

test_that("the AI tab's save is told which report was held back", {
  s <- .sw_study()
  .sw_dialogs()
  .sw_refuse(dm)
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  reload <- NULL
  local_mocked_bindings(ai_server = function(id, reload_now, ...) {
    reload <<- reload_now
    list(api_jobs = list(jobs = function() NULL))
  })
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    ok <- shiny::isolate(reload(save = TRUE, after = function(p) .sw_note(.sw_note(p, dm, "Mine"), km, "Another's")))
    expect_false(isTRUE(ok))
    expect_match(.saved_but(ok), paste0("but not report ", dm, ":"), fixed = TRUE)
    expect_true("note: Another's" %in% readLines(.sw_file(s, km)))
    expect_null(.saved_but(shiny::isolate(reload())))
  })
})

test_that("no copy of the files at the last save, files and unsaved changes of one part: asked which to keep", {
  no_copy <- function() .sw_old_state(tflplanner_home(), function(st) {
    st$format <- 3L
    st$text <- NULL
    st
  })
  note <- function(p) p$spec$outputs[[dm]]$note
  for (answer in c("merge_files", "merge_mine")) {
    want <- if (answer == "merge_mine") "Mine" else "by hand"
    # opened with the files changed, edited, and left; the files changed again: a draft
    s <- .sw_study()
    no_copy()
    .sw_by_hand(s, dm, "note: by hand before")
    dlg <- .sw_dialogs()
    shiny::testServer(server_for("SAMPLE-01"), {
      session$flushReact()
      rv <- session$userData$rv
      expect_match(dlg$last, "no part can be left out this time", fixed = TRUE)
      session$setInputs(adopt_ok = 1)
      rv$p <- .sw_note(.sw_note(rv$p, dm, "Mine"), km, "Mine alone")
      session$flushReact()
      session$elapse(5000)
    })
    .sw_by_hand(s, dm)
    shiny::testServer(server_for("SAMPLE-01"), {
      session$flushReact()
      rv <- session$userData$rv
      session$setInputs(adopt_parts = rv$spec$parts, adopt_ok = 1)
      expect_match(dlg$last, "merge_mine", fixed = TRUE)
      expect_match(dlg$last, dm, fixed = TRUE)
      do.call(session$setInputs, stats::setNames(list(1), answer))
      expect_identical(note(rv$p), want)
      expect_identical(rv$p$spec$outputs[[km]]$note, "Mine alone")
    })
    # an open session: "Read the changed files"
    s <- .sw_study()
    shiny::testServer(server_for("SAMPLE-01"), {
      session$flushReact()
      rv <- session$userData$rv
      rv$p <- .sw_note(.sw_note(rv$p, dm, "Mine"), km, "Mine alone")
      no_copy()
      .sw_by_hand(s, dm)
      session$setInputs(spec_reload = 1)
      expect_match(dlg$last, "merge_mine", fixed = TRUE)
      do.call(session$setInputs, stats::setNames(list(1), answer))
      expect_identical(note(rv$p), want)
      expect_identical(rv$p$spec$outputs[[km]]$note, "Mine alone")
      expect_true(session$userData$dirty())
    })
  }
})

test_that("a draft whose study's last save kept no copy of the files: said, and kept as a file", {
  s <- .sw_study()
  a <- s
  a$planner <- .sw_note(a$planner, dm, "Mine")
  .write_draft(a)
  .sw_old_state(tflplanner_home(), function(st) {
    st$format <- 3L
    st$text <- NULL
    st
  })
  .sw_by_hand(s, dm)
  dlg <- .sw_dialogs()
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    session$setInputs(adopt_ok = 1)
    expect_match(paste(dlg$said, collapse = " "), "could not be read back, and none was taken back", fixed = TRUE)
  })
  kept <- list.files(dirname(.draft_file("SAMPLE-01", tflplanner_home())), "^draft-unread", full.names = TRUE)
  expect_length(kept, 1L)
  expect_true(any(grepl("Mine", readLines(kept, encoding = "UTF-8"), fixed = TRUE)))
})

test_that("a held-back save says that others' changes came in only when they did", {
  s <- .sw_study()
  dlg <- .sw_dialogs()
  .sw_refuse(dm)
  # (this save gives a table its widths: a stand-in of the build's)
  local_mocked_bindings(tfl_fill_widths = function(dir, output_id, ...) {
    f <- file.path(dir, "spec", "outputs", "T-14-1-1.yml")
    o <- tflspec::tfl_read_output(f)
    if (.has_widths(o)) return(character())
    o$content[[length(o$content) + 1L]] <- tflspec::tfl_item("plan_columns", list(widths = list(row_label = 3, .values = 1)))
    tflspec::tfl_write_output(o, f)
    "T-14-1-1"
  }, .package = "tflspec")
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    # (a table with no widths: this save gives it the default ones)
    o <- .drop_widths(.spec_now(rv$p)$outputs[["T-14-1-1"]])
    o$note <- "Mine"
    rv$p <- .sw_note(.spec_set_output(rv$p, "T-14-1-1", o), dm, "Held")
    session$setInputs(save = 1)
    expect_true(.has_widths(rv$p$spec$outputs[["T-14-1-1"]]))
    expect_false(any(grepl("Changes others saved", dlg$said, fixed = TRUE)))
    other <- suppressMessages(open_study("SAMPLE-01"))
    was <- other
    other$planner <- .sw_note(other$planner, "T-14-1-2", "Theirs")
    suppressMessages(save_study(other, base = was))
    rv$p <- .sw_note(rv$p, "T-14-1-1", "Mine again")
    session$setInputs(save = 2)
    expect_true(any(grepl("Changes others saved", dlg$said, fixed = TRUE)))
    expect_identical(rv$p$spec$outputs[["T-14-1-2"]]$note, "Theirs")
    expect_identical(rv$p$spec$outputs[[dm]]$note, "Held")
  })
})

test_that("page edits alone are a draft, and stay over changed files whatever is answered", {
  s <- .sw_study()
  edits <- list("tflspec_v1/page_standard" = list(font = "left unsaved"))
  a <- s
  a$planner$style_edits <- edits
  .write_draft(a)
  .sw_dialogs()
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    expect_identical(rv$draft$planner$style_edits, edits)
    session$setInputs(draft_restore = 1)
    expect_identical(rv$p$style_edits, edits)
    expect_true(session$userData$dirty())
  })
  a$planner <- .sw_note(a$planner, dm, "Mine")
  for (answer in c("merge_files", "merge_mine")) {
    .write_draft(a)
    .sw_by_hand(s, dm, paste("note: by hand", answer))
    shiny::testServer(server_for("SAMPLE-01"), {
      session$flushReact()
      rv <- session$userData$rv
      session$setInputs(adopt_parts = rv$spec$parts, adopt_ok = 1)
      expect_false(is.null(rv$spec_merge))
      do.call(session$setInputs, stats::setNames(list(1), answer))
      expect_identical(rv$p$style_edits, edits, info = answer)
    })
    suppressMessages(open_study("SAMPLE-01"))
    a <- suppressMessages(open_study("SAMPLE-01"))
    a$planner$style_edits <- edits
    a$planner <- .sw_note(a$planner, dm, paste("Mine", answer))
  }
  # read again with unsaved edits
  .drop_draft("SAMPLE-01")
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    rv$p$style_edits <- edits
    .sw_by_hand(s, dm, "note: once more")
    session$setInputs(spec_reload = 1)
    expect_identical(rv$p$spec$outputs[[dm]]$note, "once more")
    expect_identical(rv$p$style_edits, edits)
  })
})

test_that("a merge that stops changes nothing of the session", {
  s <- .sw_study()
  .sw_dialogs()
  real <- .merge_units
  stops <- FALSE
  local_mocked_bindings(.merge_units = function(...) if (stops) stop("it stops") else real(...))
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    rv$p <- .sw_note(rv$p, dm, "Mine")
    was <- list(rv$p, rv$saved, rv$study)
    .sw_by_hand(s, km)
    stops <<- TRUE
    session$setInputs(spec_reload = 1)
    stops <<- FALSE
    expect_identical(list(rv$p, rv$saved, rv$study), was)
    # (the next save merges the files' change all the same)
    session$setInputs(save = 1)
    expect_true("note: by hand" %in% readLines(.sw_file(s, km)))
    expect_true("note: Mine" %in% readLines(.sw_file(s, dm)))
  })
})

test_that("a state with no copy of the files: what is taken in is said, nothing is offered that does not work", {
  for (kind in c("old", "unread")) {
    home <- local_home()
    suppressMessages(sample_study_copy(home))
    s <- suppressMessages(save_study(suppressMessages(open_study("SAMPLE-01", home = home)), home = home))
    .sw_old_state(home, function(st) {
      if (kind == "old") st$format <- 3L
      st$text <- NULL
      st
    })
    .sw_by_hand(s, dm)
    dlg <- .sw_dialogs()
    before <- readLines(.state_file("SAMPLE-01", home))
    o <- suppressMessages(open_study("SAMPLE-01", home = home))
    expect_identical(o$spec$status, "adopted")
    expect_error(.apply_adoption(o, character(), home), "no part can be left out this time", fixed = TRUE)
    writeLines(before, .state_file("SAMPLE-01", home))
    shiny::testServer(server_for("SAMPLE-01"), {
      session$flushReact()
      rv <- session$userData$rv
      expect_match(dlg$last, "no part can be left out this time", fixed = TRUE)
      expect_identical(grepl("earlier tflplanner", dlg$last), kind == "old")
      expect_no_match(dlg$last, "adopt_parts|adopt_leave|the rest stay")
      session$setInputs(adopt_ok = 1)
      expect_false(rv$adopting)
      expect_identical(rv$p$spec$outputs[[dm]]$note, "by hand")
    })
    # ... and files that do not read: no button to overwrite them, and why
    writeLines(before, .state_file("SAMPLE-01", home))
    writeLines("id: [", .sw_file(s, dm))
    why <- if (kind == "old") "made by an earlier tflplanner" else "could not be read at the last save"
    expect_error(write_spec("SAMPLE-01", home), why, fixed = TRUE)
    shiny::testServer(server_for("SAMPLE-01"), {
      session$flushReact()
      session$setInputs(nav = "study")
      for (h in c(dlg$last, output$spec_card$html)) {
        expect_match(h, why, fixed = TRUE)
        expect_no_match(h, "spec_writeback|or overwrite the files")
      }
    })
  }
  for (m in unlist(.no_text_msgs)) expect_match(.error_view(m, function(x) tr(x, "ja")), "[\u3040-\u30ff]")
})

test_that("a last save whose own lines do not read does not keep the study from opening", {
  s <- .sw_study()
  state <- .state_file("SAMPLE-01", tflplanner_home())
  before <- readLines(state)
  .sw_by_hand(s, dm)
  for (class in c("tflspec_spec_form", "simpleError")) {
    writeLines(before, state)
    # (a session that has not opened the study before: it holds nothing of it)
    rm(list = ls(.state_seen, all.names = TRUE), envir = .state_seen)
    said <- character()
    local({
      local_mocked_bindings(.spec_from_text = function(...) {
        stop(structure(class = c(class, "error", "condition"), list(message = "the old lines", call = NULL)))
      })
      withCallingHandlers(o <- open_study("SAMPLE-01"), message = function(m) {
        said <<- c(said, conditionMessage(m))
        invokeRestart("muffleMessage")
      })
      expect_identical(o$spec$status, "adopted")
      expect_match(o$spec$no_was, "cannot be read", fixed = TRUE)
      expect_identical(o$planner$spec$outputs[[dm]]$note, "by hand")
      expect_true(any(grepl("the old lines", said, fixed = TRUE)))
    })
  }
})

test_that("a new report with the id of one renamed and deleted, held back: the deleted one stays deleted", {
  s <- .sw_study()
  toc <- file.path(s$path, "spec", "toc.yml")
  y <- readLines(toc, encoding = "UTF-8")
  i <- grep(paste0("id: ", dm, "$"), y)[1L]
  y[i] <- paste(y[i], "# the old one's")
  writeLines(y, toc, useBytes = TRUE)
  s <- suppressMessages(open_study("SAMPLE-01"))
  p <- remove_output(rename_output(s$planner, dm, "T-X"), "T-X")
  mine <- s
  mine$planner <- .sw_note(add_output(p, "T-X", process_code = "x <- 1", description = "New"), km, "Another's")
  .sw_refuse("T-X")
  out <- suppressMessages(.save_study(mine, tflplanner_home(), s, hold = TRUE))
  expect_identical(names(out$held$why), "T-X")
  expect_false(file.exists(.sw_file(s, dm)))
  expect_false(file.exists(.sw_file(s, "T-X")))
  on_disk <- readLines(toc, encoding = "UTF-8")
  expect_false(any(grepl(paste0("id: (", dm, "|T-X)( |$)"), on_disk)))
  back <- .put_units(out, out$held$units, out$held$ids, renamed = out$held$renamed)$planner
  expect_true("T-X" %in% names(back$spec$outputs))
  expect_false(any(grepl("the old one's", back$spec$text[["spec/toc.yml"]], fixed = TRUE)))
})

test_that("a report whose program cannot be written as its file is either keeps no other report from being saved", {
  s <- .sw_study()
  dlg <- .sw_dialogs()
  .sw_refuse(dm)
  # (nothing kept of the programs made before, nor from what: a new session after an update)
  local_mocked_bindings(.program_hash_last = function(p, id) .body_hash(.program_code_last(p, id)))
  unlink(.def_file(file.path(s$path, study_layout()[["programs_tfl"]])))
  rm(list = ls(.state_cache), envir = .state_cache)
  expect_named(.programs_refused(s$planner, s$path), dm)
  prog <- file.path(s$path, study_layout()[["programs_tfl"]], report_info(s$planner, dm)$program)
  was <- list(readLines(prog), readLines(.sw_file(s, dm)))
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    # another report edited alone: saved, all of it, the program said
    rv$p <- .sw_note(rv$p, km, "Another's")
    session$setInputs(save = 1)
    expect_true("note: Another's" %in% readLines(.sw_file(s, km)))
    expect_false(session$userData$dirty())
    expect_match(paste(dlg$said, collapse = " "), sprintf("The program of report %s could not be written", dm), fixed = TRUE)
    # it edited too: held, the other saved
    dlg$said <- NULL
    rv$p <- .sw_note(.sw_note(rv$p, dm, "Mine"), km, "Once more")
    session$setInputs(save = 2)
    expect_true("note: Once more" %in% readLines(.sw_file(s, km)))
    expect_match(paste(dlg$said, collapse = " "), sprintf("Report %s was not saved, the rest was", dm), fixed = TRUE)
    expect_true(session$userData$dirty())
    expect_identical(rv$p$spec$outputs[[dm]]$note, "Mine")
  })
  expect_identical(list(readLines(prog), readLines(.sw_file(s, dm))), was)
  # its program is not taken for the definition's, also when the study is opened anew
  .drop_draft("SAMPLE-01")
  rm(list = ls(.state_cache), envir = .state_cache)
  s <- suppressMessages(open_study("SAMPLE-01"))
  expect_identical(s$refused, dm)
  st <- study_status(s)
  k <- st$output_id == dm
  expect_identical(st$program_state[k], "unwritten")
  expect_identical(st$status[k], "error")
  expect_match(st$error[k], "the program of T-14-1-3 stops", fixed = TRUE)
  expect_false(any(st$program_state[!k] == "unwritten"))
  r <- study_review(s, data = "none", ard = FALSE, lang = "en")
  expect_identical(r$output_id[r$rule == "P03"], dm)
  expect_match(r$message[r$rule == "P03"], "the program of T-14-1-3 stops", fixed = TRUE)
  # (only what the last save could not write is looked at)
  asked <- NULL
  real <- .programs_refused
  local({
    local_mocked_bindings(.programs_refused = function(p, root, ids) {
      asked <<- c(asked, ids)
      real(p, root, ids)
    })
    study_review(s, data = "none", ard = FALSE)
    expect_identical(asked, dm)
    s$refused <- character()
    expect_false("P03" %in% study_review(s, data = "none", ard = FALSE)$rule)
    expect_identical(asked, dm)
  })
  # a run leaves it out, with words; with it alone, nothing runs
  expect_message(step <- .programs_in_step(s, c(dm, km), batch = TRUE), "T-14-1-3.R (the program of T-14-1-3 stops)", fixed = TRUE)
  expect_true(dm %in% step$stopped)
  expect_false(km %in% step$stopped)
  expect_error(suppressMessages(.programs_in_step(s, dm)), basename(prog), fixed = TRUE, class = "tflplanner_programs_unknown")
  expect_identical(readLines(prog), was[[1L]])
})

test_that("taking changes in: one choice a report, its file and entry together, and what changed is said", {
  s <- .sw_study()
  was <- lapply(c(.sw_file(s, dm), file.path(s$path, "spec", "toc.yml")), readLines, encoding = "UTF-8")
  .sw_by_hand(s, dm)
  toc <- file.path(s$path, "spec", "toc.yml")
  y <- .set_toc_key(s$planner, "label", stats::setNames(list("By hand"), dm))$spec$text[["spec/toc.yml"]]
  writeLines(y, toc, useBytes = TRUE)
  o <- suppressMessages(open_study("SAMPLE-01"))
  expect_setequal(o$spec$parts, paste0(c("report:", "entry:"), dm))
  ch <- .adopt_choices(o)
  expect_length(ch, 1L)
  expect_match(names(ch), paste0("^report ", dm, ": "))
  expect_match(names(ch), "By hand", fixed = TRUE)
  expect_match(names(ch), "by hand", fixed = TRUE)
  # one part of it given: both taken; none: both back
  expect_identical(.apply_adoption(o, ch), o)
  back <- suppressMessages(.apply_adoption(o, character()))
  expect_identical(readLines(.sw_file(s, dm), encoding = "UTF-8"), was[[1L]])
  expect_identical(readLines(toc, encoding = "UTF-8"), was[[2L]])
  # the order, a study-wide file: said in a few words; a comment alone is not asked about
  f <- file.path(s$path, tflspec::.study_path("defaults"))
  d <- readLines(f, encoding = "UTF-8")
  d <- sub("label: Black or African American", "label: Black", d)
  writeLines(d, f, useBytes = TRUE)
  rev_toc <- .spec_set_toc(back$planner, rev(.toc_entries(back$planner)))$spec$text[["spec/toc.yml"]]
  writeLines(rev_toc, toc, useBytes = TRUE)
  writeLines(c("# checked", was[[1L]]), .sw_file(s, dm), useBytes = TRUE)
  o <- suppressMessages(open_study("SAMPLE-01"))
  expect_setequal(o$spec$parts, c("file:spec/defaults.yml", .order_unit))
  ch <- .adopt_choices(o)
  expect_true("the order of the report list" %in% names(ch))
  expect_match(names(ch)[ch == "file:spec/defaults.yml"], "codelists: RACE: .* \u2192 Black$")
  # (a comment alone: read, nothing to ask)
  o <- suppressMessages(open_study("SAMPLE-01"))
  writeLines(c("# checked again", was[[1L]]), .sw_file(s, dm), useBytes = TRUE)
  o <- suppressMessages(open_study("SAMPLE-01"))
  expect_identical(o$spec$status, "touched")
  expect_identical(o$planner$spec$text[[o$planner$spec$where[[dm]]]][1L], "# checked again")
})

test_that("a save stops before a file is written when a file does not read; a file changed outside is said first", {
  s <- .sw_study()
  home <- tflplanner_home()
  mine <- s
  mine$planner <- .sw_note(mine$planner, km, "Mine")
  # (another session's save since: the merge has something to read)
  other <- s
  other$planner <- .sw_note(other$planner, "T-14-1-2", "Theirs")
  suppressMessages(save_study(other, base = s))
  .sw_by_hand(s, dm, "note: [")
  save <- function() suppressMessages(.save_study(mine, home, s, hold = TRUE))
  .sw_refuse(km)
  expect_error(save(), class = "tflplanner_spec_changed")
  # recorded as the last save left it, and still not read
  .sw_old_state(home, function(st) {
    st$files <- `attr<-`(.spec_fingerprints(s$path), "root", NULL)
    st
  })
  files <- list.files(s$path, recursive = TRUE, full.names = TRUE)
  md5 <- tools::md5sum(files)
  expect_error(save(), basename(.sw_file(s, dm)), fixed = TRUE)
  expect_identical(tools::md5sum(files), md5)
  # with nobody else's to merge, the held report's own error is the one said
  expect_error(suppressMessages(.save_study(mine, home, hold = TRUE)), "the program of F-14-2-3 stops", fixed = TRUE)
})

test_that("a draft is read where the study is now, with what reading needs alone", {
  s <- .sw_study()
  a <- s
  a$planner <- .sw_note(a$planner, dm, "Mine")
  .write_draft(a)
  dir.create(file.path(s$path, "spec", ".backup", "x"), recursive = TRUE)
  writeLines("a", file.path(s$path, "spec", ".backup", "x", "a.yml"))
  to <- file.path(dirname(s$path), "moved")
  file.rename(s$path, to)
  real <- .spec_load
  seen <- character()
  local_mocked_bindings(.spec_load = function(root) {
    seen <<- list.files(root, recursive = TRUE, all.files = TRUE)
    real(root)
  })
  d <- .read_draft("SAMPLE-01", root = to)
  expect_null(attr(d, "unread"))
  expect_identical(d$path, to)
  expect_identical(d$planner$spec$study$series_tokens, s$planner$spec$study$series_tokens)
  expect_false(any(grepl(".backup", seen, fixed = TRUE)))
})
