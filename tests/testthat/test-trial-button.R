# The report builder's one button, "Trial run" (4-1-7 to 4-1-7-7,
# R/srv_trial.R): the preview, then the RTF by the report's own program from
# the same ARD, and the line beside the button.

skip_if_quick()  # slow: it runs reports' programs (helper.R)

tb_text <- function(x) if (is.null(x)) "" else add_text(x$html)
# what the app does after a press: the step after the preview is drawn, then
# the run, until a run other than `before` has ended
tb_wait <- function(session, study, id, before, secs = 120) {
  t0 <- Sys.time()
  repeat {
    later::run_now(0.2)
    session$flushReact()
    # (the app's own timers: the line looks at the run again)
    session$elapse(700)
    x <- .trial_state(study, id)
    if (x$state %in% c("done", "error") && !identical(c(x$rtf, x$since), before)) {
      # (it may have ended after the line's last look: one more, then)
      session$elapse(700)
      return(x)
    }
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > secs) stop("the trial did not end: ", x$state)
  }
}
tb_press <- function(session, study, id, n) {
  was <- .trial_state(study, id)
  suppressWarnings(suppressMessages(session$setInputs(trial_run = n)))
  suppressWarnings(suppressMessages(tb_wait(session, study, id, c(was$rtf, was$since))))
}
# the study's files, every one but the trial's, with their md5
tb_md5 <- function(root) {
  f <- list.files(root, recursive = TRUE, all.files = TRUE, full.names = TRUE)
  tools::md5sum(f[!grepl("/trial/", f, fixed = TRUE)])
}
tb_rtf <- function(x) paste(readLines(x$rtf, warn = FALSE), collapse = "\n")
# the ARD a trial's program read (beside its RTF)
tb_ard <- function(x, id) readRDS(file.path(dirname(x$rtf), "..", "ard", "report", paste0(id, ".rds")))
tb_clean <- function(id) unlink(file.path(open_study(id)$path, "trial"), recursive = TRUE, force = TRUE)

test_that("a table: the RTF from the preview's ARD; the ARD kept, made again after a change; marks", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  before <- tb_md5(s$path)
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    x1 <- tb_press(session, s, "T-14-1-3", 1)
    expect_identical(x1$state, "done")
    rows <- ard_raw(s, "T-14-1-3", rows = TRUE)
    got <- tb_ard(x1, "T-14-1-3")
    same <- setdiff(names(rows), c("output_id", "population_id"))
    expect_identical(as.data.frame(got)[same], as.data.frame(rows)[same])
    # (no ARD program ran in the trial: it took the preview's)
    expect_false(file.exists(file.path(dirname(x1$rtf), "..", "..", "programs", "ard", "T-14-1-3.R")))
    expect_identical(tb_md5(s$path), before)
    expect_match(tb_text(output$trial_line), "RTF made", fixed = TRUE)
    expect_false(grepl("Changed since", tb_text(output$trial_line), fixed = TRUE))
    made <- ard_info(s, "T-14-1-3")
    # a save changes nothing the RTF is made from: no mark
    suppressWarnings(suppressMessages(session$setInputs(save = 1)))
    before <- tb_md5(s$path)
    session$flushReact()
    session$elapse(500)
    expect_false(grepl("Changed since", tb_text(output$trial_line), fixed = TRUE))

    # another report on the screen: its own line; back: this one's
    session$setInputs(target = "T-14-1-1")
    session$elapse(500)
    expect_false(grepl("RTF made", tb_text(output$trial_line), fixed = TRUE))
    session$setInputs(target = "T-14-1-3")
    session$elapse(500)
    expect_match(tb_text(output$trial_line), "RTF made", fixed = TRUE)

    # pressed again with nothing changed: the ARD is the one kept
    x2 <- tb_press(session, s, "T-14-1-3", 2)
    expect_identical(ard_info(s, "T-14-1-3"), made)

    # a change of the definition: the RTF stays, marked
    p <- rv$p
    pp <- ard_rows(p, "populations", "")
    pp$where[1L] <- "AGE > 1"
    p <- set_ard_rows(p, "populations", "", pp)
    rv$p <- p
    rv$ver <- rv$ver + 1L
    # (the line waits for typing to stop)
    session$flushReact()
    session$elapse(500)
    expect_match(tb_text(output$trial_line), "RTF made.*Changed since")
    x3 <- tb_press(session, s, "T-14-1-3", 3)
    expect_false(identical(ard_info(s, "T-14-1-3")$print, made$print))
    expect_identical(x3$state, "done")
    # ... and the data's
    made <- ard_info(s, "T-14-1-3")
    ds <- rv$p$ard$datasets$path
    f <- .data_file(s$path, ds[!is.na(ds) & nzchar(ds)])[1L]
    was <- file.mtime(f)
    Sys.setFileTime(f, was - 86400)
    x4 <- tb_press(session, s, "T-14-1-3", 4)
    expect_false(identical(ard_info(s, "T-14-1-3")$print, made$print))
    Sys.setFileTime(f, was)
  })
})

# the report's analyses by another variable: its ARD is left behind
tb_change_by <- function(rv, id) {
  p <- rv$p
  i <- which(p$ard$analyses$output_id == id & p$ard$analyses$by %in% "TRT01A")
  a <- ard_rows(p, "analyses", "")
  a$by[i] <- "SEX"
  p <- set_ard_rows(p, "analyses", "", a)
  rv$p <- p
  rv$ver <- rv$ver + 1L
}

test_that("a press draws the table once in each place when it is made anew, and not again when nothing is new", {
  id <- sample_for_add()
  drawn <- 0L
  real <- preview_html
  local_mocked_bindings(preview_html = function(...) {
    drawn <<- drawn + 1L
    real(...)
  })
  # (the preview alone: no program is run behind it)
  local_mocked_bindings(.trial_texts_start = function(...) stop("not run here"))
  s <- open_study(id)
  ds <- s$planner$ard$datasets$path
  f <- .data_file(s$path, ds[!is.na(ds) & nzchar(ds)])[1L]
  shiny::testServer(server_for(id), {
    press <- function() {
      suppressWarnings(suppressMessages(press_preview(session)))
      for (i in 1:8) {
        later::run_now(0.1)
        suppressWarnings(suppressMessages(session$flushReact()))
        session$elapse(100)
      }
    }
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    press()
    # (a data file of another time: the next press makes the ARD again)
    was <- file.mtime(f)
    Sys.setFileTime(f, was - 86400)
    drawn <<- 0L
    press()
    # (each on its pane and in its window: on the content step the last table
    # dimmed while the ARD is made, then the new one; on the page step the new)
    expect_identical(drawn, 6L)
    drawn <<- 0L
    press()
    expect_identical(drawn, 0L)
    Sys.setFileTime(f, was)
  })
  tb_clean(id)
})

test_that("a changed `by`: the preview and the RTF both say they are old, before the button", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    x <- tb_press(session, s, "T-14-1-3", 1)
    expect_identical(x$state, "done")
    session$elapse(700)
    expect_false(grepl("the ARD is outdated (Trial run makes it again)", tb_text(output$builder_preview), fixed = TRUE))
    tb_change_by(rv, "T-14-1-3")
    session$flushReact()
    session$elapse(700)
    expect_match(tb_text(output$builder_preview), "the ARD is outdated (Trial run makes it again)", fixed = TRUE)
    expect_match(tb_text(output$trial_line), "RTF made.*Changed since")
  })
})

# (the crash itself shows in a browser only, test-e2e-trial.R: testServer's
# code runs inside a reactive context)
test_that("a press's next step is worked out at the press, not when its timer runs", {
  hit <- FALSE
  held <- list(onFlushed = function(f, once) NULL)
  .trial_later({
    hit <- TRUE
    list()
  }, wait = 60, then = identity, session = held)
  expect_true(hit)
})

test_that("an error of the app's own in a press's step is said on the line; the press is free again", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  shiny::testServer(server_for(id), {
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    said <- function() grepl("The trial run stopped on an error in the app.", tb_text(output$trial_line), fixed = TRUE)
    local({
      testthat::local_mocked_bindings(.trial_start = function(...) stop("made to fail"),
                                      .env = environment())
      expect_message(
        suppressWarnings({
          session$setInputs(trial_run = 1)
          t0 <- Sys.time()
          while (!said() && difftime(Sys.time(), t0, units = "secs") < 60) {
            later::run_now(0.2)
            session$flushReact()
            session$elapse(700)
          }
        }),
        "Trial run: made to fail", fixed = TRUE)
    })
    expect_true(said())
    # the next press goes through
    x <- tb_press(session, s, "T-14-1-3", 2)
    expect_identical(x$state, "done")
    expect_false(said())
  })
})

test_that("a second report pressed at once: each has its own run, state and RTF", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  shiny::testServer(server_for(id), {
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    going <- function(report) {
      t0 <- Sys.time()
      repeat {
        later::run_now(0.2)
        session$flushReact()
        session$elapse(200)
        if (.trial_state(s, report)$state != "none") break
        if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > 120) stop("no run of ", report)
      }
    }
    suppressWarnings(suppressMessages(session$setInputs(trial_run = 1)))
    going("T-14-1-3")
    session$setInputs(target = "T-14-1-1")
    suppressWarnings(suppressMessages(session$setInputs(trial_run = 2)))
    going("T-14-1-1")
    a <- suppressWarnings(suppressMessages(tb_wait(session, s, "T-14-1-3", c(NA_character_, NA_character_))))
    b <- suppressWarnings(suppressMessages(tb_wait(session, s, "T-14-1-1", c(NA_character_, NA_character_))))
    expect_identical(c(a$state, b$state), c("done", "done"))
    expect_identical(basename(c(a$rtf, b$rtf)), c("T-14-1-3.rtf", "T-14-1-1.rtf"))
  })
})

test_that("a program that stops: the step it stopped in is named, with its log", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  user <- file.path(s$path, "programs", "study_user.R")
  was <- if (file.exists(user)) readLines(user)
  withr::defer(if (is.null(was)) unlink(user) else if (dir.exists(dirname(user))) writeLines(was, user))
  # (the study's own code, stopping in a trial's folder only: in the table's
  # content, then before any step)
  writeLines(c(was, "if (grepl(\"/trial/\", getwd(), fixed = TRUE)) plan_labels <- function(...) stop(\"no such column\")"), user)
  shiny::testServer(server_for(id), {
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    x <- tb_press(session, s, "T-14-1-3", 1)
    expect_identical(c(x$state, x$step), c("error", "content"))
    expect_true(file.exists(x$log))
    session$elapse(700)
    expect_match(tb_text(output$trial_line), "3 content: .*no such column.*Log")
    expect_match(as.character(output$trial_line$html), "trial_log", fixed = TRUE)
    writeLines(c(was, "if (grepl(\"/trial/\", getwd(), fixed = TRUE)) stop(\"before any step\")"), user)
    x <- tb_press(session, s, "T-14-1-3", 2)
    expect_identical(c(x$state, x$step), c("error", ""))
    session$elapse(700)
    expect_false(grepl("3 content:", tb_text(output$trial_line), fixed = TRUE))
  })
})

test_that("typing goes on while the RTF is made, and the run is said to be of the state before", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    suppressWarnings(suppressMessages(session$setInputs(trial_run = 1)))
    # until the run is going
    t0 <- Sys.time()
    repeat {
      later::run_now(0.2)
      session$flushReact()
      session$elapse(200)
      if (.trial_state(s, "T-14-1-3")$state %in% c("waiting", "running")) break
      if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > 120) stop("the run did not start")
    }
    session$setInputs(step = "page")
    session$setInputs(description = "Typed while the RTF was made")
    session$elapse(700)
    typed <- function() rv$p$outputs$description[rv$p$outputs$output_id == "T-14-1-3"]
    expect_identical(typed(), "Typed while the RTF was made")
    x <- suppressWarnings(suppressMessages(tb_wait(session, s, "T-14-1-3", c(NA_character_, NA_character_))))
    expect_identical(x$state, "done")
    session$elapse(700)
    expect_identical(typed(), "Typed while the RTF was made")
    expect_match(tb_text(output$trial_line), "RTF made.*Changed since")
  })
})

test_that("an unsaved change of the study's header text is in the RTF; the study's files are as they were", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  before <- tb_md5(s$path)
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    sp <- rv$p$spec
    sp$study$study$tokens$COMPANY <- "ACME Trial Words"
    p <- rv$p
    p$spec <- sp
    rv$p <- .spec_set_study_part(p, "study")
    x <- tb_press(session, s, "T-14-1-3", 1)
    expect_identical(x$state, "done")
    expect_match(tb_rtf(x), "ACME Trial Words", fixed = TRUE)
    run <- file.path(dirname(x$rtf), "..", "..")
    expect_match(paste(readLines(file.path(run, "study.yml")), collapse = " "), "ACME Trial Words", fixed = TRUE)
  })
  expect_identical(tb_md5(s$path), before)
})

test_that("a listing and a figure make their RTF; a preview with an error starts none", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    n <- 0
    for (r in c("L-16-2-7", "F-14-2-3")) {
      n <- n + 1
      session$setInputs(target = r, nav = "make", step = "content", content_nav = "content")
      x <- tb_press(session, s, r, n)
      expect_identical(x$state, "done", info = paste(r, x$message))
      expect_true(file.exists(x$rtf))
    }
    session$setInputs(target = "T-14-1-3")
    p <- rv$p
    pp <- ard_rows(p, "populations", "")
    pp$where[1L] <- "NOSUCHVARIABLE == 1"
    p <- set_ard_rows(p, "populations", "", pp)
    rv$p <- p
    rv$ver <- rv$ver + 1L
    suppressWarnings(suppressMessages(session$setInputs(trial_run = 3)))
    # (the preview's ARD is made behind: till the line says how it ended)
    t0 <- Sys.time()
    while (!grepl("RTF not made", tb_text(output$trial_line), fixed = TRUE) &&
           difftime(Sys.time(), t0, units = "secs") < 120) {
      suppressWarnings(suppressMessages(later::run_now(0.2)))
      suppressWarnings(suppressMessages(session$flushReact()))
      suppressWarnings(suppressMessages(session$elapse(200)))
    }
    expect_identical(.trial_state(s, "T-14-1-3")$state, "none")
    expect_match(tb_text(output$trial_line), "RTF not made", fixed = TRUE)
  })
})

test_that("five reports in a row: two runs at a time, the others wait their turn", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  withr::defer(.trial_end())
  five <- c("T-14-1-3", "T-14-1-1", "T-14-1-2", "L-16-2-7", "F-14-2-3")
  # (no place while the five are asked for: a start takes seconds, and the
  # first run can be through before the fifth has asked)
  withr::with_options(list(tflplanner.trial_max = 0L),
                      for (r in five) .trial_start(s, r, NULL))
  states <- function() vapply(five, function(r) .trial_state(s, r)$state, "")
  now <- states()
  expect_identical(sum(now == "running"), 2L)
  expect_identical(sum(now == "waiting"), 3L)
  most <- 0L
  t0 <- Sys.time()
  while (any(now %in% c("waiting", "running"))) {
    most <- max(most, sum(vapply(.trial_runs(), function(e) !is.null(e$px) && e$px$is_alive(), NA)))
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > 400) stop("the runs did not end")
    Sys.sleep(1)
    now <- states()
  }
  expect_identical(most, 2L)
  expect_identical(unname(now), rep("done", 5L))
})

test_that("closing the session ends the background run", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  px <- NULL
  shiny::testServer(server_for(id), {
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    suppressWarnings(suppressMessages(session$setInputs(trial_run = 1)))
    for (i in 1:600) {
      suppressWarnings(suppressMessages(later::run_now(0.2)))
      session$flushReact()
      session$elapse(200)
      if (length(.trial_runs())) px <<- .trial_runs()[[1L]]$px
      if (!is.null(px)) break
    }
    expect_true(px$is_alive())
    session$close()
  })
  # (the kill does not wait for the end; a run that ended by itself gives 0)
  px$wait(10000)
  expect_false(px$is_alive())
  expect_false(identical(px$get_exit_status(), 0L))
})

test_that("the line beside the button, state by state", {
  tr_ <- function(x) x
  text <- function(...) {
    u <- .trial_line_ui(..., t = tr_)
    if (is.null(u)) "" else add_text(as.character(shiny::tagList(u)))
  }
  none <- .trial_state_none()
  done <- utils::modifyList(none, list(state = "done", made = "2027-01-04 09:00:12", rtf = "T.rtf"))
  expect_identical(trimws(text(none, NULL, FALSE, TRUE)), "")
  expect_match(text(none, "preview", FALSE, TRUE), "Making the preview")
  expect_match(text(none, NULL, FALSE, TRUE, previewed = TRUE), "Preview only, no RTF yet")
  expect_match(text(none, "rtf", FALSE, TRUE), "Making the RTF")
  expect_match(text(done, NULL, FALSE, TRUE), "Open RTF.*Download.*RTF made 2027-01-04 09:00")
  expect_false(grepl("Open RTF", text(done, NULL, FALSE, FALSE)))
  expect_match(text(done, NULL, TRUE, TRUE), "Changed since")
  # (the last good RTF stays usable beside an error)
  err <- utils::modifyList(done, list(state = "error", message = "object 'x' not found"))
  expect_match(text(err, NULL, FALSE, TRUE), "Download.*The RTF could not be made:.*object 'x' not found")
  run <- utils::modifyList(done, list(state = "running"))
  expect_match(text(run, NULL, TRUE, TRUE), "Making the RTF.*Download.*Changed since")
  expect_match(text(utils::modifyList(done, list(state = "waiting")), NULL, FALSE, TRUE),
               "Waiting for its turn", fixed = TRUE)
})

# ---- the programs' texts, made behind the press ------------------------------

# a press, until the texts are being made (the preview is there)
tb_making <- function(session, id, n) {
  suppressWarnings(suppressMessages(session$setInputs(trial_run = n)))
  t0 <- Sys.time()
  repeat {
    suppressWarnings(suppressMessages(later::run_now(0.2)))
    session$flushReact()
    job <- shiny::isolate(session$userData$making())[[id]]
    # (the preview's job, if one is made first, has its `shown`)
    if (!is.null(job) && is.null(job$shown)) return(job$job)
    session$elapse(200)
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > 120) stop("no texts are being made")
  }
}
tb_gone <- function(job) {
  job$w$p$wait(10000L)
  !job$w$p$is_alive() && !dir.exists(job$tmp)
}

test_that("the texts made behind are the ones made here, from the study as it was given", {
  id <- sample_for_add()
  s <- open_study(id)
  for (r in c("T-14-1-3", "L-16-2-7", "F-14-2-3")) {
    job <- .trial_texts_start(s, r, FALSE, r)
    job$w$p$wait(300000L)
    got <- .trial_texts_finish(job)
    # (a time written into a text is the run's own)
    undated <- function(x) lapply(x, function(v) if (is.character(v)) {
      gsub("[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9:]{5,8}", "", v)
    } else v)
    expect_identical(undated(got), undated(.trial_made(s, r, FALSE, r)))
    expect_false(dir.exists(job$tmp))
  }
})

test_that("a second press, or another study opened, ends the texts being made; a switch of report does not", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    a <- tb_making(session, "T-14-1-3", 1)
    expect_match(tb_text(output$trial_line), "Making the RTF", fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(trial_run = 2)))
    expect_true(tb_gone(a))
    b <- tb_making(session, "T-14-1-3", 2)
    # (left while they are made: the run is started all the same)
    session$setInputs(target = "T-14-1-1")
    session$elapse(200)
    session$setInputs(target = "T-14-1-3")
    x <- suppressWarnings(suppressMessages(tb_wait(session, s, "T-14-1-3", c(NA_character_, NA_character_))))
    expect_identical(x$state, "done")
    expect_false(dir.exists(b$tmp))

    c1 <- tb_making(session, "T-14-1-3", 3)
    rv$study$path <- paste0(rv$study$path, "-other")
    session$flushReact()
    expect_true(tb_gone(c1))
    expect_length(shiny::isolate(session$userData$making()), 0L)
  })
})

test_that("closing the session ends the texts being made: no process, no folder", {
  id <- sample_for_add()
  tb_clean(id)
  job <- NULL
  shiny::testServer(server_for(id), {
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    job <<- tb_making(session, "T-14-1-3", 1)
    session$close()
  })
  expect_true(tb_gone(job))
})

test_that("texts that cannot be made are said on the trial's line", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  shiny::testServer(server_for(id), {
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    job <- tb_making(session, "T-14-1-3", 1)
    # (the R that makes them stops with nothing written)
    job$w$p$kill()
    x <- suppressWarnings(suppressMessages(tb_wait(session, s, "T-14-1-3", c(NA_character_, NA_character_))))
    expect_identical(x$state, "error")
    expect_match(x$message, "The program texts could not be made.", fixed = TRUE)
    expect_match(tb_text(output$trial_line), "The RTF could not be made", fixed = TRUE)
    expect_false(dir.exists(job$tmp))
  })
})

test_that("the study's files changed while the texts were made: no RTF from a mix", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  stamp <- .trial_stamp(s, "T-14-1-3")
  cat("\n", file = file.path(s$path, "study.yml"), append = TRUE)
  x <- .trial_start(s, "T-14-1-3", stamp = stamp)
  expect_identical(x$state, "error")
  expect_match(x$message, "The study's files changed", fixed = TRUE)
})

# ---- the ARD made behind the press (8-7-7-1) ---------------------------------

# a press, up to the run it starts: the report's job, not waited for
tb_started <- function(session, report, n) {
  suppressWarnings(suppressMessages(session$setInputs(trial_run = n)))
  t0 <- Sys.time()
  repeat {
    later::run_now(0.1)
    suppressWarnings(suppressMessages(session$flushReact()))
    job <- shiny::isolate(session$userData$making())[[report]]
    if (!is.null(job)) return(job$job)
    if (difftime(Sys.time(), t0, units = "secs") > 30) stop("no run was started")
  }
}
# till the runs are over and what follows them is done
tb_over <- function(session) {
  t0 <- Sys.time()
  while (length(shiny::isolate(session$userData$making()))) {
    Sys.sleep(0.1)
    suppressWarnings(suppressMessages(session$elapse(200)))
    if (difftime(Sys.time(), t0, units = "secs") > 300) stop("the run did not end")
  }
  suppressWarnings(suppressMessages(session$flushReact()))
}
# the report's ARD to be made again: nothing kept of it
tb_forget_ard <- function(s, id) unlink(.meta_file(s, id))

test_that("the press does not wait for the ARD; another report is chosen meanwhile and not worked out", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  tb_forget_ard(s, "T-14-1-3")
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    job <- tb_started(session, "T-14-1-3", 1)
    expect_true(job$w$p$is_alive())
    expect_null(ard_info(s, "T-14-1-3"))
    expect_match(tb_text(output$trial_line), "Making the preview", fixed = TRUE)
    session$setInputs(target = "T-14-1-1")
    session$elapse(500)
    ver <- shiny::isolate(rv$ard_ver)
    tb_over(session)
    expect_false(is.null(ard_info(s, "T-14-1-3")))
    # nothing on the other report's screen is read again for this one's ARD
    expect_identical(shiny::isolate(rv$ard_ver), ver)
    expect_false(dir.exists(job$tmp))
    session$setInputs(target = "T-14-1-3")
    session$elapse(500)
    expect_identical(shiny::isolate(rv$ard_ver), ver + 1L)
    x <- tb_wait(session, s, "T-14-1-3", c(NA_character_, NA_character_))
    expect_identical(x$state, "done")
  })
})

test_that("one press works out this report only, each thing once, and draws no card again", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  tb_forget_ard(s, "T-14-1-3")
  asked <- new.env()
  asked$ids <- list()
  asked$texts <- 0L
  asked$writes <- 0L
  test <- environment()
  note <- function(fn, id) asked$ids[[fn]] <- c(asked$ids[[fn]], if (is.null(id)) "(every report)" else id)
  shiny::testServer(server_for(id), {
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    session$elapse(1000)
    print0 <- .ard_print
    state0 <- ard_preview_state
    status0 <- .ard_status
    fetch0 <- .fetch_ard_start
    texts0 <- .trial_texts_start
    start0 <- .trial_start
    card <- as.character(output$tpl_card$html)
    testthat::local_mocked_bindings(
      .trial_texts_start = function(...) {
        asked$texts <- asked$texts + 1L
        texts0(...)
      },
      .trial_start = function(...) {
        asked$writes <- asked$writes + 1L
        start0(...)
      },
      .ard_print = function(study, output_id, ...) {
        note("print", output_id)
        print0(study, output_id, ...)
      },
      ard_preview_state = function(study, output_id, ...) {
        note("state", output_id)
        state0(study, output_id, ...)
      },
      .ard_status = function(study, ..., only = NULL) {
        note("status", only)
        status0(study, ..., only = only)
      },
      .fetch_ard_start = function(study, output_id, ...) {
        note("run", output_id)
        fetch0(study, output_id, ...)
      }, .env = test)
    x <- tb_press(session, s, "T-14-1-3", 1)
    expect_identical(x$state, "done")
    # one ARD made, the programs' texts once, one write of the run's files
    expect_identical(asked$ids$run, "T-14-1-3")
    expect_identical(asked$texts, 1L)
    expect_identical(asked$writes, 1L)
    expect_identical(as.character(output$tpl_card$html), card)
    expect_identical(unique(unlist(asked$ids, use.names = FALSE)), "T-14-1-3")
  })
})

test_that("a new table without an ARD: the first press makes the RTF from the cards it shows", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  o <- .spec_output(s$planner, "T-14-1-3")
  o["content"] <- list(list())
  s$planner <- .spec_set_report(s$planner, "T-14-1-3", o)
  # (a report that stops, saved as it is)
  s <- suppressWarnings(suppressMessages(save_study(s)))
  tb_forget_ard(s, "T-14-1-3")
  shiny::testServer(server_for(id), {
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content", table_nav = "builder")
    expect_length(.spec_output(session$userData$rv$p, "T-14-1-3")$content, 0L)
    x <- tb_press(session, s, "T-14-1-3", 1)
    expect_identical(x$state, "done")
    expect_true("table_plan" %in% .content_fns(.spec_output(session$userData$rv$p, "T-14-1-3")$content))
    expect_no_match(tb_text(output$trial_line), "Changed since", fixed = TRUE)
  })
})

test_that("a second press, another study and the session's end stop the run: no process, no folder", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  tb_forget_ard(s, "T-14-1-3")
  gone <- function(job) {
    job$w$p$wait(10000)
    expect_false(job$w$p$is_alive())
    expect_false(dir.exists(job$tmp))
    expect_false(file.exists(job$w$out))
  }
  last <- NULL
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    first <- tb_started(session, "T-14-1-3", 1)
    second <- tb_started(session, "T-14-1-3", 2)
    expect_false(identical(first$tmp, second$tmp))
    gone(first)
    expect_true(second$w$p$is_alive())
    # (a save that gives the study anew, the same one: it goes on)
    st <- rv$study
    st$saved_again <- TRUE
    rv$study <- st
    suppressWarnings(suppressMessages(session$flushReact()))
    expect_identical(names(shiny::isolate(session$userData$making())), "T-14-1-3")
    expect_true(dir.exists(second$tmp))
    st$path <- paste0(st$path, "-other")
    rv$study <- st
    suppressWarnings(suppressMessages(session$flushReact()))
    gone(second)
    expect_length(shiny::isolate(session$userData$making()), 0L)
    st$path <- s$path
    rv$study <- st
    suppressWarnings(suppressMessages(session$flushReact()))
    session$setInputs(target = "T-14-1-3")
    last <<- tb_started(session, "T-14-1-3", 3)
    session$close()
  })
  gone(last)
})

test_that("a definition changed while the preview is made: the RTF is of the press, and said as old", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  tb_forget_ard(s, "T-14-1-3")
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    tb_started(session, "T-14-1-3", 1)
    tb_change_by(rv, "T-14-1-3")
    x <- suppressWarnings(suppressMessages(tb_wait(session, s, "T-14-1-3", c(NA_character_, NA_character_))))
    expect_identical(x$state, "done")
    session$elapse(700)
    expect_match(tb_text(output$trial_line), "RTF made.*Changed since")
  })
})

# ---- while a preview is made (8-7-7-1) ---------------------------------------

test_that("a table's ARD being made: said in the preview's place, the page not blocked, a second report opens", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  tb_forget_ard(s, "T-14-1-3")
  shiny::testServer(server_for(id), {
    pane <- function() paste(as.character(output$builder_preview$html), collapse = "")
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    session$elapse(500)
    expect_false(grepl("Making the preview", pane(), fixed = TRUE))
    local({
      testthat::local_mocked_bindings(withProgress = function(...) stop("the page is blocked"),
                                      .package = "shiny", .env = environment())
      job <- tb_started(session, "T-14-1-3", 1)
      session$elapse(200)
      expect_match(pane(), "rp-making.*Making the preview")
      # a second report: its own pane, which says nothing of this one's
      session$setInputs(target = "T-14-1-1")
      session$elapse(500)
      expect_false(grepl("Making the preview", pane(), fixed = TRUE))
      session$setInputs(target = "T-14-1-3")
      session$elapse(200)
      if (job$w$p$is_alive()) expect_match(pane(), "Making the preview", fixed = TRUE)
      tb_over(session)
      session$elapse(700)
      expect_false(grepl("Making the preview", pane(), fixed = TRUE))
      expect_false(dir.exists(job$tmp))
    })
  })
})

test_that("a preview that fails for a report left meanwhile names it, and says why when it is opened again; a discard ends one", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  tb_forget_ard(s, "T-14-1-3")
  said <- character()
  # (for the whole test: in testServer() it would not be put back)
  testthat::local_mocked_bindings(showNotification = function(ui, ...) said <<- c(said, as.character(ui)),
                                  .package = "shiny")
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    job <- tb_started(session, "T-14-1-3", 1)
    job$w$p$kill()
    session$setInputs(target = "T-14-1-1")
    tb_over(session)
    session$elapse(700)
    bad <- grep("ARD could not be made", said, value = TRUE)
    expect_length(bad, 1L)
    expect_match(bad, "T-14-1-3: ", fixed = TRUE)
    expect_no_match(output$ard_run_info$html, "alert-danger", fixed = TRUE)
    session$setInputs(target = "T-14-1-3")
    session$elapse(500)
    expect_match(output$ard_run_info$html, "alert-danger", fixed = TRUE)
    # the changes discarded while the next is made: it ends, nothing of it comes back
    again <- tb_started(session, "T-14-1-3", 2)
    rv$discard_ver <- (rv$discard_ver %||% 0L) + 1L
    suppressWarnings(suppressMessages(session$flushReact()))
    expect_true(tb_gone(again))
    expect_length(shiny::isolate(session$userData$making()), 0L)
    expect_match(output$ard_run_info$html, "Trial run shows the ARD", fixed = TRUE)
  })
})
