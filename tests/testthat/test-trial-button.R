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
    if (x$state %in% c("done", "error") && !identical(c(x$rtf, x$since), before)) return(x)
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
    p$ard$populations$where[1L] <- "AGE > 1"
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

test_that("an unsaved change of the study's header text is in the RTF; the study's files are as they were", {
  id <- sample_for_add()
  tb_clean(id)
  s <- open_study(id)
  before <- tb_md5(s$path)
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(target = "T-14-1-3", nav = "make", step = "content", content_nav = "content")
    sp <- .spec_now(rv$p)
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
    p$ard$populations$where[1L] <- "NOSUCHVARIABLE == 1"
    rv$p <- p
    rv$ver <- rv$ver + 1L
    suppressWarnings(suppressMessages(session$setInputs(trial_run = 3)))
    for (i in 1:20) {
      suppressWarnings(suppressMessages(later::run_now(0.2)))
      suppressWarnings(session$flushReact())
    }
    expect_identical(.trial_state(s, "T-14-1-3")$state, "none")
    expect_match(tb_text(output$trial_line), "RTF not made", fixed = TRUE)
  })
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
      px <<- .trial_reg[[.trial_key()]]$px
      if (!is.null(px)) break
    }
    expect_true(px$is_alive())
    session$close()
  })
  expect_false(px$is_alive())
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
})
