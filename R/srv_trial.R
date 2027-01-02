# app_server(): the report builder's one button, "Trial run" (4-1-7).  Run in
# app_server()'s environment (.srv_part()); what it makes is copied back
# there for the parts after it (.srv_keep()).
#
# A press makes the preview first (the report's own kind's, as the panes show
# it), then, once that is on the page, starts the report's program in the
# background on the same ARD (R/trial_run.R).  The line beside the button
# says where that stands, and offers the RTF.  A preview the app makes by
# itself makes no RTF: only the button does.

# the button's (i)
.trial_tip <- paste("Makes the preview, then the RTF with the report's own program, from the",
                    "screen as it is (nothing need be saved). The files go to the study's trial/",
                    "folder; the study's definition and programs are not changed.")

# The line beside the button: `st` a report's .trial_state() (NULL: no
# report), `busy` what the button is doing for it ("preview", "rtf",
# "failed", "stopped" (an error of the app's own) or NULL), `changed` whether the RTF was made from another
# definition, `local` whether the app runs on the person's own computer,
# `previewed` a preview of the report is there
.trial_line_ui <- function(st, busy, changed, local, t, previewed = FALSE) {
  spin <- function(words) shiny::span(
    class = "rp-trial-busy text-primary",
    shiny::span(class = "spinner-border spinner-border-sm me-1", role = "status"), words)
  if (identical(busy, "preview")) return(spin(t("Making the preview")))
  if (is.null(st)) return(NULL)
  failed <- identical(busy, "failed")
  stopped <- identical(busy, "stopped")
  running <- identical(busy, "rtf") || st$state %in% c("waiting", "running")
  rtf <- !is.na(st$rtf)
  shiny::tagList(
    if (running) spin(if (identical(st$state, "waiting")) t("Waiting for its turn") else t("Making the RTF")),
    if (!running && !failed && isTRUE(previewed) && identical(st$state, "none"))
      shiny::span(class = "text-muted rp-trial-none", t("Preview only, no RTF yet")),
    if (rtf) shiny::span(
      class = "d-inline-flex flex-wrap align-items-center gap-2 rp-trial-rtf",
      if (isTRUE(local)) .btn("trial_open", t("Open RTF"), class = "btn-sm btn-outline-primary py-0"),
      shiny::downloadButton("trial_download", t("Download"), class = "btn-sm btn-outline-primary py-0"),
      shiny::span(class = "text-muted", sprintf(t("RTF made %s"), substr(st$made, 1L, 16L))),
      if (isTRUE(changed)) shiny::span(class = "badge text-bg-warning rp-trial-changed", t("Changed since"))),
    # (the preview's own error is in its pane, said there)
    if (!running && failed) shiny::span(class = "text-danger rp-trial-skipped", t("RTF not made")),
    if (!running && stopped) shiny::span(class = "text-danger rp-trial-stopped",
                                         t("The trial run stopped on an error in the app.")),
    if (!running && !failed && identical(st$state, "error")) shiny::div(
      class = "alert alert-danger py-1 px-2 mb-0 w-100 rp-trial-error",
      shiny::strong(t("The RTF could not be made:")), " ",
      # (the builder's step the program stopped in, when its mark says so)
      if (isTRUE(st$step %in% names(.step_labels))) paste0(.step_labels[[st$step]], ": "),
      t(st$message),
      if (isTRUE(!is.na(st$log) && nzchar(st$log))) shiny::actionLink("trial_log", t("Log"), class = "alert-link ms-2")))
}

# `then(x)`, `wait` seconds after the page `session` is drawing is sent.  `x`
# is worked out here, at the press: the timer runs outside any reactive
# context, and a study first read there stops the app.
.trial_later <- function(x, wait, then, session) {
  force(x)
  force(wait)
  session$onFlushed(function() later::later(function() then(x), wait), once = TRUE)
}

.srv_trial <- function() {
  # what the button is doing, a report each: c(id = "preview" | "rtf" | "failed")
  trial_job <- shiny::reactiveVal(list())
  set_job <- function(id, step) {
    x <- shiny::isolate(trial_job())
    x[[id]] <- step
    trial_job(x)
  }
  # the steps to take next, each with what it needs (the preview's ARD)
  trial_next <- shiny::reactiveVal(list())
  trial_ver <- shiny::reactiveVal(0L)
  trial_presses <- list()
  # a step taken once what the one before drew is on the page
  trial_after <- function(x, wait) {
    .trial_later(x, wait, function(x) {
      if (!session$isClosed()) trial_guard(x$id, trial_next(c(shiny::isolate(trial_next()), list(x))))
    }, session)
  }
  # what a callback or a poll does: an error of the app's own there ends
  # neither the app nor the session.  It goes to the app's console, the
  # report's line says the run stopped, and the button can be pressed again
  trial_guard <- function(id, expr) {
    tryCatch(expr, error = function(e) {
      message("Trial run: ", conditionMessage(e))
      if (!is.null(id)) set_job(id, "stopped")
      NULL
    })
  }

  # The preview of the report, as its kind's panes show it: list(ok), and for
  # one that reads an ARD the ARD it was made from (`ard`, of report `ard_id`);
  # or, for a table whose ARD is being made behind, list(job, shown): `shown()`
  # gives that list once the job is over.  (A figure and a listing are drawn
  # here: an R started for them brings the picture 4 s later)
  trial_preview <- function(id) {
    kind <- report_kind()
    if (identical(kind, "figure")) {
      # (a figure of its own code is drawn by Run the code, in its step)
      if (is.null(.tpl_of(rv$p, id))) return(list(ok = TRUE))
      tpl_fig_draw()
      r <- tpl_fig()
      if (is.null(r) || !is.null(r$error)) return(list(ok = FALSE))
      src <- .fig_ard_source(rv$p, id)
      if (!src$kind %in% c("own", "table")) return(list(ok = TRUE))
      return(list(ok = TRUE, ard = tpl_fig_made()$ard, ard_id = src$id))
    }
    if (identical(kind, "listing")) {
      lf_show_preview(id)
      return(list(ok = is.null(lf_pv()$error)))
    }
    r <- do_preview(id)
    if (!is.list(r)) return(trial_table(id, isTRUE(r)))
    list(job = r$job, shown = function() trial_table(id, preview_ended(r)))
  }
  # do_preview()'s job is over: the rest of it, TRUE when the ARD is there
  preview_ended <- function(r) {
    err <- NULL
    m <- tryCatch(.fetch_ard_finish(r$job), error = function(e) {
      err <<- e
      NULL
    })
    isTRUE(r$done(m, err))
  }
  # a table's preview the app makes by itself (a new template report, Add N,
  # Convert): behind, as a press's, and no RTF.  Its job has a name of its own
  # beside a press's, so it takes nothing from a press that is going
  preview_by_itself <- function(id) {
    r <- do_preview(id)
    if (!is.list(r)) return(invisible())
    name <- paste0("+", id)
    trial_drop(name)
    now <- shiny::isolate(making())
    now[[name]] <- list(id = id, auto = TRUE, job = r$job, shown = function() preview_ended(r))
    making(now)
  }
  # ... a table's, once do_preview() is through
  trial_table <- function(id, ok) {
    if (!ok) return(list(ok = FALSE))
    # (the rows the preview keeps with their ids, the run's own ARD; a report
    # whose data are its own code, or an ARD taken in: its program makes them)
    ard <- if (.report_uses_ard(rv$p, id) && .ard_from_definition(rv$p, id)) {
      ard_raw(current_study(), id, rows = TRUE)
    }
    list(ok = TRUE, ard = ard, ard_id = id)
  }

  shiny::observeEvent(input$trial_run, {
    # (its files not read, 8-4-8-1: nothing is run or written; what is wrong
    # in them is shown, as for the official run)
    if (identical(rv$study$spec$status, "invalid")) return(spec_modal())
    # (an edit made just before the press is in it too)
    .waiting_take(session)
    id <- current()
    if (is.null(id)) return(notify(t("Choose a report"), "warning"))
    if (isTRUE(guarded(.report_empty(rv$p, id)))) return(notify(t("Choose a template first."), "warning"))
    n <- (trial_presses[[id]] %||% 0L) + 1L
    trial_presses[[id]] <<- n
    trial_drop(c(id, paste0("+", id)))
    set_job(id, "preview")
    # (the data step's datasets are made again too)
    rv$press_ver <- rv$press_ver + 1L
    # (the study as it is at this press: the RTF is made from it, whatever is
    # edited while it is put together)
    trial_after(list(id = id, step = "preview", n = n, path = rv$study$path,
                     study = current_study()), 0.05)
  })
  # (a definition that cannot be printed has no stamp: the run's start reads
  # it again and says the error on the trial's line)
  # safe: the error is said by the run's start
  stamp_of <- function(x) tryCatch(.trial_stamp(x$study, x$id), error = function(e) NULL)
  trial_step <- function(x) {
    # (a later press of the report takes the earlier one's place)
    if (x$n != trial_presses[[x$id]]) return()
    # (another study opened meanwhile: the preview's ARD is not its)
    if (!identical(x$path, rv$study$path)) return(set_job(x$id, NULL))
    if (identical(x$step, "preview")) {
      if (!identical(x$id, current())) return(set_job(x$id, NULL))
      x$stamp <- stamp_of(x)
      pv <- tryCatch(trial_preview(x$id), error = function(e) {
        notify(.error_text(e, t), "error")
        list(ok = FALSE)
      })
      if (!is.null(pv$job)) {
        now <- shiny::isolate(making())
        now[[x$id]] <- c(x, pv)
        return(making(now))
      }
      return(trial_shown(x, pv))
    }
    # (a table's pane says its own error: no RTF from a preview with one)
    if (identical(x$id, current()) && identical(report_kind(), "table") && !is.null(preview()$error)) {
      return(set_job(x$id, "failed"))
    }
    # (a new table's first cards are drawn from the ARD this press made: the run
    # has them too, as the screen and the preview have)
    if (!is.null(held$p) && identical(x$study$planner, held$before)) {
      # safe: the run's own copy gets the whole planner the screen shows; no row is written
      x$study$planner <- held$p
      x$stamp <- stamp_of(x)
    }
    # (the programs' texts take seconds: made behind, the run started when
    # they are there)
    # safe: x$ard is the ARD the preview made, only asked whether it is there
    x$job <- .trial_texts_start(x$study, x$id, !is.null(x$ard), x$ard_id %||% x$id)
    now <- shiny::isolate(making())
    now[[x$id]] <- x
    making(now)
  }
  # the preview is there (or failed): the RTF next
  trial_shown <- function(x, pv) {
    if (!isTRUE(pv$ok)) return(set_job(x$id, "failed"))
    set_job(x$id, "rtf")
    # (after the preview is drawn: a table's waits 0.1 s for typing to stop)
    trial_after(c(x[intersect(c("id", "n", "path", "study", "stamp"), names(x))],
                  list(step = "rtf", ard = pv$ard, ard_id = pv$ard_id)), 0.4)
  }
  trial_texts_there <- function(x) {
    # (the run cannot be put together at all: the job's folder goes too)
    on.exit(.fetch_ard_drop(x$job), add = TRUE)
    # safe: x$ard is the ARD the preview made, not a planner's ard table
    .trial_start(x$study, x$id, x$ard, x$ard_id %||% x$id,
                 made = function() .trial_texts_finish(x$job), stamp = x$stamp)
    # (the run's state before the job goes: the line is never drawn with
    # neither, which would say "no RTF yet" of a press still going)
    if (identical(x$id, current())) trial_state(c(.trial_state(x$study, x$id), list(id = x$id)))
    set_job(x$id, NULL)
    trial_ver(trial_ver() + 1L)
  }
  # what is being made behind, one job a report: its ARD (with its `shown`),
  # then the programs' texts; and the app's own previews.  A later press of the
  # report, another study opened, the changes discarded and the session's end
  # stop it; a save or a switch of report does not
  making <- shiny::reactiveVal(list())
  # (a test waits for them)
  session$userData$making <- making
  # is a preview of the report on the screen being made?  (its pane says so;
  # told only when that changes, so no pane is drawn again for another's)
  being_made <- .changed_only(shiny::reactive({
    id <- current()
    !is.null(id) && (!is.null(making()[[id]]$shown) || !is.null(making()[[paste0("+", id)]]))
  }))
  trial_drop <- function(ids) {
    now <- shiny::isolate(making())
    ids <- intersect(ids, names(now))
    if (!length(ids)) return(invisible())
    for (id in ids) .fetch_ard_drop(now[[id]]$job)
    making(now[setdiff(names(now), ids)])
  }
  # (not at a save, which gives `rv$study` anew: what is made goes on)
  shiny::observeEvent(list(study_open(), rv$discard_ver), {
    trial_drop(names(shiny::isolate(making())))
    trial_job(list())
  }, ignoreInit = TRUE)
  session$onSessionEnded(function() {
    for (x in shiny::isolate(making())) .fetch_ard_drop(x$job, ahead = FALSE)
  })
  # (looked at until they end; the screen is free meanwhile, 8-7-7-1)
  shiny::observe({
    now <- making()
    if (!length(now)) return()
    over <- names(now)[!vapply(now, function(x) .fetch_ard_going(x$job), NA)]
    if (!length(over)) return(shiny::invalidateLater(200))
    making(now[setdiff(names(now), over)])
    shiny::isolate(for (x in now[over]) {
      trial_guard(x$id, if (is.null(x$shown)) {
        trial_texts_there(x)
      } else if (isTRUE(x$auto)) x$shown() else trial_shown(x, x$shown()))
    })
  })
  shiny::observeEvent(trial_next(), {
    queue <- trial_next()
    if (!length(queue)) return()
    trial_next(list())
    for (x in queue) trial_guard(x$id, trial_step(x))
  })

  # where the report's trial stands (looked at again while it runs)
  trial_state <- shiny::reactiveVal(NULL)
  shiny::observe({
    trial_ver()
    id <- current()
    trial_guard(id, trial_poll(id))
  })
  trial_poll <- function(id) {
    # (a run still waiting for its place is started from here, whatever
    # report is on the screen, and looked for again)
    if (.trial_waiting()) .trial_pump()
    waiting <- .trial_waiting()
    if (waiting) shiny::invalidateLater(700)
    if (is.null(id) || !has_study()) return(trial_state(NULL))
    st <- .trial_state(shiny::isolate(current_study()), id)
    if (!waiting && st$state %in% c("waiting", "running")) shiny::invalidateLater(700)
    trial_state(c(st, list(id = id)))
  }
  # (the study opened: its data as they are now)
  shiny::observeEvent(rv$study$path, .trial_look(current_study()))
  # was the RTF made from what is on the screen? (not known: said as changed)
  trial_edited <- shiny::debounce(shiny::reactive(list(rv$p, rv$meta)), 300)
  trial_changed <- shiny::reactive({
    st <- trial_state()
    trial_edited()
    if (is.null(st) || is.na(st$rtf)) return(FALSE)
    !isFALSE(.trial_changed(shiny::isolate(current_study()), st$id))
  })

  # is a preview of the report there?  (a table's: its ARD as the panes have
  # it; a figure's and a listing's: the one drawn)
  trial_previewed <- function(id) {
    switch(report_kind(),
           table = identical(preview_state(id), "current"),
           figure = identical(tpl_fig()$id, id) && !is.null(tpl_fig()$png),
           listing = identical(lf_pv()$id, id) && !is.null(lf_pv()$pages),
           FALSE)
  }
  # (held while a required value of the template is empty: the panes say which)
  trial_held <- .changed_only(shiny::reactive({
    id <- current()
    # (asked in an observer, where an error would end the app)
    # safe: the panes say what is wrong, and the run checks the values again
    if (!is.null(id)) list(id = id, missing = tryCatch(length(tpl_missing_items(id)) > 0L, error = function(e) FALSE))
  }))
  output$trial_btn <- shiny::renderUI({
    b <- trial_held()
    shiny::req(b)
    btn <- .btn("trial_run", t("Trial run"), class = "btn-sm btn-primary")
    if (b$missing) htmltools::tagAppendAttributes(btn, disabled = NA) else btn
  })
  output$trial_line <- shiny::renderUI({
    id <- current()
    if (is.null(id)) return(NULL)
    step <- trial_job()[[id]]
    st <- trial_state()
    if (!identical(st$id, id)) st <- NULL
    .trial_line_ui(st, step, trial_changed(), app_local(), t, previewed = trial_previewed(id))
  })
  shiny::observeEvent(input$trial_open, {
    f <- trial_state()$rtf
    if (!isTRUE(app_local()) || is.null(f) || is.na(f)) return()
    why <- if (!file.exists(f)) t("The file is no longer there.") else
      .ai_open_file(normalizePath(f), getOption("tflplanner.open_folder", .external_browser))
    if (!is.null(why)) notify(sprintf(t("The RTF could not be opened (%s): it is %s"), why, f), "warning")
  })
  shiny::observeEvent(input$trial_log, {
    f <- trial_state()$log
    if (is.null(f) || is.na(f)) return()
    if (!file.exists(f)) return(notify(t("The file is no longer there."), "warning"))
    shiny::showModal(shiny::modalDialog(
      title = t("Log"), size = "xl", easyClose = TRUE, footer = shiny::modalButton(t("Close")),
      shiny::tags$pre(class = "small mb-0 rp-trial-log", style = "white-space: pre-wrap;",
                      paste(readLines(f, warn = FALSE), collapse = "\n"))))
  })
  output$trial_download <- shiny::downloadHandler(
    filename = function() basename(trial_state()$rtf),
    content = function(file) {
      if (!file.copy(trial_state()$rtf, file, overwrite = TRUE)) stop("The RTF could not be copied.", call. = FALSE)
    })
  .srv_keep(environment())
}
