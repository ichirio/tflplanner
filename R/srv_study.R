# app_server(): study -- moved from R/app.R as it was.  Run in
# app_server()'s environment (.srv_part()); what it makes is copied back
# there for the parts after it (.srv_keep()).
# How long an information or warning toast stays (seconds): a long text read
# and a path copied. Only a toast the user must act on stays until closed.
.note_secs <- 10

# The ids of the toasts about the open study: taken away when the study
# changes, so a toast does not cover the next study's steps
.study_note_ids <- c("study_note_data_yml", "study_note_deparsed", "study_note_levels",
                     "study_note_headings", "tpl_args_missing")
.drop_study_notes <- function() {
  for (i in .study_note_ids) shiny::removeNotification(i)
  invisible(NULL)
}

.srv_study <- function() {
  lang <- tflplanner_language()
  t <- function(x) tr(x, lang)
  # `want`: the report to select once the sidebar knows it
  # (`p` and `study`: also set without drawing, R/app_values.R)
  rv <- .app_values(
    study = NULL, p = NULL, saved = NULL, meta = NULL, saved_meta = NULL,
    ver = 0L, want = NULL, job = NULL, job_what = NULL, status_ver = 0L,
    studies_ver = 0L, ard_ver = 0L, press_ver = 0L, save_ver = 0L, spec = NULL,
    spec_merge = NULL, adopting = FALSE, draft_waits = FALSE)
  bump <- function() rv$ver <- rv$ver + 1L
  # an ARD method's name and note as the user reads them: the translation
  # kept by the app under "method:<name>" / "method-note:<name>", else
  # tflspec's English (tflspec's catalog stays the English original)
  method_label <- function(method, label) {
    k <- paste0("method:", method)
    v <- t(k)
    fallback <- ifelse(!is.na(label) & nzchar(label), label, method)
    ifelse(v == k, fallback, v)
  }
  method_note <- function(method, note) {
    k <- paste0("method-note:", method)
    v <- t(k)
    ifelse(v == k, note, v)
  }
  # An error stays until it is closed (a message gone before it could be
  # read or copied is no help); the others go after 6 s.
  # `note_id`, `duration`: an error note that replaces its earlier one and is
  # taken away by its own id, and one that goes by itself (default: it stays
  # until closed)
  notify <- function(msg, type = "message", note_id = NULL, duration = NULL) {
    if (identical(type, "error")) {
      shiny::showNotification(.error_note_ui(msg, t), type = type, id = note_id,
                              duration = duration, closeButton = TRUE)
    } else {
      # (`duration = Inf`: until it is closed)
      shiny::showNotification(msg, type = type, duration = if (identical(duration, Inf)) NULL else 6)
    }
  }
  # A dialog's deciding button stays pressable: with a required field empty
  # it says which (by label), marks them and returns FALSE (the caller then
  # does nothing and the dialog stays open); TRUE when all are filled.
  # `fields`: input id = label.  `extra`: ids of other fields to clear.
  dlg_require <- function(fields, extra = character()) {
    miss <- .dlg_missing(fields, input)
    # (the message in the dialog, above its buttons, #1203 G8)
    .dlg_say(session, names(miss), c(names(fields), extra),
             if (length(miss)) .dlg_message(unname(miss), t))
    length(miss) == 0L
  }
  guarded <- function(expr, note_id = NULL, duration = NULL) {
    # the detail (the calls) goes to the console / log; the screen gets
    # the message only
    tryCatch(
      withCallingHandlers(expr, error = function(e) {
        calls <- vapply(utils::tail(sys.calls(), 12L), function(cl)
          paste(utils::head(deparse(cl, width.cutoff = 80L), 1L), collapse = ""), "")
        message("tflplanner: ", conditionMessage(e), "\n  ",
                paste(calls, collapse = "\n  "))
      }, tflplanner_aside = function(m) notify(.error_text(m, t), "warning", duration = Inf)),
      error = function(e) {
        # a problem's full output (a program that failed) is for the log
        if (inherits(e, "tflplanner_problem") && length(e$detail)) {
          message("tflplanner: the output of what failed:\n",
                  paste(e$detail, collapse = "\n"))
        }
        notify(.error_text(e, t), "error", note_id %||% .error_note_id(e), duration)
        NULL
      })
  }

  # Every grid's edits come back through read_grid().  A grid whose change
  # cannot be read (rhandsontable could not rebuild the data frame) must not
  # stop the session: the change is dropped, said so, and every grid is
  # drawn again from what the study holds.
  grids_drawn <- shiny::reactiveVal(0L)
  read_grid <- function(h) {
    h$data <- .grid_rows_full(h$data, length(unlist(h$params$rColHeaders)))
    d <- tryCatch(rhandsontable::hot_to_r(h), error = function(e) NULL)
    if (is.null(d)) {
      notify(t("This change could not be taken in; the grid shows the definition as it was."),
             "warning")
      grids_drawn(grids_drawn() + 1L)
    }
    d
  }
  # A grid's edit written: refused, the grids show what the study holds at
  # once, never the value that was not taken
  grid_write <- function(expr) {
    v <- guarded(expr)
    if (is.null(v)) grids_drawn(grids_drawn() + 1L)
    v
  }
  # whether a study is open: what changes is the answer, not each copy of
  # the study a save makes (as a reactive(), a save made every output that
  # asks -- most of them -- be drawn again)
  has_study_v <- shiny::reactiveVal(FALSE)
  shiny::observe(has_study_v(!is.null(rv$study)), priority = 10000)
  # (the answer as of now: a handler that has just opened a study asks
  # before the observer above has run)
  has_study <- function() {
    has_study_v()
    !is.null(shiny::isolate(rv$study))
  }
  # Parts of the definition, each changing only when that part does: an
  # edit of a table's cell does not make the ARD's state, the report list
  # or the own functions be worked out again (each read the whole study
  # before, at every keystroke).  A reactiveVal set to what it holds
  # already tells no one.
  p_part <- function(get) {
    v <- shiny::reactiveVal(NULL)
    shiny::observe(v(get(rv$p)), priority = 10000)
    v
  }
  # what the ARD definitions (and their state) are made from
  p_ard <- p_part(function(p) list(p$ard, p$sheets$codelists, p$study, p$spec$study$codelists))
  # Is a step of Make a report on the screen?  (A session without the page's
  # tabs: all of them.)  What only that step shows waits for it
  step_open <- function(step) {
    if (is.null(input$nav)) return(TRUE)
    identical(input$nav, "make") && identical(input$step, step)
  }
  # the study open (its folder and id), not each copy of it a save makes
  study_open <- shiny::reactiveVal(NULL)
  shiny::observe(study_open(list(rv$study$path, rv$study$meta$study_id)),
                 priority = 10000)
  # What an output with fields a person edits is drawn for: .send_if_new()'s
  # `drawn_for`.  The page's copy may hold what the person typed; after
  # another report or study, the study read again, an undo or a discard it
  # is sent again though equal to the last one
  page_marker <- function() {
    list(current(), study_open(), rv$study, rv$discard_ver, input$series_undo,
         input$b_card_undo, input$open_discard, input$draft_discard)
  }
  # What a session keeps by report ID is the open study's: the same ID in
  # another study is another report, so all of it goes when the study changes
  # (made by the parts after this one, there by the time this runs)
  shiny::observeEvent(study_open(), {
    bform$cache <- list()
    bform$added_by <- bform$off_by <- bform$undo <- bform$just_added <- bform$id <- NULL
    bform$cv_edit <- list()
    bnew$ids <- character()
    for (e in list(pv_cache, norm_cache, rec_cache, last_pv)) {
      rm(list = ls(e, all.names = TRUE), envir = e)
    }
    ard_res(NULL)
    ard_preview_out(NULL)
    tpl_fig(NULL)
    tpl_fig_ard(NULL)
    tpl_fig_made(NULL)
    lf_pv(NULL)
    adata_close()
    renamed$was <- list()
    batch_list_reset()
  }, ignoreInit = TRUE, priority = 9000)
  # what the report list shows: the reports, their analyses, listings,
  # figures, titles and whether their content is code (not a table's cell)
  p_list <- p_part(function(p) list(
    p$outputs, p$ard, p$lf, p$fig_designs, p$spec$study,
    lapply(p$spec$outputs, function(o) list(o[names(o) != "content"], inherits(o$content, "tfl_r")))))
  # A new table's first drawing in the builder (#417): the description the
  # builder shows is put in the planner -- the preview's, the next edit's
  # -- but held: until something is changed it is no change (not saved, no
  # draft), and leaving the report puts the planner back as it was
  held <- shiny::reactiveValues(p = NULL, before = NULL)
  # The study's definition replaced by another state of it (a study opened, its
  # files read again, a draft taken back, what others saved merged in): the one
  # way, so that everything on the screen is made from the new one.  The
  # builder's cards hold their items' arguments: drawn again, or their next
  # edit would write the old ones back (rv$bver; none before the builder is).
  take_planner <- function(p) {
    held$p <- held$before <- NULL
    rv$p <- p
    rv$bver <- (rv$bver %||% 0L) + 1L
    bump()
  }
  unheld <- function(p) if (!is.null(held$p) && identical(p, held$p)) held$before else p
  dirty <- shiny::reactive({
    has_study() && .unsaved(list(planner = unheld(rv$p), meta = rv$meta),
                            list(planner = rv$saved, meta = rv$saved_meta))
  })
  # (for the buttons and the mark that say it: drawn again when the answer is
  # another one, not at every edit)
  unsaved_now <- .changed_only(dirty)
  # for shiny::testServer(), which sees only the session
  session$userData$rv <- rv
  session$userData$grids_drawn <- grids_drawn
  session$userData$dirty <- dirty
  session$userData$has_study <- has_study
  # unsaved changes: the page asks before it is left, and a draft keeps
  # them (written once the edits pause) until they are saved or discarded
  # (the answers typed in the AI tab's questions and not saved are asked
  # about too: they are in no draft)
  shiny::observe(session$sendCustomMessage("tflplanner-dirty", isTRUE(dirty()) || ai_unsaved() > 0L ||
                                             length(leaving_study()) > 0L))
  # What is typed on the screen, in no part of the study yet, and gone when its
  # form is left: a sentence each (none: nothing).  dirty() is not told of it:
  # only the questions asked before somebody leaves, and the save's notice, are
  leaving_loses <- shiny::reactive(as.character(tryCatch(typed_unfinished(), error = function(e) NULL)))
  session$userData$leaving_loses <- leaving_loses
  # ... and with the study: the code list rows, and the R of a dataset, typed and
  # not taken, which another report or form leaves as they are
  leaving_study <- shiny::reactive(c(leaving_loses(), scl_unfinished(), adp_unfinished()))
  leaving_words <- function(l = shiny::isolate(leaving_loses()), then = t("If you go on, what you typed there is gone.")) {
    if (length(l)) paste(c(l, then), collapse = if (identical(lang, "ja")) "" else " ")
  }
  # (beside a Save button: that the save does not take it along)
  leaving_note <- function(saves = TRUE) {
    if (length(shiny::isolate(leaving_loses()))) shiny::div(
      class = "alert alert-warning py-2 small mt-2 mb-0",
      if (saves) leaving_words(then = t("Even if you save, what you typed there is gone when you go on.")) else leaving_words())
  }
  # `go()` once it may go: at once with nothing unfinished, else asked
  leaving <- new.env(parent = emptyenv())
  leave_ask <- function(go, loses = leaving_loses) {
    l <- shiny::isolate(loses())
    if (!length(l)) return(go())
    leaving$go <- go
    leave_modal(words = leaving_words(l), .btn("leave_go", t("Open without saving"), class = "btn-outline-danger"))
  }
  leave_modal <- function(..., cancel = shiny::modalButton(t("Cancel")), words = leaving_words()) {
    shiny::showModal(shiny::modalDialog(
      title = sprintf(t("%s has changes that are not saved"), shiny::isolate(rv$study$meta$study_id)),
      words, footer = shiny::tagList(cancel, ...), easyClose = FALSE))
  }
  shiny::observeEvent(input$leave_go, {
    shiny::removeModal()
    go <- leaving$go
    leaving$go <- NULL
    typed_drop()
    if (is.function(go)) go()
  })
  # (where another study, language or import would take the screen: said, and
  # nothing done)
  leave_stop <- function(loses = leaving_loses) {
    l <- shiny::isolate(loses())
    if (!length(l)) return(FALSE)
    notify(leaving_words(l, then = t("Finish it or cancel it first.")), "warning")
    TRUE
  }
  # the answers to the AI's questions typed and not saved (0: none, no AI
  # tab); `ai_unsaved_stop()` says so where a study would take the place of
  # the open one
  ai_unsaved <- function() {
    n <- tryCatch(session$userData$ai$api_questions$unsaved(), error = function(e) 0L)
    if (length(n) == 1L && !is.na(n)) n else 0L
  }
  ai_unsaved_stop <- function() {
    n <- shiny::isolate(ai_unsaved())
    if (n) notify(sprintf(t("%d answers typed in the AI tab (step 3) are not saved. Save them or empty them first."), n), "warning")
    n > 0L
  }
  draft_due <- shiny::debounce(shiny::reactive(list(dirty(), rv$p, rv$meta)),
                               2000)
  shiny::observe({
    unsaved <- isTRUE(draft_due()[[1L]])
    shiny::isolate({
      # (while the dialog of a change made outside the app is up, the
      # draft waits: it is offered once that is decided)
      # (so while a draft's conflict with the files is asked about)
      if (!has_study() || !is.null(rv$draft) || !is.null(rv$spec_merge) || isTRUE(rv$adopting)) return()
      # (a draft of before waits for the files to read: it stays until it can
      # be asked about.  An edit made meanwhile is a draft of its own, the
      # one before put aside and named)
      if (isTRUE(rv$draft_waits)) {
        if (!unsaved) return()
        draft_aside()
      }
      # (a draft not written is said, never the session's end)
      tryCatch(if (unsaved) .write_draft(current_study()) else .drop_draft(rv$study$meta$study_id),
               error = function(e) message("tflplanner: the draft: ", conditionMessage(e)))
    })
  })

  # The catalog's paths that now point at the files that are there
  # (.datasets_as_delivered()'s `changed`), said: when a study is opened and
  # when data files come in
  say_delivered <- function(changed) {
    shiny::showNotification(sprintf(t("The data files differ from spec/data.yml: %s. The paths now point at the files that are there; save to write them to data.yml."),
                                    paste(sprintf("%s %s -> %s", changed$dataset, basename(changed$from),
                                                  basename(changed$to)), collapse = ", ")),
                            type = "warning", duration = .note_secs, id = "study_note_data_yml")
  }

  # -- the study ---------------------------------------------------------
  # The definition files were changed outside the app (spec/, study.yml):
  # the same screen as an import asks which parts to take in.  The files
  # as they are go to spec/.backup/ if any part is left out.  Nothing to
  # choose when the last save does not say what the files were: said why.
  adopt_modal <- function(s) {
    rv$adopting <- TRUE
    sp <- s$spec
    files <- if (NROW(sp$files)) shiny::p(class = "small text-muted mb-2", paste(sp$files$file, collapse = ", "))
    title <- t("The definition files were changed outside the app")
    if (is.null(sp$was)) {
      return(shiny::showModal(shiny::modalDialog(
        title = title, shiny::p(t(sp$no_was)), files, size = "l", easyClose = FALSE,
        footer = .btn("adopt_ok", t("Close"), class = "btn-primary"))))
    }
    choices <- .adopt_choices(s)
    shiny::showModal(shiny::modalDialog(
      title = title,
      shiny::p(class = "small mb-1",
               t("spec/ or study.yml is not as the app saved it. Choose the parts to take in; the rest stay as the study was.")),
      files,
      if (any(.is_series_file(sp$files$file))) shiny::p(class = "small", t(.copy_read_msg)),
      shiny::checkboxGroupInput("adopt_parts", t("Parts that differ (take in the ones checked): the study's \u2192 the files'"),
                                choices, selected = unname(choices), width = "100%"),
      shiny::p(class = "small text-muted",
               t("The files as they are now are kept in spec/.backup/<date>-<time>/ if a part is left out. To change the definition, export it, edit the copy and import it back (Import definition files).")),
      size = "l", easyClose = FALSE,
      footer = shiny::tagList(
        .btn("adopt_leave", t("Leave the study as it was"), class = "btn-outline-secondary"),
        .btn("adopt_ok", t("Take in the parts checked"), class = "btn-primary"))))
  }
  adopt_done <- function(take) {
    s <- rv$study
    rv$adopting <- FALSE
    shiny::removeModal()
    out <- guarded(try_study(.apply_adoption(s, take)))
    if (is.null(out)) return(offer_draft(rv$study))
    say_save_notes(s$path)
    if (!identical(out, s)) {
      rv$study <- out
      rv$saved <- out$planner
      rv$meta <- rv$saved_meta <- out$meta[.study_fields()]
      rv$spec <- out$spec
      rv$status_ver <- rv$status_ver + 1L
      rv$ard_ver <- rv$ard_ver + 1L
      rv$studies_ver <- rv$studies_ver + 1L
      take_planner(rv$saved)
      notify(sprintf(t("Taken in: %s. The files before are in %s."),
                     if (length(out$spec$parts)) .part_names(out$spec$parts) else "-",
                     sub(paste0("^", out$path, "/"), "", out$backup)))
    } else {
      rv$spec <- s$spec
      notify(t("The definition files were changed outside tflplanner; the changes were loaded."))
    }
    offer_draft(rv$study)
  }
  shiny::observeEvent(input$adopt_ok, adopt_done(
    if (is.null(rv$study$spec$was)) rv$study$spec$parts else input$adopt_parts %||% character()))
  shiny::observeEvent(input$adopt_leave, adopt_done(character()))
  # No study open (unregistered, or none to start with): the app's study
  # and the programs' code context cleared, in this one place (#680)
  close_study <- function() {
    .drop_study_notes()
    rv$study <- rv$p <- rv$saved <- rv$meta <- rv$saved_meta <- NULL
    # (no report is open without its study: what reads it before current_now()
    # is asked would stop, and the session with it)
    current(NULL)
    .use_study(NULL)
    bump()
  }
  # A save of a study that did not finish (#1125): what putting it back did,
  # and why a study cannot be opened, saved or run
  say_save_notes <- function(root) {
    for (n in .take_save_notes(root)) {
      # (there until it is closed: the dialog of the unsaved changes opens
      # over the same moment, and a note of seconds is gone unread)
      shiny::showNotification(.note_text(n, t), type = "warning", duration = NULL)
    }
  }
  unfinished <- function(e) notify(.note_text(e, t), "error")
  try_study <- function(expr) {
    tryCatch(expr, tflplanner_save_unfinished = function(e) {
      unfinished(e)
      NULL
    })
  }
  # A report the server chooses: a study opened (its first), one added or
  # copied.  It is the one chosen (target(), current()) from here on, not from
  # when the page has it back: what the page's chooser still says till then --
  # nothing yet, the report before (`was`) -- is no choice (#440)
  tgt_sent <- shiny::reactiveVal(NULL)
  report_choose <- function(id) {
    rv$want <- id
    was <- shiny::isolate(input$target)
    tgt_sent(if (length(id) == 1L && !is.na(id) && !identical(id, was)) list(id = id, was = was))
  }
  # (while the study has it)
  tgt_pick <- function() {
    id <- tgt_sent()$id
    if (!is.null(id) && !is.null(rv$p) && id %in% output_ids(rv$p)) id
  }
  set_study <- function(s) {
    rv$adopting <- FALSE
    rv$draft_waits <- FALSE
    .drop_study_notes()
    say_save_notes(s$path)
    rv$study <- s
    # its programs as its setup has it (a study registered or made here
    # too, not only one opened: #680)
    .use_study(s$path)
    .ai_kit_refresh_bg(s$path)
    p <- rv$saved <- s$planner
    # a dataset delivered in another form than data.yml says (.xpt for .rds):
    # its path set to the file that is there, shown as an unsaved change and
    # said -- saving writes it to data.yml (#515)
    dl <- .datasets_as_delivered(s$planner, s$path)
    if (nrow(dl$changed)) {
      p <- dl$planner
      say_delivered(dl$changed)
    }
    # a report's argument saved as R code text by an older card
    # (rtfreporter#958): said on open
    dp <- tryCatch(.deparsed_args(s$planner$spec$outputs %||% list()),
                   error = function(e) NULL)
    if (!is.null(dp) && nrow(dp)) {
      shiny::showNotification(sprintf(t("These arguments hold R code saved as text (list(structure(...), so their cells print that text: %s. They were written by the template card of an older tflplanner. Run the AI step for these reports again, or put the values back from the YAML files the AI wrote (spec/outputs/<id>.yml)."),
                                      paste(paste0(dp$output_id, ": ", dp$where), collapse = ", ")),
                              type = "warning", duration = .note_secs, id = "study_note_deparsed")
    }
    # an old study's ADaM levels (#742): codelists or none taken away (not
    # set is none), and said once when its levels were or may have been
    # applied before
    lv <- .adam_levels_drop_old(p)
    take_planner(lv$p)
    if (lv$notice) shiny::showNotification(t(.adam_levels_dropped_msg), type = "warning",
                                            duration = .note_secs, id = "study_note_levels")
    rv$meta <- rv$saved_meta <- s$meta[.study_fields()]
    report_choose(output_ids(s$planner)[1L])
    rv$status_ver <- rv$status_ver + 1L
    rv$ard_ver <- rv$ard_ver + 1L
    # the definition files changed outside tflplanner (#274): taken in, or
    # not readable (the study open as last saved, no save until resolved)
    rv$spec <- s$spec
    if (identical(s$spec$status, "adopted")) {
      # never silently: what changed, the parts to take in (#274)
      adopt_modal(s)
      return(invisible())
    } else if (identical(s$spec$status, "invalid")) {
      # (a draft is put on the files, which do not read: it waits for them)
      rv$draft_waits <- file.exists(.draft_file(s$meta$study_id))
      spec_modal()
      return(invisible())
    }
    offer_draft(s)
  }
  # the definition files that do not read: what is wrong, and the two ways
  # out (fix them and read them again, or overwrite them with the last save).
  # A YAML file's problem has its key (the first `...` of the message): the
  # columns are File, Key and Problem
  spec_problems_table <- function(pr) {
    if (is.null(pr) || !nrow(pr)) return(NULL)
    v <- function(x) if (is.null(x) || is.na(x)) "" else x
    heads <- c("File", "Key", "Problem")
    shiny::tags$table(
      class = "table table-sm small",
      shiny::tags$thead(shiny::tags$tr(lapply(t(heads), shiny::tags$th, class = "text-nowrap"))),
      shiny::tags$tbody(lapply(seq_len(nrow(pr)), function(i) shiny::tags$tr(
        class = if (identical(pr$severity[i], "warning")) "table-warning",
        shiny::tags$td(shiny::code(pr$file[i])),
        shiny::tags$td(v(pr$sheet[i])),
        shiny::tags$td(shiny::tags$pre(class = "mb-0 small",
                                       style = "white-space: pre-wrap;",
                                       pr$message[i]))))))
  }
  # does a file of the study's copy of its series not read (what the renewal can mend)?
  # (worked out once for what the reading said: it reads the whole copy)
  renewable_copy <- shiny::reactive({
    pr <- rv$spec$problems
    path <- rv$study$path
    !is.null(path) && !is.null(pr) &&
      isTRUE(tryCatch(any(.series_renewable(.series_renew_plan(path, pr))), error = function(e) FALSE))
  })
  open_renew <- function() {
    shiny::req(has_study())
    if (isTRUE(dirty())) return(notify(t("There are unsaved changes. Save first."), "warning"))
    shiny::removeModal()
    if (!renew_offer(rv$study$path, rv$spec$problems, reload = TRUE)) spec_modal()
  }
  open_figure <- function() {
    shiny::req(has_study())
    shiny::removeModal()
    if (!figure_offer(rv$study$path)) spec_modal()
  }
  shiny::observeEvent(input$spec_figure, open_figure())
  shiny::observeEvent(input$spec_figure_m, open_figure())
  shiny::observeEvent(input$spec_renew, open_renew())
  shiny::observeEvent(input$spec_renew_m, open_renew())
  # (an old form of the SPEC, which this tflspec no longer reads: changed by
  # hand as each line says, then read again; the last save is of the old
  # form too, so overwriting the files with it is not offered).  A button
  # names what happens when it is pressed.
  # The files written back from the last save: the button, or why it is none
  write_back <- function(sfx, class = "btn-outline-danger") {
    why <- .no_write_back(.read_state(shiny::isolate(rv$study$meta$study_id)))
    list(why = if (!is.null(why)) shiny::p(class = "small", t(why)),
         btn = if (is.null(why)) .btn(paste0("spec_writeback", sfx), t("Overwrite the files with the last save"), class = class))
  }
  spec_problems_ui <- function(sp, sfx = "") {
    pr <- sp$problems
    old <- isTRUE(sp$old_form)
    # (nothing is shown of the study: neither its files nor a copy reads)
    none <- if (identical(sp$status, "invalid") && isTRUE(rv$study$planner$spec$unread)) shiny::p(t(.no_copy_words))
    # (no file changed: the last save is no better than the files)
    new_packages <- isTRUE(sp$not_changed) && !old
    if (new_packages) {
      pk <- sp$packages
      # (a reason once, with its files: a template is many reports')
      by <- split(pr$file, factor(pr$message, unique(pr$message)))
      # (updating is the advice only when a package is OLDER than the study was last opened with)
      older <- .packages_older(pk)
      return(shiny::tagList(
        none %||% if (older) shiny::p(t("The files below cannot be read with the packages installed now. Nobody changed them: the packages are not the ones the study was last opened with. The files stay as they are, and the study is open as it was last saved. It cannot be saved until this is put right."))
        else shiny::p(t("The files below hold something this version does not read. Nobody changed them: they are as they were when the study was last saved. The reason beside each file says where it is and what is wrong. The files stay as they are, and the study is open as it was last saved. It cannot be saved until this is put right.")),
        if (older) shiny::p(shiny::strong(t("Update the packages, start R again and open the study. If the files still cannot be read, show this message to the person who looks after tflplanner.")))
        else shiny::p(shiny::strong(t("Change the files as each reason says, then press \"Read the files again\". If a reason is not clear, show this message to the person who looks after tflplanner."))),
        if (NROW(pk)) shiny::tags$ul(class = "small", lapply(seq_len(nrow(pk)), function(i)
          shiny::tags$li(sprintf(if (pk$older[i]) t("%s: last opened with %s, now an older one: %s") else t("%s: last opened with %s, now %s"),
                                 pk$package[i], pk$was[i], pk$now[i])))),
        shiny::tags$table(
          class = "table table-sm small",
          shiny::tags$thead(shiny::tags$tr(lapply(t(c("File", "Reason")), shiny::tags$th))),
          shiny::tags$tbody(lapply(seq_along(by), function(i) shiny::tags$tr(
            shiny::tags$td(lapply(by[[i]], function(f) shiny::div(shiny::code(f)))),
            shiny::tags$td(style = "white-space: pre-wrap;", names(by)[i]))))),
        .btn(paste0("spec_reload", sfx), t("Read the files again"), class = "btn-sm btn-outline-secondary")))
    }
    # (study.yml's keys it does not take: the study open without them,
    # .spec_said_keys(); saved, the file keeps them as they are)
    if (!identical(sp$status, "invalid") && isTRUE(sp$keys)) {
      return(shiny::tagList(
        shiny::p(t("Some keys of the definition files are not keys the SPEC takes, so they were not read. The study is open without them. Change the files as each line below says, then read them again.")),
        spec_problems_table(pr[pr$severity %in% "warning", , drop = FALSE]),
        shiny::div(class = "d-flex flex-wrap gap-2",
          .btn(paste0("spec_reload", sfx), t("Read the fixed files again"),
               class = "btn-sm btn-primary"))))
    }
    # (with nothing shown, why no copy was kept; never the button)
    back <- if (!old) write_back(sfx, "btn-sm btn-outline-danger")
    if (!is.null(none)) back$btn <- NULL
    shiny::tagList(
      none %||% shiny::p(if (old) t("The definition files are of an older form of the SPEC, which this tflspec no longer reads. The study is open as it was last saved. Change the files as each line below says, then read them again. Until then the study cannot be saved.") else
        if (is.null(back$why)) t("The definition files were changed outside tflplanner but could not be read. The study is open as it was last saved. Fix the files and read them again, or overwrite the files with the last save. Until then the study cannot be saved.") else
        t("The definition files were changed outside tflplanner but could not be read. The study is open as it was last saved. Fix the files and read them again. Until then the study cannot be saved.")),
      back$why,
      if (old && renewable_copy()) shiny::p(shiny::strong(t("The files under spec/series/ are the study's copy of the templates: do not change them by hand, renew the copy with the button below. Change only the other files."))),
      spec_problems_table(pr),
      shiny::div(class = "d-flex flex-wrap gap-2",
        # (a copy of the series older than this version: the renewal, as the register dialog offers it)
        if (old && renewable_copy()) .btn(paste0("spec_renew", sfx), t("Renew the copy of the series"),
                                          class = "btn-sm btn-primary"),
        if (old && !is.null(rv$study$path) && nrow(tryCatch(.figure_old_form(rv$study$path), error = function(e) NULL) %||% data.frame()))
          .btn(paste0("spec_figure", sfx), t("Show the lines for the reports' figures"), class = "btn-sm btn-primary"),
        .btn(paste0("spec_reload", sfx), t("Read the fixed files again"),
             class = "btn-sm btn-primary"),
        back$btn))
  }
  spec_modal <- function() {
    shiny::showModal(shiny::modalDialog(
      title = t("The definition files do not read"),
      spec_problems_ui(rv$spec, "_m"),
      if (isTRUE(rv$draft_waits)) shiny::p(class = "mt-3 mb-0", t("The changes not saved the last time this study was open are kept. The app asks about them once the files can be read.")),
      size = "l", easyClose = TRUE,
      footer = shiny::modalButton(t("Close"))))
  }
  # what changed outside tflplanner, and what was taken in
  spec_changes_ui <- function(sp) {
    f <- sp$files
    shiny::tags$details(
      class = "small mb-2",
      shiny::tags$summary(t("What changed")),
      if (!is.null(f) && nrow(f)) shiny::tags$ul(lapply(seq_len(nrow(f)), function(i)
        shiny::tags$li(shiny::code(f$file[i]), " ",
                       shiny::span(class = "text-muted",
                                   sprintf("(%s: %s \u2192 %s)", f$status[i],
                                           ifelse(is.na(f$size_was[i]), "-", f$size_was[i]),
                                           ifelse(is.na(f$size_now[i]), "-", f$size_now[i])))))),
      if (length(sp$parts)) shiny::div(paste0(
        t("Parts"), ": ", .part_names(sp$parts))),
      if (length(sp$outputs)) shiny::div(paste0(
        t("Reports"), ": ", paste(sp$outputs, collapse = ", "))))
  }
  output$spec_card <- shiny::renderUI({
    shiny::req(shows_open())
    sp <- rv$spec
    if (is.null(sp)) return(NULL)
    if (identical(sp$status, "invalid")) {
      return(shiny::div(class = "alert alert-warning", spec_problems_ui(sp)))
    }
    keys <- if (isTRUE(sp$keys)) shiny::div(class = "alert alert-warning", spec_problems_ui(sp))
    if (identical(sp$status, "adopted")) {
      return(shiny::tagList(keys, shiny::div(
        class = "alert alert-info py-2",
        shiny::div(t("The definition files were changed outside tflplanner; the changes were loaded.")),
        spec_changes_ui(sp))))
    }
    if (identical(sp$status, "imported")) {
      return(shiny::div(
        class = "alert alert-info py-2",
        shiny::div(sprintf(t("Imported from %s."), sp$from)),
        shiny::div(class = "small",
                   # (an import's parts are files; a change of the folder taken in partly, sheets)
                   paste0(if (all(grepl("[.]ya?ml$", sp$parts) | sp$parts == .series_part)) t("Files") else t("Parts"),
                          ": ", .part_names(sp$parts))),
        if (length(sp$outputs)) shiny::div(class = "small",
          paste0(t("Reports"), ": ", paste(sp$outputs, collapse = ", "))),
        shiny::div(class = "small",
                   sprintf(t("The files before the import are kept in %s."), sp$backup))))
    }
    keys
  })
  # a draft left by a session that did not save: take it back, or drop it
  # (one that waits, where something else takes its place)
  draft_aside <- function() {
    rv$draft_waits <- FALSE
    notify(sprintf(t("The changes not saved the last time are kept in %s."),
                   .keep_draft_aside(rv$study$meta$study_id)), "warning")
  }
  offer_draft <- function(s) {
    rv$draft_waits <- FALSE
    d <- .read_draft(s$meta$study_id, root = s$path)
    if (is.null(d)) return(invisible())
    if (!is.null(attr(d, "unread"))) {
      kept <- .keep_draft_aside(s$meta$study_id)
      notify(sprintf(t("The changes that were not saved could not be read back, and none was taken back: %s They are kept in %s."),
                     .error_view(attr(d, "unread"), t), kept), "error")
      return(invisible())
    }
    # the study it was made from was read anew on an open since: the files
    # changed (merged part by part, #274), or the packages (.draft_on())
    m <- tryCatch(.draft_on(d, s), error = function(e) {
      kept <- .keep_draft_aside(s$meta$study_id)
      notify(sprintf(t("The changes that were not saved could not be read back, and none was taken back: %s They are kept in %s."),
                     .error_text(e, t), kept), "error")
      NULL
    })
    if (is.null(m)) return(invisible())
    if (length(m$conflicts)) {
      ask_conflict(m$conflicts, m$study, m$mine, draft = TRUE)
      return(invisible())
    }
    d <- m$study
    if (!.unsaved(d, s)) {
      .drop_draft(s$meta$study_id)
      return(invisible())
    }
    rv$draft <- d
    shiny::showModal(shiny::modalDialog(
      title = t("Changes that were not saved"),
      t("The last time this study was open, some changes were not saved. Take them back (they are not saved until you save), or discard them?"),
      footer = shiny::tagList(
        .btn("draft_discard", t("Discard"), class = "btn-outline-secondary"),
        .btn("draft_restore", t("Take them back"), class = "btn-primary")),
      easyClose = FALSE))
  }
  shiny::observeEvent(input$draft_restore, {
    d <- rv$draft
    if (!is.null(d)) {
      rv$meta <- d$meta[.study_fields()]
      take_planner(d$planner)
    }
    rv$draft <- NULL
    shiny::removeModal()
  })
  # parts both the files and the unsaved changes changed: keep which
  ask_conflict <- function(parts, files, mine, draft = FALSE) {
    rv$spec_merge <- list(files = files, mine = mine, draft = draft)
    shiny::showModal(shiny::modalDialog(
      title = t("Changes that were not saved"),
      sprintf(t("Both the files and your unsaved changes changed these parts: %s. Keep which?"),
              .part_names(parts)),
      footer = shiny::tagList(
        .btn("merge_files", t("Keep the files' version"), class = "btn-outline-secondary"),
        .btn("merge_mine", t("Keep my unsaved changes"), class = "btn-primary")),
      easyClose = FALSE))
  }
  merge_take <- function(which) {
    m <- rv$spec_merge
    rv$spec_merge <- NULL
    shiny::removeModal()
    if (is.null(m)) return()
    s <- m[[which]]
    rv$meta <- s$meta[.study_fields()]
    take_planner(s$planner)
    rv$draft <- NULL
    # (nothing of the draft left: it is answered)
    if (isTRUE(m$draft) && !isTRUE(shiny::isolate(dirty()))) .drop_draft(rv$study$meta$study_id)
  }
  shiny::observeEvent(input$merge_files, merge_take("files"))
  shiny::observeEvent(input$merge_mine, merge_take("mine"))
  # Read the files again: read them all, take them in; unsaved
  # changes are merged part by part
  # (`defer_modal`: the caller shows its own dialog first; the one that says the files do not read
  # follows when that is closed, see `renew_lines_closed`; `own`: the app
  # itself wrote the files, and has said so)
  do_reload <- function(defer_modal = FALSE, own = FALSE) {
    shiny::removeModal()
    shiny::req(has_study())
    id <- rv$study$meta$study_id
    unsaved <- isTRUE(dirty())
    mine <- current_study()
    base <- rv$study
    base$planner <- rv$saved
    base$meta[.study_fields()] <- rv$saved_meta
    # (the study as last saved has no copy of its files to merge by: said, nothing touched)
    if (unsaved && isTRUE(base$planner$spec$unread)) {
      return(notify(t(.no_text_msg(.read_state(id) %||% list(), "draft")), "error"))
    }
    s <- tryCatch(reload_from_spec(id), tflplanner_save_unfinished = function(e) {
      unfinished(e)
      NULL
    }, tflplanner_spec_invalid = function(e) {
      rv$spec <- .spec_of_invalid(e, spec_status(id))
      if (!defer_modal) spec_modal()
      NULL
    }, error = function(e) {
      notify(.error_text(e, t), "error")
      NULL
    })
    if (is.null(s)) return()
    say_save_notes(s$path)
    # (before anything of the session is changed: a merge that stops is said,
    # and the unsaved changes stay as they are)
    m <- if (unsaved) guarded(.merge_studies(base, mine, s, s$spec$files))
    if (unsaved && is.null(m)) return()
    if (own) s$spec <- list(status = "same", files = spec_status(id))
    rv$study <- s
    rv$saved <- s$planner
    rv$saved_meta <- s$meta[.study_fields()]
    rv$spec <- s$spec
    rv$status_ver <- rv$status_ver + 1L
    rv$ard_ver <- rv$ard_ver + 1L
    if (unsaved) {
      if (length(m$conflicts)) {
        ask_conflict(m$conflicts, m$study, m$mine)
        return()
      }
      rv$meta <- m$study$meta[.study_fields()]
      take_planner(m$study$planner)
    } else {
      rv$meta <- rv$saved_meta
      take_planner(rv$saved)
    }
    if (!own) notify(if (identical(s$spec$status, "adopted"))
      t("The definition files were changed outside tflplanner; the changes were loaded.") else
      t("Nothing changed in the definition files."))
    if (isTRUE(rv$draft_waits) && !defer_modal) offer_draft(rv$study)
  }
  # The study read again from its definition files, when a part of the app
  # wrote some (the AI drafts' check, its reports' files): taken in as they
  # are, their fingerprints recorded.  Never over unsaved changes (those
  # are merged by Reload above): FALSE, and nothing changed.
  # (`save`: saved at once after, do_save()'s answer given back -- reports adopted from the AI's area get
  # their programs and batch.R, so a run has them; the study had nothing
  # unsaved, so the save writes only what the files now say)
  # (`after`: a change made to the planner read, before that save -- the
  # adopted reports' batches)
  reload_now <- function(save = FALSE, after = NULL) {
    if (!has_study()) return(FALSE)
    s <- tryCatch(.ai_reload_study(rv$study$meta$study_id, unsaved = isTRUE(dirty())),
                  tflplanner_save_unfinished = function(e) {
                    unfinished(e)
                    NULL
                  },
                  tflplanner_ai_unsaved = function(e) {
                    notify(t("Save first: the study has unsaved changes."), "warning")
                    NULL
                  },
                  tflplanner_spec_invalid = function(e) {
                    rv$spec <- .spec_of_invalid(e, spec_status(rv$study$meta$study_id))
                    spec_modal()
                    NULL
                  }, error = function(e) {
                    notify(.error_text(e, t), "error")
                    NULL
                  })
    if (is.null(s)) return(FALSE)
    say_save_notes(s$path)
    rv$study <- s
    rv$saved <- s$planner
    rv$meta <- rv$saved_meta <- s$meta[.study_fields()]
    rv$spec <- s$spec
    rv$status_ver <- rv$status_ver + 1L
    rv$ard_ver <- rv$ard_ver + 1L
    take_planner(if (is.function(after)) after(rv$saved) else rv$saved)
    # (the save made here would take the place of a draft that waits)
    if (isTRUE(rv$draft_waits)) if (isTRUE(save)) draft_aside() else offer_draft(s)
    if (isTRUE(save)) return(do_save())
    TRUE
  }
  if (.ai_drafts_on()) {
    session$userData$ai <- ai_server(
      "ai", rv = rv, has_study = has_study, dirty = dirty, reload_now = reload_now,
      # (a new study made by the tab: listed, and open)
      adopt = function(s) shiny::withReactiveDomain(session, {
        rv$studies_ver <- rv$studies_ver + 1L
        set_study(s)
      }),
      # (in the app's own session, not the module's: its tabs; go() is
      # defined further down -- called, not taken, here)
      # (`item`: a card of the builder to bring into view, a verb's name)
      open_report = function(id, item = NULL) shiny::withReactiveDomain(session, {
        report_choose(id)
        shiny::updateSelectInput(session, "target", selected = id)
        go("tables")
        if (length(item) == 1L && !is.na(item) && nzchar(item)) {
          session$sendCustomMessage("rp-card-go", list(path = item))
        }
      }),
      go = function(where) shiny::withReactiveDomain(session, go(where)),
      notify = notify, guarded = guarded, lang = lang)
  }
  for (b in c("spec_reload", "spec_reload_m")) local({
    id <- b
    shiny::observeEvent(input[[id]], do_reload())
  })
  # Overwrite the files with the last save (the replaced ones kept in
  # spec/.rejected/); unsaved changes stay unsaved
  do_writeback <- function() {
    shiny::removeModal()
    shiny::req(has_study())
    w <- guarded(try_study(write_spec(rv$study$meta$study_id)))
    if (is.null(w)) return()
    say_save_notes(w$path)
    unsaved <- isTRUE(dirty())
    rv$study <- w
    # (unsaved changes were made on the study as it was opened: the last save
    # may be another session's since, and the next save merges it by that
    # base, .merge_saved() -- moved here, the base would hold the other's
    # changes, and the save take them back)
    if (!unsaved) {
      rv$saved <- w$planner
      rv$meta <- rv$saved_meta <- w$meta[.study_fields()]
      take_planner(rv$saved)
    } else bump()
    rv$spec <- list(status = "same")
    rv$status_ver <- rv$status_ver + 1L
    notify(t("The replaced files were copied to spec/.rejected/."))
    if (isTRUE(rv$draft_waits)) offer_draft(rv$study)
  }
  for (b in c("spec_writeback", "spec_writeback_m")) local({
    id <- b
    shiny::observeEvent(input[[id]], do_writeback())
  })
  shiny::observeEvent(input$draft_discard, {
    if (has_study()) .drop_draft(rv$study$meta$study_id)
    rv$draft <- NULL
    shiny::removeModal()
  })
  # (outside any reactive context at startup: its bump() reads rv$ver)
  if (is.null(start)) {
    last <- tflplanner_config()$last_study
    # (only one of this version, judged from its heads; an old one is not
    # opened: its mark is in the list, 1-1-8-6)
    if (!is.null(last) && .opens_at_start(last)) {
      start <- .session_study(last)
    }
  }
  # (not opened for a save that did not finish: said, no study open)
  if (inherits(start, "tflplanner_save_unfinished")) {
    shiny::isolate(unfinished(start))
    start <- NULL
  }
  if (inherits(start, "tflplanner_several_series")) {
    shiny::isolate(notify(.error_text(start, t), "error"))
    start <- NULL
  }
  # (no study: none's code context left from before in this R session, #680)
  if (!is.null(start)) shiny::isolate(set_study(start)) else .use_study(NULL)

  shiny::observe({
    for (tb in .study_tabs) {
      if (has_study()) bslib::nav_show("nav", tb) else
        bslib::nav_hide("nav", tb)
    }
  })

  current_study <- function() {
    s <- rv$study
    s$planner <- rv$p
    s$meta[.study_fields()] <- rv$meta
    s
  }
  # What a save was asked for, done once it is made: do_save(then = )'s, kept
  # while the user is asked about the programs that stop (save_stops_ok below)
  # or a report held back (held_go below; `asked` until it is answered);
  # another save asked for meanwhile puts its own in its place
  save_next <- new.env(parent = emptyenv())
  # A report renamed: the files made under its old ID stay in the folder, and
  # the save that writes the rename says which (the ones still there, that no
  # report of the study writes now)
  renamed <- new.env(parent = emptyenv())
  renamed$was <- list()
  renamed_note <- function(p, from) {
    renamed$was[[length(renamed$was) + 1L]] <- list(from = from, files = .report_files(p, from))
  }
  renamed_left <- function() {
    was <- renamed$was
    renamed$was <- list()
    p <- shiny::isolate(rv$saved)
    now <- output_ids(p)
    was <- Filter(function(x) !tolower(x$from) %in% tolower(now), was)
    if (!length(was)) return(character())
    f <- setdiff(unlist(lapply(was, `[[`, "files")), unlist(lapply(now, function(id) .report_files(p, id))))
    f[file.exists(file.path(shiny::isolate(rv$study$path), f))]
  }
  # The saves made, by study: how many, and the reports the last one held back.
  # What was to be saved with the reports `ids` is saved once one of its study was
  # made after `mark` (save_mark() of then), by this save or a later one, and it
  # held none of them back
  saves_made <- shiny::reactiveVal(list())
  save_mark <- function() {
    id <- rv$study$meta$study_id
    list(id = id, n = saves_made()[[id]]$n %||% 0L)
  }
  saved_since <- function(mark, ids) {
    x <- saves_made()[[mark$id]]
    (x$n %||% 0L) > mark$n && !any(ids %in% x$held)
  }
  # The study saved: TRUE; FALSE when it was not (it has said why), with the
  # attribute `held` when only those reports were not (.saved_but()).  What is to
  # be done after it goes in `then`, a function: it is done when the save is
  # made, now or once "Save as it is" is answered.  (`stops`: "save" once the
  # user has said to save programs that stop; `leaves`, "close" or "open": `then` does not need
  # everything saved, so with a report refused the user is asked whether to go on)
  do_save <- function(stops = "ask", then = NULL, leaves = FALSE) {
    save_next$go <- NULL
    save_next$asked <- FALSE
    ask_go <- function(refused) {
      save_next$go <- then
      save_next$asked <- TRUE
      shiny::showModal(.save_held_modal(refused, t, leaves))
    }
    .waiting_take(session)
    # (a new table's first cards are saved as they are shown)
    held$p <- held$before <- NULL
    # what this session opened (or last saved): the save merges it with
    # whatever others saved since
    base <- rv$study
    base$planner <- rv$saved
    base$meta[.study_fields()] <- rv$saved_meta
    mine <- rv$p
    s <- tryCatch(.save_study(current_study(), tflplanner_home(), base, fill_widths = TRUE, stops = stops, hold = TRUE),
                  # (programs that would newly stop: nothing saved, asked)
                  tflplanner_save_stops = function(e) {
                    save_next$go <- then
                    save_next$leaves <- leaves
                    shiny::showModal(.save_stops_modal(e$stops, t))
                    NULL
                  },
                  tflplanner_save_unfinished = function(e) {
                    unfinished(e)
                    NULL
                  },
                  # (another session put the files back meanwhile: unsaved)
                  tflplanner_save_overtaken = function(e) {
                    notify(.error_text(e, t), "error")
                    NULL
                  },
                  tflplanner_spec_changed = function(e) {
                    back <- write_back("_m")
                    shiny::showModal(shiny::modalDialog(
                      title = t("The definition files were changed"),
                      shiny::p(t("The definition files were changed outside tflplanner since this study was opened. Read them first; your unsaved changes are kept and merged.")),
                      shiny::tags$ul(lapply(e$files$file[e$files$status != "same"], function(f)
                        shiny::tags$li(shiny::code(f)))),
                      back$why,
                      footer = shiny::tagList(
                        shiny::modalButton(t("Close")),
                        back$btn,
                        .btn("spec_reload_m", t("Read the changed files, keeping my changes"),
                             class = "btn-primary")),
                      easyClose = TRUE))
                    NULL
                  },
                  tflplanner_conflict = function(e) {
                    shiny::showModal(shiny::modalDialog(
                      title = t("Someone else saved the same part"),
                      .error_text(e, t), easyClose = TRUE))
                    NULL
                  },
                  # (open as last saved, its files not read: what is wrong in them)
                  tflplanner_spec_invalid = function(e) {
                    if (is.character(leaves)) ask_go(.error_text(e, t)) else spec_modal()
                    NULL
                  },
                  error = function(e) {
                    said <- .save_refused_text(e, mine, rv$saved, t, asked = is.character(leaves))
                    if (is.character(leaves)) ask_go(said) else notify(said, "error", .error_note_id(e))
                    NULL
                  })
    if (is.null(s)) return(FALSE)
    say_save_notes(s$path)
    # (a report held back is saved as it was: the change is put on what was
    # saved, still here and unsaved)
    kept_back <- s$held
    saved <- s$planner_saved %||% s$planner
    # (no edit of these waits: what is saved is all there was)
    for (id in setdiff(names(s$unwritten), names(kept_back$why))) {
      notify(paste(sprintf(t("The program of report %s could not be written and stays as it was; the rest was saved:"), id),
                   .error_text(s$unwritten[[id]], t)), "error", .error_note_id(s$unwritten[[id]]))
    }
    s$held <- s$unwritten <- s$planner_saved <- NULL
    with_held <- function(p) {
      if (!length(kept_back)) return(p)
      s$planner <- p
      .put_units(s, kept_back$units, kept_back$ids, renamed = kept_back$renamed)$planner
    }
    now <- with_held(s$planner)
    # (the saved study's draft goes now, or has what was held back: the app may
    # stop, or another study open, before the debounced writer below would)
    tryCatch(if (length(kept_back)) .write_draft(`[[<-`(s, "planner", now)) else .drop_draft(s$meta$study_id),
             error = function(e) message("tflplanner: the draft: ", conditionMessage(e)))
    # (what the screens show is what was saved: they are not drawn again,
    # 5.6 s on a study of 108 reports, #749 -- the state of the reports, the
    # marks and what says "saved" are, below)
    same <- !length(kept_back) && !length(bnew$ids) && .save_shows_nothing_new(mine, s$planner) &&
      .same_study(shiny::isolate(rv$study), s)
    # (no report is new after a save: its usual empty cards go -- #440)
    bnew$ids <- character()
    merged <- if (length(kept_back)) {
      u <- lapply(list(mine, with_held(saved)), function(p) .study_units(list(meta = s$meta, planner = p)))
      length(.changed_units(u[[1L]], u[[2L]])) > 0L
    } else !.same_planner(mine, saved)
    refused <- vapply(names(kept_back$why), function(id) {
      .save_refused_text(kept_back$why[[id]], now, rv$saved, t, held = id, asked = is.character(leaves))
    }, "")
    # (said once: by the question below, or here)
    if (!is.character(leaves)) for (id in names(refused)) notify(refused[[id]], "error", .error_note_id(kept_back$why[[id]]))
    if (same) {
      .set_quiet(rv, "study", s)
      .set_quiet(rv, "p", now)
    } else {
      rv$study <- s
      rv$p <- now
    }
    rv$saved <- s$planner
    made <- shiny::isolate(saves_made())
    made[[s$meta$study_id]] <- list(n = shiny::isolate(save_mark())$n + 1L, held = names(refused))
    saves_made(made)
    # (the forms' Undo: back to the study as saved from now on)
    forms_rebase()
    # (the widths the save gave reports: drawn, but not others' changes)
    # (the edits of the study's copy of its series are written now: drawn again)
    written <- !identical(mine[c("style_edits", "series_edits")], now[c("style_edits", "series_edits")])
    if (merged || written || !.same_planner(mine, now)) take_planner(now)
    if (merged) notify(t("Changes others saved meanwhile were merged in."))
    rv$meta <- rv$saved_meta <- s$meta[.study_fields()]
    # (a save changes what is on disk, not what a report is made from: the
    # marks see its files, R/report_marks.R)
    .status_edited(rv)
    rv$studies_ver <- rv$studies_ver + 1L
    n <- sum(s$files$status %in% c("written", "rewritten"))
    re <- sum(s$files$status == "rewritten")
    notify(sprintf(t("Saved (%d files written)"), n))
    if (length(left <- shiny::isolate(leaving_study()))) {
      notify(leaving_words(left, then = t("It is not in what was saved.")), "warning")
    }
    if (!length(kept_back) && length(old <- renamed_left())) notify(sprintf(
      t("Files of the old ID are still in the folder: %s. Delete them if you do not need them."),
      paste(old, collapse = if (identical(lang, "ja")) "\u3001" else ", ")), "warning")
    # an old study_setup.R: split into the three files, or kept as it was
    if (any(s$files$status == "split")) notify(t(
      "programs/study_setup.R was split: the company's code is now in programs/company_setup.R and yours in programs/study_user.R; tflplanner writes study_setup.R. The old file is in programs/.edited/."))
    if (!is.null(s$setup_note)) notify(paste(
      t("programs/study_setup.R was not split, so it stays as it was and still runs (a copy is in programs/.edited/). Put the company's lines in programs/company_setup.R and yours in programs/study_user.R, delete study_setup.R, and save again. Why:"),
      t(s$setup_note)), "warning")
    if (!is.null(s$ard_no_ard)) notify(paste(vapply(strsplit(s$ard_no_ard, "\n", fixed = TRUE)[[1L]],
                                                    .error_view, "", t), collapse = "\n"), "error")
    if (!is.null(s$ard_problem)) notify(paste(
      t("The ARD definition does not hold, so no ARD program was written (the rest is saved). See the Check tab."),
      s$ard_problem), "error")
    # a program edited by hand: written again from the definition (a
    # program is never edited -- the definition is), the edited one kept
    if (re) notify(sprintf(
      t("%d programs edited by hand were written again from the definition; the edited ones are in programs/.edited/. Put what they changed in the definition: the data code, a report with its own processing, a custom analysis, where / derive."),
      re), "warning")
    # (what a save was asked for does not go on by itself with a report not saved)
    if (length(kept_back)) {
      if (is.character(leaves)) ask_go(refused)
      return(structure(FALSE, held = names(refused)))
    }
    if (is.function(then)) then()
    TRUE
  }
  # (asked by .save_held_modal(): gone on, what was not saved in the draft)
  shiny::observeEvent(input$held_go, {
    shiny::removeModal()
    go <- save_next$go
    save_next$go <- NULL
    save_next$asked <- FALSE
    if (!is.function(go) || is.null(guarded(.write_draft(current_study())))) return()
    go()
  })
  shiny::observeEvent(input$held_back, {
    shiny::removeModal()
    save_next$go <- NULL
    save_next$asked <- FALSE
  })
  shiny::observeEvent(input$save, {
    # the button and the state are drawn anew once done, whatever happened
    # (the page made them say "Saving..." and the button unpressable)
    on.exit(rv$save_ver <- shiny::isolate(rv$save_ver) + 1L, add = TRUE)
    if (!has_study()) return(notify(t("Open a study first"), "warning"))
    do_save()
  })
  # (asked by .save_stops_modal(): saved with the programs that stop)
  shiny::observeEvent(input$save_stops_ok, {
    on.exit(rv$save_ver <- shiny::isolate(rv$save_ver) + 1L, add = TRUE)
    shiny::removeModal()
    go <- save_next$go
    if (has_study()) do_save(stops = "save", then = go, leaves = save_next$leaves)
  })
  output$save_state <- shiny::renderUI({
    rv$save_ver
    if (!has_study()) return(NULL)
    if (isTRUE(unsaved_now())) {
      shiny::span(class = "rp-dirty me-2",
                  paste("\u25cf", t("Unsaved changes")))
    } else {
      shiny::span(class = "text-muted me-2", t("Saved"))
    }
  })
  output$study_side <- shiny::renderUI({
    if (!has_study()) {
      return(shiny::p(class = "text-muted", t("Open a study.")))
    }
    m <- rv$meta
    shiny::div(class = "mb-2",
               shiny::div(class = "rp-study", m$study_id),
               if (!is.na(m$title)) shiny::div(class = "small", m$title))
  })

  studies <- shiny::reactive({
    rv$studies_ver
    input$refresh_studies
    list_studies()
  })
  output$studies <- DT::renderDT({
    d <- studies()
    shiny::req(nrow(d) > 0L)
    last <- shiny::isolate(if (has_study()) rv$study$meta$study_id else
      tflplanner_config()$last_study)
    open_id <- shiny::isolate(if (has_study()) rv$study$meta$study_id)
    # a study whose run is going on (an official run in the background;
    # an official run started before this app, which goes on by itself)
    # (an AI send: its own mark, n of N, put on by the page -- ai_job_notice.R)
    live <- tryCatch(.live_runs(), error = function(e) NULL)
    running <- unique(c(if (!is.null(rv$job)) rv$job_study, live$study_id[!live$kind %in% "ai_api"]))
    v <- data.frame(
      a = .study_list_ids(d, open_id, running, t),
      b = d$title, e = substr(d$saved, 1L, 16L),
      stringsAsFactors = FALSE)
    v[is.na(v)] <- ""
    # what picks a study: its ID, its title (whole, wrapped) and when it was
    # saved; the compound, phase and reports are in the detail on the right
    names(v) <- t(c("Study ID", "Title", "Last saved"))
    # the study to show selected: the open one, else the last one opened
    # (none, e.g. just unregistered: nothing selected)
    sel <- if (length(last) == 1L) match(last, d$study_id) else NA_integer_
    DT::datatable(
      v, rownames = FALSE, class = "compact hover",
      selection = list(mode = "single",
                       selected = if (!is.na(sel)) sel else NULL),
      callback = DT::JS(
        "table.on('dblclick', 'tbody tr', function() {",
        "  var i = table.row(this).index();",
        "  if (i !== undefined) Shiny.setInputValue('studies_dbl', i + 1, {priority: 'event'});",
        "});"),
      options = list(dom = if (nrow(v) > 10L) "ft" else "t", paging = FALSE,
                     ordering = FALSE, scrollY = "50vh",
                     scrollCollapse = TRUE))
  }, server = FALSE)
  # (its rows come with it: none asked for after it is drawn, a list without
  # rows in sight meanwhile)
  # drawn also while the Study tab is hidden: a study made or copied from
  # another tab (the new study's step moves to the report list) is in the
  # list when the tab is shown again -- a hidden output invalidated waits for
  # an update that showing a tab does not send (the list is cheap, 0.07 s)
  shiny::outputOptions(output, "studies", suspendWhenHidden = FALSE)
  # the study open, in the bar of the tabs on every tab (a study is chosen
  # on the Study tab): its id whole, in an item of its own; its title, in the
  # next, gives way in a narrow window (cut with ..., #1186)
  study_hover <- function(m, ttl) {
    paste0(m$study_id, " ", ttl, " -- ", t("studies are chosen on the Study tab"))
  }
  output$open_study_id <- shiny::renderUI({
    if (!has_study()) return(NULL)
    m <- rv$meta
    ttl <- if (is.na(m$title %||% NA)) "" else m$title
    shiny::actionLink(
      "open_study_id_go", class = "small ms-3 align-middle text-body text-decoration-none",
      title = study_hover(m, ttl),
      shiny::tagList(shiny::span(class = "badge text-bg-light border", m$study_id),
                     if (identical(rv$spec$status, "invalid"))
                       shiny::span(class = "badge text-bg-warning ms-1",
                                   title = t("The definition files do not read"),
                                   "\u26a0")))
  })
  output$open_study_bar <- shiny::renderUI({
    if (!has_study()) {
      return(shiny::span(class = "small text-muted me-2", t("No study open")))
    }
    m <- rv$meta
    ttl <- if (is.na(m$title %||% NA)) "" else m$title
    if (!nzchar(ttl)) return(NULL)
    shiny::actionLink(
      "open_study_go",
      class = "small ms-1 d-inline-block text-truncate align-middle text-body text-decoration-none",
      style = "max-width: 32em;", title = study_hover(m, ttl), ttl)
  })
  shiny::observeEvent(input$open_study_go, go("study"))
  shiny::observeEvent(input$open_study_id_go, go("study"))
  output$n_studies <- shiny::renderText(nrow(studies()))
  shiny::outputOptions(output, "n_studies", suspendWhenHidden = FALSE)
  output$save_btn <- shiny::renderUI({
    rv$save_ver
    if (has_study()) .btn("save", t("Save"), class = "btn-sm btn-primary",
                          `data-saving` = t("Saving..."))
  })
  # [Discard changes]: the study back to its last save -- every unsaved
  # change of it, as a save would write them (every report, the study's
  # files such as defaults.yml), and its draft gone.  Asked in the page
  # first; nothing to discard, the button cannot be pressed.
  output$discard_btn <- shiny::renderUI({
    if (!has_study()) return(NULL)
    .btn("discard", t("Discard changes"), class = "btn-sm btn-outline-secondary ms-1",
         disabled = !isTRUE(unsaved_now()))
  })
  shiny::observeEvent(input$discard, {
    if (!isTRUE(dirty())) return()
    shiny::showModal(shiny::modalDialog(
      title = t("Discard changes"), easyClose = TRUE,
      shiny::p(t("Every change not saved goes -- in every report of the study and in the study's own files (defaults.yml ...), as a save would have written them -- and the study is as it was last saved. The draft goes too.")),
      footer = shiny::tagList(shiny::modalButton(t("Cancel")),
                              .btn("discard_ok", t("Discard changes"), class = "btn-danger"))))
  })
  shiny::observeEvent(input$discard_ok, {
    shiny::removeModal()
    discard_now()
  })
  discard_now <- function() {
    take_planner(rv$saved)
    rv$meta <- rv$saved_meta
    # (the screens that keep a field of their own draw it again: #742)
    rv$discard_ver <- (rv$discard_ver %||% 0L) + 1L
    renamed$was <- list()
    # (the forms' Undo: back to the study as saved from now on)
    forms_rebase(discarded = TRUE)
    guarded(.drop_draft(rv$study$meta$study_id))
    # (the screens drawn again from it: the code, the preview)
    rv$ard_ver <- rv$ard_ver + 1L
    notify(t("The changes were discarded: the study is as it was last saved."))
  }
  # [Close]: tflplanner stops -- where it runs on this computer only (an
  # app on a server is not one user's to stop).  Unsaved changes are asked
  # about first: save and close, close without saving, or cancel.  The same
  # in every browser, RStudio's windows included (they cannot ask on their
  # own when a window with unsaved changes closes).
  app_local <- shiny::reactive(.is_local_host(session$clientData$url_hostname))
  output$close_btn <- shiny::renderUI({
    if (isTRUE(app_local())) {
      .btn("close_app", t("Close"), class = "btn-sm btn-outline-secondary ms-1")
    }
  })
  shiny::observeEvent(input$close_app, {
    # (an edit made just before the press is one to ask about too)
    .waiting_take(session)
    unsaved <- isTRUE(dirty())
    nq <- ai_unsaved()
    shiny::showModal(shiny::modalDialog(
      title = t("Close tflplanner"), easyClose = TRUE,
      if (nq) shiny::div(class = "alert alert-warning py-2 small", sprintf(
        t("%d answers typed in the AI tab (step 3) are not saved. Closing throws them away: Cancel, then save them there."), nq)),
      leaving_note(saves = unsaved),
      # an official run goes on by itself (its batch folder, when the study
      # is opened again); a preview stops with tflplanner
      if (!is.null(rv$job)) shiny::div(
        class = if (identical(rv$job_kind, "official")) "alert alert-info py-2 small" else
          "alert alert-warning py-2 small",
        sprintf(if (identical(rv$job_kind, "official"))
                  t("%s goes on after tflplanner closes; open the study again to see how it went (Runs).") else
                  t("%s is going on: closing stops it, and its ARD and reports are left unfinished. Wait for it to end, or run it again later (Runs)."),
                sub("^(.)", "\\U\\1", rv$job_what %||% t("A run"), perl = TRUE))),
      shiny::p(if (unsaved) t("There are unsaved changes. Save them before tflplanner stops?") else
        t("tflplanner stops; then its window can be closed.")),
      footer = shiny::tagList(
        shiny::modalButton(t("Cancel")),
        if (unsaved) .btn("close_nosave", t("Close without saving"),
                          class = "btn-outline-danger"),
        if (unsaved) .btn("close_save", t("Save and close"), class = "btn-primary")
        else .btn("close_nosave", t("Close"), class = "btn-primary"))))
  })
  close_now <- function() {
    shiny::removeModal()
    session$sendCustomMessage("tflplanner-closed",
                              t("tflplanner has stopped. This window can be closed."))
    later::later(function() shiny::stopApp(), 0.5)
  }
  shiny::observeEvent(input$close_save, {
    # (a save that did not go through has said why, or asks: it stays open)
    do_save(then = close_now, leaves = "close")
  })
  shiny::observeEvent(input$close_nosave, close_now())
  # no study yet: the ways to start, the sample first
  output$welcome <- shiny::renderUI({
    if (nrow(studies())) return(NULL)
    shiny::div(
      class = "border rounded p-3 mb-3 bg-light",
      shiny::h5(t("Getting started")),
      shiny::p(t("tflplanner makes a study's tables, listings and figures: the data, the analyses (ARD), each report's definition, and the programs that make the RTFs.")),
      shiny::div(
        class = "d-flex flex-wrap gap-2 mb-2",
        .btn("try_sample", t("Try the sample study..."),
             class = "btn btn-primary"),
        if (.ai_sample_ok()) .btn("try_ai_sample", t("The sample for the AI tab..."),
                                  class = "btn btn-outline-primary"),
        .btn("start_empty", t("New study..."),
             class = "btn btn-outline-primary"),
        .btn("register2", t("Register a study folder"),
             class = "btn btn-outline-secondary")),
      shiny::p(class = "small text-muted mb-0",
               t("The sample is a finished fictional study: its data, its SPEC and the results of its reports (tables, figures and listings), to look at and change.")))
  })
  # both open the New study dialog: the sample chosen, or nothing chosen
  # yet; the study's ID is given there
  shiny::observeEvent(input$try_sample, open_new_study("sample"))
  shiny::observeEvent(input$try_ai_sample, open_new_study("ai_sample"))
  shiny::observeEvent(input$add_ai_sample, open_new_study("ai_sample"))
  shiny::observeEvent(input$start_empty, open_new_study("empty"))
  # the sample's ID (DMY-001-SAMPLE), or the first of it numbered that is not
  # taken (DMY-001-SAMPLE-2, ...; the AI sample: DMY-001, DMY-002, ...)
  next_sample_id <- function(first = .sample_id, root = studies_root()) {
    numbered <- grepl("[0-9]$", first)
    stem <- if (numbered) sub("[0-9]+$", "", first) else paste0(first, "-")
    width <- if (numbered) nchar(sub("^.*[^0-9]", "", first)) else 1L
    id <- first
    k <- 1L
    while (id %in% studies()$study_id || dir.exists(file.path(root, id))) {
      k <- k + 1L
      id <- sprintf("%s%0*d", stem, width, k)
    }
    id
  }
  shiny::observeEvent(input$register2, show_register())
  # A newer tflplanner / tflspec / rtfreporter: said, not installed -- the
  # app cannot replace packages it has loaded.  The check runs once per R
  # process in the background (.start_update_check()).
  .start_update_check()
  update_found <- shiny::reactive({
    r <- .update_check_result()
    if (is.null(r)) shiny::invalidateLater(2000)
    r
  })
  # a newer version installed while this app was running: this window runs
  # the old one until tflplanner is closed and started again (checked at
  # each session start and once a minute; nothing is stopped for the user)
  stale <- shiny::reactive({
    shiny::invalidateLater(60000)
    .stale_versions()
  })
  # The "tflplanner" brand (top left) opens this: the versions this window runs -- rtfreporter,
  # tflspec, tflplanner (the branch and commit of a development install) and
  # R -- in the words of the note above.  Noted once, when the app started.
  shiny::observeEvent(input$about_app, {
    shiny::showModal(shiny::modalDialog(
      title = t("About this version"), easyClose = TRUE, size = "l",
      shiny::p(shiny::strong(paste0(t("Versions this window runs"), ":"))),
      # one line each, never broken inside an entry
      lapply(.running_versions_lines(dev = t("development version"),
                                     local = t("installed from a folder")),
             shiny::tags$div, style = "white-space: nowrap;"),
      footer = shiny::modalButton(t("Close"))))
  })
  # a shortcut made before the R version was in its name keeps the old
  # launcher: it does not follow tflplanner's updates any more
  old_launcher_note <- function() {
    if (!isTRUE(tryCatch(.legacy_only(), error = function(e) FALSE))) return(NULL)
    shiny::div(
      class = "alert alert-info small py-2 mb-2",
      t("The shortcut you start tflplanner from was made by an older tflplanner. Run add_shortcut() in the R you use: it makes \"tflplanner (R x.y)\" and removes the old one."))
  }
  output$update_note <- shiny::renderUI({
    s <- stale()
    if (length(s)) {
      return(shiny::tagList(old_launcher_note(), shiny::div(
        class = "alert alert-warning small py-2 mb-2",
        shiny::strong(t("A newer version is installed:")), " ",
        paste(vapply(names(s), function(p) sprintf("%s %s (%s %s)", p, s[[p]][["installed"]],
                                                      t("this window runs"), s[[p]][["running"]]), ""),
              collapse = ", "), ". ",
        t("Save, then Close (top right) and start tflplanner again: until then this window runs the old version."))))
    }
    r <- update_found()
    if (!length(r) || isTRUE(input$update_note_hide)) return(old_launcher_note())
    shiny::tagList(old_launcher_note(), shiny::div(
      class = "alert alert-info alert-dismissible small py-2 mb-2",
      shiny::strong(t("A newer version is out:")), " ",
      paste(names(r), r, collapse = ", "), ". ",
      t("To update: close tflplanner and start it from the \"update and launch\" shortcut, or run update_tflplanner() in R."),
      shiny::tags$button(
        type = "button", class = "btn-close",
        onclick = "Shiny.setInputValue('update_note_hide', true);")))
  })
  # a home inside the study folders (set before 0.0.2.9200, #359): said,
  # nothing moved -- the user moves it
  output$home_note <- shiny::renderUI({
    rv$studies_ver
    problem <- tryCatch(.home_problem(tflplanner_home(), studies_root(), t),
                        error = function(e) NULL)
    if (is.null(problem)) return(NULL)
    shiny::div(
      class = "alert alert-warning small py-2 mb-2",
      problem, " ",
      help_tip(paste(t("To move it: close tflplanner, move the home folder, then run setup_tflplanner(home = \"<its new place>\") in R."),
                     t(.home_layouts))))
  })
  output$studies_root_note <- shiny::renderUI({
    rv$studies_ver
    shiny::p(class = "small text-muted mb-1",
             t("New study folders go to"), ": ",
             # (the one in use: the default place when no setting is saved yet)
             shiny::code(studies_root()))
  })
  # the study the list points at: the selected row, else the open study
  shown_study <- shiny::reactive({
    d <- studies()
    i <- input$studies_rows_selected
    i <- i[i >= 1L & i <= nrow(d)]
    if (length(i)) return(d[i[1L], , drop = FALSE])
    if (has_study()) {
      k <- match(rv$study$meta$study_id, d$study_id)
      if (!is.na(k)) return(d[k, , drop = FALSE])
    }
    NULL
  })
  shows_open <- shiny::reactive({
    s <- shown_study()
    has_study() && !is.null(s) && identical(s$study_id,
                                            rv$study$meta$study_id)
  })
  output$shows_open <- shiny::renderText(if (shows_open()) "yes" else "no")
  shiny::outputOptions(output, "shows_open", suspendWhenHidden = FALSE)
  output$study_detail_title <- shiny::renderUI({
    s <- shown_study()
    if (is.null(s)) return(t("Study settings"))
    shiny::span(t("Study settings"), ": ", s$study_id, " ",
                shiny::span(class = "small text-muted",
                            if (shows_open()) t("(open)") else
                              t("(not open)")))
  })
  output$settings <- shiny::renderUI({
    rv$studies_ver
    std <- .standards_in_use()
    shiny::tagList(
      shiny::p(t("tflplanner keeps the studies here (the master copy):"),
               shiny::br(), shiny::code(tflplanner_home())),
      shiny::div(
        class = "d-flex gap-2 align-items-end",
        shiny::textInput("studies_root", t("New study folders go to"),
                         value = studies_root(), width = "100%"),
        .btn("save_settings", t("Change"), class = "btn-sm mb-3")),
      shiny::div(
        class = "d-flex gap-2 align-items-end",
        shiny::selectInput("language", t("Language"), app_languages(),
                           selected = lang),
        .btn("save_language", t("Change"), class = "btn-sm mb-3")),
      shiny::selectInput(
        "report_params",
        with_tip(t("Template arguments written in a new SPEC (params)"),
                 t("Reports that exist are not changed; convert one from its template card. Reports the AI makes are always minimal.")),
        stats::setNames(.report_params_forms,
                        c(t("Every argument with its value (full)"),
                          t("Required arguments and those that differ from the defaults (minimal)"))),
        selected = .report_params(), width = "100%"),
      shiny::checkboxInput(
        "check_updates",
        with_tip(t("Look for a newer version when tflplanner starts"),
                 sprintf(t("Updates (%s channel) are installed from R, not from the app: update_tflplanner(), or the \"update and launch\" shortcut."),
                         .update_channel())),
        value = isTRUE(as.logical(tflplanner_config()$check_updates %||% "false"))),
      shiny::div(
        class = "mb-2",
        .btn("add_sample", t("Add the sample study"), class = "btn-sm btn-outline-primary"),
        help_tip(t("The sample study: a finished fictional study (its data, its SPEC and the results of its reports).")),
        if (.ai_sample_ok()) .btn("add_ai_sample", t("The sample for the AI tab..."),
                                  class = "btn-sm btn-outline-primary")),
      shiny::hr(),
      shiny::p(shiny::strong(with_tip(t("Company standards"),
                                      t("Dropdowns, presets, statistics, ARD methods, listing types, and the defaults a new study starts with."))),
               shiny::br(),
               if (!is.null(std$error)) {
                 shiny::span(class = "text-danger",
                             t("The company standards file does not read:"),
                             std$error)
               } else if (!is.null(std$text)) std$text
               else t("the built-in draft")),
      shiny::div(
        class = "d-flex flex-wrap gap-2",
        shiny::downloadButton("std_current", t("Download the standards in use"),
                              class = "btn-sm"),
        shiny::downloadButton("std_draft", t("Download the built-in draft"),
                              class = "btn-sm"),
        .btn("std_builtin", t("Back to the built-in draft"),
             class = "btn-sm btn-outline-secondary"),
        if (file.exists(paste0(.standards_file(), ".prev"))) {
          .btn("std_previous", t("Restore the previous standards"),
               class = "btn-sm btn-outline-secondary")
        }),
      shiny::fileInput("std_upload", t("Install company standards (Excel)"),
                       accept = ".xlsx", width = "100%",
                       buttonLabel = t("Browse..."), placeholder = t("No file selected")))
  })
  # (as New study makes it: the next free ID, its run in the background)
  shiny::observeEvent(input$add_sample, open_new_study("sample"))
  output$std_current <- shiny::downloadHandler(
    filename = function() "company_standards.xlsx",
    content = function(file) standards_template(file, from = "current"))
  output$std_draft <- shiny::downloadHandler(
    filename = function() "company_standards_draft.xlsx",
    content = function(file) standards_template(file, from = "builtin"))
  shiny::observeEvent(input$std_upload, {
    f <- input$std_upload
    ok <- guarded(suppressMessages(setup_tflplanner(standards = f$datapath)))
    if (is.null(ok)) return()
    rv$studies_ver <- rv$studies_ver + 1L
    bump()
    notify(t("Company standards installed. They apply to what is offered from now on, and to new studies."))
  })
  shiny::observeEvent(input$std_builtin, {
    ok <- guarded(suppressMessages(setup_tflplanner(standards = "builtin")))
    if (is.null(ok)) return()
    rv$studies_ver <- rv$studies_ver + 1L
    bump()
    notify(t("Back to the built-in draft."))
  })
  shiny::observeEvent(input$std_previous, {
    ok <- guarded(restore_previous_standards())
    if (is.null(ok)) return()
    rv$studies_ver <- rv$studies_ver + 1L
    bump()
    notify(t("The previous standards are back."))
  })
  shiny::observeEvent(input$save_settings, {
    r <- trimws(input$studies_root)
    if (!nzchar(r)) return()
    # never the home inside the study folders (#359): said in the app's words
    if (!is.null(.home_problem(tflplanner_home(), r))) {
      return(notify(sprintf(t("This place cannot be set (nothing saved): the home %s is inside it."),
                            tflplanner_home()), "error"))
    }
    if (is.null(guarded(suppressMessages(setup_tflplanner(studies_root = r))))) return()
    rv$studies_ver <- rv$studies_ver + 1L
    notify(sprintf(t("New studies go to %s"), r))
  })
  shiny::observeEvent(input$check_updates, {
    now <- isTRUE(as.logical(tflplanner_config()$check_updates %||% "false"))
    if (!identical(isTRUE(input$check_updates), now)) {
      guarded(suppressMessages(setup_tflplanner(
        check_updates = isTRUE(input$check_updates))))
    }
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$report_params, {
    if (!identical(input$report_params, .report_params())) {
      guarded(suppressMessages(setup_tflplanner(report_params = input$report_params)))
    }
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$save_language, {
    if (dirty()) {
      return(notify(t("There are unsaved changes. Save first."), "warning"))
    }
    if (leave_stop(leaving_study)) return()
    guarded(suppressMessages(setup_tflplanner(language = input$language)))
    shiny::showNotification(
      shiny::tagList(t("The language is changed: the page reloads to show it."), " ",
                     shiny::tags$a(href = "javascript:location.reload()",
                                   t("Reload now"))),
      duration = NULL, type = "message")
    session$reload()
  })
  selected_study <- function() {
    d <- studies()
    i <- input$studies_rows_selected
    i <- i[i >= 1L & i <= nrow(d)]
    if (!length(i)) {
      notify(t("Choose a study"), "warning")
      return(NULL)
    }
    d[i[1L], , drop = FALSE]
  }
  shiny::observeEvent(input$register, show_register())
  show_register <- function() {
    shiny::showModal(shiny::modalDialog(
      title = t("Register an existing study folder"),
      shiny::textInput("reg_path", t("Study folder (the one with study.yml)"),
                       width = "100%"),
      shiny::p(class = "small text-muted",
               t("Its YAML spec in spec/ is the study's definition.")),
      footer = shiny::tagList(shiny::modalButton(t("Cancel")),
                              .btn("reg_ok", t("Register"),
                                   class = "btn-primary")),
      easyClose = TRUE))
  }
  shiny::observeEvent(input$reg_ok, {
    if (dirty()) {
      return(notify(t("There are unsaved changes. Save first."), "warning"))
    }
    if (leave_stop(leaving_study)) return()
    if (ai_unsaved_stop()) return()
    if (!dlg_require(c(reg_path = t("Study folder (the one with study.yml)")))) return()
    path <- trimws(input$reg_path)
    s <- guarded(tryCatch(try_study(register_study(path)),
                          tflplanner_spec_invalid = function(e) {
                            # a copy of the series older than this version: the offer to renew it,
                            # else the refusal as it is
                            if (!renew_offer(path, e$problems) && !figure_offer(path)) stop(e)
                            NULL
                          }))
    if (is.null(s)) return()
    registered(s)
  })
  registered <- function(s) {
    shiny::removeModal()
    rv$studies_ver <- rv$studies_ver + 1L
    set_study(s)
    notify(sprintf(t("Registered %s"), s$meta$study_id))
    bslib::nav_select("nav", "outputs")
  }
  # The study's copy of its series is of an earlier version (7-6-4-3, 7-6-4-4):
  # the refusal's files are named and the renewal offered; nothing is written
  # until the button is pressed (the plan only reads).  TRUE: the offer is
  # shown; FALSE: nothing to offer (the refusal stands).
  renew_pending <- shiny::reactiveVal(NULL)
  # the table of old names: the report's file, the line now, the line tflspec says to write, a copy button
  rename_table <- function(reports) shiny::tags$table(
    class = "table table-sm small",
    shiny::tags$thead(shiny::tags$tr(lapply(t(c("Report", "Line now", "Line to write")), shiny::tags$th), shiny::tags$th())),
    shiny::tags$tbody(lapply(seq_len(nrow(reports)), function(i) {
      x <- reports[i, ]
      shiny::tags$tr(
        shiny::tags$td(shiny::code(x$file)),
        shiny::tags$td(if (is.na(x$old)) shiny::tags$pre(class = "mb-0 small", style = "white-space: pre-wrap;", x$message) else shiny::tags$pre(class = "mb-0 small", x$old)),
        shiny::tags$td(if (!is.na(x$new)) shiny::tags$pre(class = "mb-0 small", x$new)),
        shiny::tags$td(if (!is.na(x$new)) shiny::tags$button(
          type = "button", class = "btn btn-sm btn-outline-primary", `data-copy` = trimws(x$new),
          onclick = "navigator.clipboard.writeText(this.getAttribute('data-copy'))", t("Copy these lines"))))
    })))
  renew_offer <- function(path, problems, reload = FALSE) {
    pl <- tryCatch(.series_renew_plan(path, problems), error = function(e) NULL)
    if (is.null(pl) || !any(.series_renewable(pl))) return(FALSE)
    renew_pending(list(path = path, problems = problems, plan = pl, reload = reload))
    base <- function(ids) sub("^[^/]+/", "", ids)
    all_of <- function(x) paste(x, collapse = ", ")
    some <- function(x) if (length(x) > 6L) paste0(all_of(x[1:6]), ", ...") else all_of(x)
    unread <- pl[pl$unreadable, , drop = FALSE]
    stays <- pl[pl$action %in% c("keep", "both") & !pl$unreadable, , drop = FALSE]
    gone <- pl[pl$action == "gone", , drop = FALSE]
    ask <- unread[unread$action %in% c("keep", "both"), , drop = FALSE]
    new <- unread$id[unread$action == "renew"]
    # the reports that will need other names once the copy is renewed (worked out on a copy in a temporary folder)
    then <- .series_renew_preview(path, problems)
    shiny::showModal(shiny::modalDialog(
      title = t("The copy of the series in this study is of an earlier version"),
      shiny::p(sprintf(t("This version cannot read: %s."), all_of(basename(unread$rel)))),
      shiny::p(t("Renewing the copy opens the study.")),
      shiny::tags$ul(
        if (length(new)) shiny::tags$li(sprintf(t("Files renewed: %d (%s)"), length(new), all_of(base(new)))),
        if (length(then$added)) shiny::tags$li(sprintf(
          t("Files added, which a renewed one extends: %d (%s)"), length(then$added), all_of(base(then$added)))),
        if (nrow(stays)) shiny::tags$li(sprintf(
          t("Files the study changed, which stay as they are: %d (%s)"), nrow(stays), some(base(stays$id)))),
        if (nrow(gone)) shiny::tags$li(sprintf(
          t("Files this version no longer ships, which stay: %d (%s)"), nrow(gone), some(base(gone$id)))),
        shiny::tags$li(t("The files now in the copy stay in the study folder, in spec/.backup/<date and time>/."))),
      if (NROW(then$reports)) shiny::tagList(
        shiny::p(shiny::strong(t("After the renewal these reports need other names (the app does not change them; the lines are shown again after the renewal):"))),
        rename_table(then$reports)),
      shiny::p(class = "small", t("The study's programs are written again with the new version as well; a program edited by hand stays in programs/.edited/.")),
      if (nrow(ask)) shiny::checkboxGroupInput(
        "renew_aside",
        t("The study changed these files and this version cannot read them. Tick each one to put it aside and renew it (the old one is kept); none is ticked:"),
        choices = stats::setNames(ask$id, basename(ask$rel))),
      footer = shiny::tagList(shiny::modalButton(t("Cancel")),
                              .btn("renew_ok", t("Renew the copy and open"), class = "btn-primary")),
      size = "l", easyClose = TRUE))
    TRUE
  }
  # Reports that name their figure function the older way, `figure: {name, args}`
  # at the top of the report's own file: the lines this version reads instead,
  # made from the report's own text, to copy.  The app changes nothing (7-6-4-3).
  figure_offer <- function(path) {
    fx <- tryCatch(.figure_old_form(path), error = function(e) NULL)
    if (is.null(fx) || !nrow(fx)) return(FALSE)
    one <- function(i) {
      old <- fx$old[[i]]; new <- fx$new[[i]]
      shiny::tagList(
        shiny::h6(shiny::code(fx$file[i])),
        shiny::p(class = "small mb-1", t("Now in the file:")),
        shiny::tags$pre(class = "small", paste(old, collapse = "\n")),
        if (isTRUE(fx$ok[i])) shiny::tagList(
          shiny::p(class = "small mb-1", t("Put these lines in their place:")),
          shiny::tags$pre(class = "small", paste(new, collapse = "\n")),
          shiny::tags$button(
            type = "button", class = "btn btn-sm btn-outline-primary mb-2", `data-copy` = paste(new, collapse = "\n"),
            onclick = "navigator.clipboard.writeText(this.getAttribute('data-copy'))", t("Copy these lines")),
          if (nzchar(fx$check[i])) shiny::p(
            class = "small", t("With these lines this version still says:"), " ", shiny::code(fx$check[i])))
        else shiny::p(class = "small text-danger", t("These lines could not be made from the file; write them by hand.")),
        if (isTRUE(fx$has_content[i])) shiny::p(
          class = "small", t("The report has a `content:` of its own already: the lines are not put together with it; make this function one more card of that list.")))
    }
    shiny::showModal(shiny::modalDialog(
      title = t("Reports whose figure is written the older way"),
      shiny::p(t("This version reads a figure function as a card of `content:`. The lines below are made from each report's own file; nothing is changed by the app. Put them in the file (spec/outputs/), save it, then register the study again.")),
      lapply(seq_len(nrow(fx)), one), size = "l", easyClose = TRUE,
      footer = shiny::modalButton(t("Close"))))
    TRUE
  }
  shiny::observeEvent(input$renew_ok, {
    o <- renew_pending()
    shiny::req(o)
    renew_pending(NULL)
    r <- guarded(.series_renew(o$path, aside = input$renew_aside %||% character(), problems = o$problems))
    if (is.null(r)) return()
    # (reports that still write a name this version no longer reads: the report, the line now, the line
    # tflspec says to write, each to copy -- all of them at once; changed by the person, never by the app)
    # (one dialog at a time: these lines come first; when they are closed and the files still do not read,
    # the dialog that says so follows, see `renew_lines_closed`)
    say_reports <- function() if (NROW(r$reports)) shiny::showModal(shiny::modalDialog(
      title = t("Reports that still write something this version no longer reads"),
      shiny::p(t("Change these lines in the report files (spec/outputs/), as this version says; the app changes nothing in them.")),
      rename_table(r$reports), size = "l", easyClose = TRUE, footer = shiny::modalButton(t("Close")),
      shiny::span(`data-rp-lines` = "1", hidden = NA),
      shiny::tags$script(shiny::HTML(paste0(
        "(function(){ $(document).off('hidden.bs.modal.rpLines').on('hidden.bs.modal.rpLines', function(e){",
        " if (!$(e.target).find('[data-rp-lines]').length) return; $(document).off('hidden.bs.modal.rpLines');",
        " Shiny.setInputValue('renew_lines_closed', Date.now(), {priority: 'event'}); }); })();")))))
    back <- if (is.null(r$backup)) NULL else sub(paste0("^", o$path, "/?"), "", r$backup)
    if (isTRUE(o$reload)) {
      # (a study already open: its files are read again, as Reload does)
      shiny::removeModal()
      do_reload(defer_modal = NROW(r$reports) > 0L)
      if (!is.null(back)) notify(sprintf(t("%d files renewed; the old ones are in %s."), length(r$done), back))
      say_reports()
      return()
    }
    s <- guarded(tryCatch(try_study(register_study(o$path)),
                          tflplanner_spec_invalid = function(e) {
                            if (!figure_offer(o$path)) stop(e)
                            NULL
                          }))
    if (is.null(s)) {
      if (!is.null(r$backup)) notify(sprintf(
        t("The old files are in %s; copy them back over the files in spec/series/ to undo."),
        sub(paste0("^", o$path, "/?"), "", r$backup)), "warning")
      return()
    }
    registered(s)
    # the programs of the study written anew with the renewed series (the figure setup among them),
    # as any save does; one edited by hand is kept in programs/.edited/ first
    guarded(do_save())
    if (!is.null(r$backup)) notify(sprintf(t("%d files renewed; the old ones are in %s."), length(r$done),
                                           sub(paste0("^", o$path, "/?"), "", r$backup)))
    say_reports()
  })
  # the lines to change were closed and the definition files still do not read: that dialog now
  shiny::observeEvent(input$renew_lines_closed, {
    if (!has_study()) return()
    if (identical(rv$spec$status, "invalid")) spec_modal() else if (isTRUE(rv$draft_waits)) offer_draft(rv$study)
  })
  to_unregister <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$unregister, {
    d <- selected_study()
    if (is.null(d)) return()
    to_unregister(d$study_id)
    shiny::showModal(shiny::modalDialog(
      title = sprintf(t("Unregister %s"), d$study_id),
      t("The study goes off the list. Its folder is not deleted; Register a folder brings it back as it was."),
      footer = shiny::tagList(shiny::modalButton(t("Cancel")),
                              .btn("unregister_ok", t("Unregister"),
                                   class = "btn-danger"))))
  })
  shiny::observeEvent(input$unregister_ok, {
    id <- to_unregister()
    shiny::removeModal()
    to_unregister(NULL)
    if (length(id) != 1L || is.na(id) || !nzchar(id)) return()
    if (has_study() && identical(rv$study$meta$study_id, id)) {
      if (ai_unsaved_stop() || leave_stop(leaving_study)) return()
      # (the draft, offered when the study is registered again, holds the
      # last edits too: written now, not at the pause)
      .waiting_take(session)
      if (isTRUE(dirty()) && is.null(rv$draft)) guarded(.write_draft(current_study()))
      close_study()
    }
    if (is.null(guarded(unregister_study(id)))) return()
    rv$studies_ver <- rv$studies_ver + 1L
    notify(sprintf(t("Unregistered %s"), id))
  })
  open_row <- function(d, answers = FALSE) {
    if (is.null(d)) return()
    # (answers typed in the AI tab's questions and not saved: they would be
    # gone with the study -- asked first, "Back" the button at hand)
    nq <- shiny::isolate(ai_unsaved())
    if (!answers && nq > 0L) {
      to_open(d)
      return(shiny::showModal(shiny::modalDialog(
        title = t("Answers to the AI's questions are not saved"),
        sprintf(t("%d answers typed in the AI tab (step 3) are not saved. Opening %s throws them away."), nq, d$study_id),
        footer = shiny::tagList(
          .btn("open_answers_go", t("Open without saving the answers"), class = "btn-outline-secondary"),
          shiny::tags$button(type = "button", class = "btn btn-primary", `data-bs-dismiss` = "modal",
                             id = "open_answers_back", t("Back"))))))
    }
    if (dirty()) {
      to_open(d)
      return(shiny::showModal(shiny::modalDialog(
        title = sprintf(t("%s has changes that are not saved"),
                        rv$study$meta$study_id),
        sprintf(t("Save them and open %s, or open it without saving them (they are kept as a draft: opening %s again offers them back)."),
                d$study_id, rv$study$meta$study_id),
        leaving_note(),
        footer = shiny::tagList(
          shiny::modalButton(t("Cancel")),
          .btn("open_discard", t("Open without saving"),
               class = "btn-outline-secondary"),
          .btn("open_save", t("Save and open"), class = "btn-primary")))))
    }
    leave_ask(function() open_now(d), leaving_study)
  }
  to_open <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$open_answers_go, {
    shiny::removeModal()
    open_row(to_open(), answers = TRUE)
  })
  shiny::observeEvent(input$open_save, {
    shiny::removeModal()
    do_save(then = function() open_now(to_open()), leaves = "open")
  })
  shiny::observeEvent(input$open_discard, {
    shiny::removeModal()
    guarded(.write_draft(current_study()))
    open_now(to_open())
  })
  open_now <- function(d) {
    if (is.null(d)) return()
    s <- guarded(try_study(open_study(d$study_id)))
    if (!is.null(s)) {
      set_study(s)
      notify(sprintf(t("Opened %s"), s$meta$study_id))
      note <- .old_codelists_note(s$path)
      if (!is.null(note)) notify(t(note), "warning")
      rv$studies_ver <- rv$studies_ver + 1L
      # (`then`: from the message of an AI send that ended, its result)
      if (identical(attr(d, "then"), "ai_job")) see_ai_job() else {
        session$sendCustomMessage("rp-opening", TRUE)
        bslib::nav_select("nav", "outputs")
      }
    }
  }
  see_ai_job <- function() {
    go("ai")
    bslib::nav_select("ai-step", "requests")
  }
  # an AI send seen from the whole app (6-6-1-18-1 to -4, ai_job_notice.R)
  if (.ai_drafts_on()) {
    open_study_now <- shiny::reactive(if (has_study()) rv$study$meta$study_id)
    ai_job_notice_server(
      input, session, t, open_id = open_study_now, jobs = session$userData$ai$api_jobs$jobs,
      known = function(id) id %in% c(open_study_now(), studies()$study_id),
      see = function(id) {
        if (identical(id, open_study_now())) return(see_ai_job())
        d <- studies()
        d <- d[d$study_id %in% id, , drop = FALSE][1L, ]
        attr(d, "then") <- "ai_job"
        open_row(d)
      })
  }
  shiny::observeEvent(input$open_study, open_row(selected_study()))
  shiny::observeEvent(input$open_study2, open_row(shown_study()))
  shiny::observeEvent(input$studies_dbl, {
    d <- studies()
    i <- .dt_row_shown(input$studies_dbl, input$studies_rows_current)
    if (!is.na(i) && i >= 1L && i <= nrow(d)) open_row(d[i, , drop = FALSE])
  })
  shiny::observeEvent(input$new_study, open_new_study("sample"))
  open_new_study <- function(from = "sample") {
    shiny::showModal(shiny::modalDialog(
      title = t("New study"),
      shiny::radioButtons(
        "ns_from", t("Start from"),
        {
          ch <- stats::setNames(
            c("sample", "ai_sample", "empty", "study"),
            c(t("The sample study: the finished study, with its data, SPEC and results (made at once)"),
              t("The sample for the AI tab: a study made from its TOC, shells, ADaM, ADaM spec and SAP, filled into the AI tab's step 1 (no answers)"),
              t("Start empty"),
              t("Copy another study (definition and data code)")))
          # the AI sample needs the AI tab and a tflspec that writes it
          if (!.ai_sample_ok()) ch <- ch[ch != "ai_sample"]
          # copying needs a study to copy from
          if (nrow(studies())) ch else ch[ch != "study"]
        },
        selected = from, width = "100%"),
      shiny::conditionalPanel(
        "input.ns_from == 'ai_sample'",
        shiny::p(class = "small text-muted",
                 t("Makes the study now (its TOC, shells and SAP in docs/, the ADaM in data/adam) and opens it in the AI tab's step 1 with them filled in."))),
      shiny::conditionalPanel(
        "input.ns_from == 'study'",
        shiny::selectInput("ns_src", t("Copy from"),
                           stats::setNames(studies()$study_id,
                                           studies()$study_id))),
      .new_study_series_ui(t),
      shiny::textInput("ns_id",
                       t("Study ID (the folder name: letters, digits . _ -)"),
                       value = switch(from, sample = next_sample_id(),
                                      ai_sample = next_sample_id("DMY-001"), "")),
      shiny::uiOutput("ns_id_check"),
      # (not for the AI sample: its study takes the ID alone)
      shiny::conditionalPanel(
        "input.ns_from != 'ai_sample'",
        shiny::tags$details(
          class = "mb-2",
          shiny::tags$summary(t("Details (optional)")),
          shiny::textInput("ns_title", t("Title"), width = "100%"),
          shiny::textInput("ns_compound", t("Compound")),
          shiny::textInput("ns_phase", t("Phase")),
          shiny::textAreaInput("ns_description", t("Description"), width = "100%")),
        shiny::tags$details(
          shiny::tags$summary(t("Where the study folder goes")),
          shiny::textInput("ns_root", t("Create the study folder in"),
                           value = studies_root(), width = "100%"))),
      footer = shiny::tagList(shiny::modalButton(t("Cancel")),
                              .btn("ns_ok", t("Create"),
                                   class = "btn-primary")),
      easyClose = TRUE))
  }
  # the ID is checked where it is typed, not in a message after Create
  ns_id_problem <- function(id) {
    id <- trimws(id %||% "")
    if (!nzchar(id)) return(t("Give the study an ID."))
    if (!grepl("^[A-Za-z0-9][A-Za-z0-9._-]*$", id)) {
      return(t("Use letters, digits, '.', '_' or '-' only (e.g. ABC-101)."))
    }
    if (id %in% studies()$study_id) return(t("A study with this ID is already registered."))
    root <- trimws(input$ns_root %||% "")
    # the place: never one the home is in, nor inside a study (#359)
    path <- tryCatch(.study_path(root, id), error = function(e) e)
    if (inherits(path, "error")) return(.error_text(path, t))
    if (nzchar(root) && dir.exists(path)) {
      return(sprintf(t("A folder %s is already there: choose another ID, or register that folder (Study > Register a folder)."),
                     path))
    }
    NULL
  }
  output$ns_id_check <- shiny::renderUI({
    msg <- ns_id_problem(input$ns_id)
    if (!is.null(msg)) shiny::div(class = "small text-danger mb-2", msg)
  })
  output$ns_series_copied <- shiny::renderUI({
    d <- studies()
    path <- d$path[match(shiny::req(input$ns_src), d$study_id)]
    if (!is.na(path)) .series_copied_input(path, t)
  })
  # the sample suggests its own ID; another choice leaves the field to you
  shiny::observeEvent(input$ns_from, {
    id <- trimws(input$ns_id %||% "")
    suggested <- !nzchar(id) || grepl("^(SAMPLE|DMY)-[0-9]+$", id)
    if (identical(input$ns_from, "sample") && suggested) {
      shiny::updateTextInput(session, "ns_id", value = next_sample_id())
    } else if (identical(input$ns_from, "ai_sample") && suggested) {
      shiny::updateTextInput(session, "ns_id", value = next_sample_id("DMY-001"))
    } else if (grepl("^(SAMPLE|DMY)-[0-9]+$", id)) {
      shiny::updateTextInput(session, "ns_id", value = "")
    }
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$ns_ok, {
    if (!is.null(msg <- ns_id_problem(input$ns_id))) {
      # (an empty ID: said as a missing field; another: its own reason)
      if (!nzchar(trimws(input$ns_id %||% ""))) {
        dlg_require(c(ns_id = t("Study ID (the folder name: letters, digits . _ -)")))
      } else {
        .dlg_say(session, "ns_id", msg = msg)
      }
      return()
    }
    if (dirty()) {
      return(notify(t("There are unsaved changes. Save first."), "warning"))
    }
    if (ai_unsaved_stop() || leave_stop(leaving_study)) return()
    # the AI sample: the study made at once from its materials
    # (tfl_ai_study_init) and opened; the AI tab's step 1 filled with them
    if (identical(input$ns_from, "ai_sample")) {
      id <- trimws(input$ns_id)
      root <- trimws(input$ns_root %||% "")
      made <- NULL
      shiny::withProgress(message = t("Making the study from the AI sample ..."), {
        made <- guarded(create_ai_sample_study(
          series = input$ns_series, root = if (nzchar(root)) root else studies_root(),
          study_id = id))
      })
      if (is.null(made)) return()
      shiny::removeModal()
      rv$studies_ver <- rv$studies_ver + 1L
      set_study(made$study)
      bslib::nav_select("nav", "ai")
      session$userData$ai$prefill(c(list(mode = "open", path = made$study$path), made$kit))
      return(notify(sprintf(t("Created %s from the AI sample; the AI tab's step 1 is filled in: press Read and check."),
                            id)))
    }
    blank <- function(v) if (is.null(v) || !nzchar(trimws(v))) NA else v
    s <- if (identical(input$ns_from, "sample")) {
      # the sample study under this ID: its SPEC and data, and the results of
      # its reports in place (seconds): nothing runs
      nz <- function(v) { v <- blank(v); if (is.na(v)) NULL else v }
      out <- NULL
      shiny::withProgress(
        message = t("Copying the sample study ..."),
        out <- guarded(suppressMessages(create_sample_study(
          root = trimws(input$ns_root), study_id = trimws(input$ns_id),
          title = nz(input$ns_title), compound = nz(input$ns_compound),
          phase = nz(input$ns_phase),
          description = nz(input$ns_description)))))
      out
    } else {
      # "empty": no reports, but the company's study defaults, analysis
      # sets and data catalog (create_study() with no planner)
      src <- if (identical(input$ns_from, "study")) guarded(try_study(open_study(input$ns_src)))
      if (identical(input$ns_from, "study") && is.null(src)) return(.use_study(rv$study$path))
      # (the series: the copied study's own copy, else the one chosen)
      ser <- .study_series_copy_of(src$planner)$series
      made <- guarded(create_study(
        trimws(input$ns_id), series = if (length(ser)) ser else if (is.null(src)) input$ns_series else input$ns_series_src,
        title = blank(input$ns_title), compound = blank(input$ns_compound),
        phase = blank(input$ns_phase),
        description = blank(input$ns_description), planner = src$planner,
        root = trimws(input$ns_root)))
      # (not made: the study open in the app keeps its code context, #680)
      if (is.null(made)) .use_study(rv$study$path)
      # a copy: how the study reads its TOC comes too (input/toc/profile.yml),
      # not the TOCs it took in (the copy's TOC is its own)
      if (!is.null(made) && !is.null(src)) toc_copy_profile(src, made)
      made
    }
    if (is.null(s)) return()
    shiny::removeModal()
    rv$studies_ver <- rv$studies_ver + 1L
    set_study(s)
    if (identical(input$ns_from, "sample")) rv$next_steps <- TRUE
    notify(sprintf(t("Created %s"), s$meta$study_id))
    # (what the study copied from has and the copy needs, until it is closed)
    for (m in switch(input$ns_from, study = .study_copy_left(src$planner, t),
                     empty = .home_setup_left(input$ns_series, t = t))) {
      notify(m, "warning", duration = Inf)
    }
    bslib::nav_select("nav", "outputs")
  })
  # -- the next steps, once: after the sample is made, where to look ------
  rv$next_steps <- FALSE
  steps_flag <- function() file.path(tflplanner_home(), "next_steps_seen")
  output$next_steps <- shiny::renderUI({
    if (!isTRUE(rv$next_steps) || file.exists(steps_flag())) return(NULL)
    ids <- output_ids(rv$p)
    ft <- ids[1L]
    step <- function(text, id, label) shiny::tags$li(
      class = "mb-1", text, " ",
      .btn(id, label, class = "btn-sm btn-outline-primary py-0"))
    shiny::div(
      class = "border rounded p-3 mb-3 bg-light",
      shiny::div(
        class = "d-flex justify-content-between align-items-start",
        shiny::h5(t("Next steps")),
        .btn("steps_close", t("Close"), class = "btn-sm btn-link")),
      shiny::tags$ol(
        class = "mb-0",
        if (!is.na(ft)) step(sprintf(t("Open %s: 3 content builds the table in words, with the table as it will print beside it."), ft),
                             "steps_table", t("Open it")),
        step(t("ARD: where the numbers come from (cards / cardx). A click on a row shows the analysis as a form."),
             "steps_ard", t("Go to ARD")),
        step(t("Runs: make the ARD and the reports in an official run."),
             "steps_runs", t("Go to Runs"))))
  })
  shiny::observeEvent(input$steps_close, {
    rv$next_steps <- FALSE
    try(writeLines(format(Sys.time()), steps_flag()), silent = TRUE)
  })
  shiny::observeEvent(input$steps_table, {
    ids <- output_ids(rv$p)
    ft <- ids[1L]
    shiny::updateSelectInput(session, "target", selected = ft)
    go("tables")
  })
  shiny::observeEvent(input$steps_ard, go("ard"))
  shiny::observeEvent(input$steps_runs, go("results"))

  shiny::observeEvent(input$std_defaults, {
    if (!has_study()) return()
    p2 <- guarded(add_standard_defaults(rv$p, rv$study$meta$study_id))
    if (is.null(p2)) return()
    added <- attr(p2, "added")
    if (!length(added)) {
      return(notify(t("The study has everything of the company standard already.")))
    }
    attr(p2, "added") <- NULL
    rv$p <- p2
    bump()
    notify(sprintf(t("Added from the company standard: %s (save to keep them)"),
                   paste(added, collapse = ", ")))
  })
  output$study_detail <- shiny::renderUI({
    s <- shown_study()
    if (is.null(s)) {
      return(shiny::p(class = "text-muted",
                      t("Choose a study in the list, or create one.")))
    }
    if (!shows_open()) {
      row <- function(k, v) shiny::tags$tr(
        shiny::tags$th(class = "pe-3 fw-normal text-muted", k),
        shiny::tags$td(v))
      na <- function(x) if (is.na(x) || !nzchar(x)) "-" else x
      return(shiny::tagList(
        shiny::tags$table(
          class = "small mb-2",
          row(t("Title"), na(s$title)),
          row(t("Compound"), na(s$compound)),
          row(t("Phase"), na(s$phase)),
          row(t("Description"), na(s$description)),
          row(t("Reports"), s$reports),
          row(t("ARD analyses"), s$analyses),
          row(t("Last saved"), na(s$saved)),
          row(t("Folder"), shiny::tagList(
            shiny::code(s$path),
            if (!s$folder) shiny::span(class = "text-danger ms-1",
                                       t("(not found)"))))),
        .btn("open_study2", t("Open this study"),
             class = "btn-sm btn-primary")))
    }
    rv$ver
    m <- shiny::isolate(rv$meta)
    r <- .forced_rounding(shiny::isolate(rv$p))
    v <- function(x) if (is.na(x)) "" else x
    shiny::tagList(
      shiny::p(shiny::strong(m$study_id), shiny::br(),
               shiny::span(class = "small text-muted", rv$study$path)),
      .study_section("study", t("The study"), open = TRUE,
      shiny::textInput(updateOn = "blur", "m_title", with_token(t("Title"), .study_field_token("title")), v(m$title), width = "100%"),
      shiny::div(class = "d-flex flex-wrap gap-2",
                 shiny::textInput(updateOn = "blur", "m_short_title", with_token(with_tip(
                   t("Short title"),
                   t("The title for a header or footer.")), .study_field_token("short_title")),
                   v(m$short_title)),
                 shiny::div(class = "shiny-input-container",
                   shiny::tags$label(class = "control-label",
                                     with_token(with_tip(t("Study ID"), t("The study's number: the folder's name and the header's. Set when the study is made; it cannot be changed here.")), .study_field_token("study_id"))),
                   shiny::tags$input(type = "text", class = "form-control",
                                     value = m$study_id, readonly = NA))),
      shiny::div(class = "d-flex gap-2",
                 shiny::textInput(updateOn = "blur", "m_compound", with_token(t("Compound"), .study_field_token("compound")), v(m$compound)),
                 shiny::textInput(updateOn = "blur", "m_phase", with_token(t("Phase"), .study_field_token("phase")), v(m$phase))),
      shiny::textAreaInput(updateOn = "blur", "m_description", with_token(t("Description"), .study_field_token("description")),
                           v(m$description), width = "100%")),
      .study_section("every", t("Every report"), open = TRUE,
      # (the study's rounding, forced on every report: options.yml
      # `rounding:`, canon 1.33 -- the builder's plan_digits() card shows it
      # locked)
      shiny::selectInput(
        "rounding",
        with_tip(t("Rounding (rounding)"),
                 t("The study's rounding, forced on every report and its ARD (spec/options.yml rounding:): a report's own rounding is not used.")),
        stats::setNames(c("r", "sas"),
                        t(c("r (half to even)", "sas (half away from zero)"))),
        selected = v(r)),
      # (chosen from ADSL's variables, or typed: written when chosen, not
      # at each letter)
      local({
        now <- v(.study_setting(shiny::isolate(rv$p), "treatment"))
        adsl <- tryCatch(names(.tpl_data_cols(rv$study$path, shiny::isolate(rv$p))[[tflspec::.subject_data()]]), error = function(e) character())
        shiny::selectizeInput(
          "study_treatment",
          with_tip(t("Treatment variable (settings.treatment)"),
                   t("The treatment variable suggested (shown in grey) for a template's by / group (study.yml settings: treatment:). A report always writes its own by; it is never filled in from here.")),
          choices = unique(c("", now, adsl)), selected = now,
          options = list(create = TRUE, placeholder = "TRT01A"))
      }),
      shiny::h6(with_tip(t("Every report's header"),
                         t("The study's words in every report's header: {COMPANY}, {ANALYSIS_TYPE}; {STUDY_ID} is the Study ID above. Set once here (the study's own tokens, study.yml); each report gives only its own (its label, title, population)."))),
      shiny::div(class = "d-flex flex-wrap gap-2",
        shiny::textInput(updateOn = "blur", "tok_COMPANY", with_token(t("Company"), "COMPANY"), v(study_token(rv$p, "COMPANY"))),
        shiny::textInput(updateOn = "blur", "tok_ANALYSIS_TYPE", with_token(t("Analysis"), "ANALYSIS_TYPE"),
                         v(study_token(rv$p, "ANALYSIS_TYPE")),
                         placeholder = "Final Analysis")),
      shiny::h6(with_tip(t("Every report's font"),
                         t("The font and size every report is written in, set once here: the study's look is its copy of its series (its standard template, as in step 4 page), and programs/study_setup.R says them as options(). Blank: rtfreporter's, Courier New 9 pt."))),
      shiny::div(class = "d-flex flex-wrap gap-2",
        shiny::textInput(updateOn = "blur", "pg_font",
                         with_tip(t("Font (font)"), t("A font for every script: Courier New. A font per script is written like this: latin = Times New Roman | east_asian = MS Mincho. Use it when the texts are in Japanese, and set the Font language field to east_asian = ja. Without it, the Japanese text is printed in a font Word chooses.")),
                         v(study_page_value(rv$p, "font")),
                         placeholder = "Courier New", width = "22em"),
        shiny::textInput(updateOn = "blur", "pg_font_lang",
                         with_tip(t("Font language (font_lang)"), t("The language of each script's font, written the same way. For the Font example (latin = Times New Roman | east_asian = MS Mincho), write east_asian = ja. Use it when the texts are in Japanese; without it, the Japanese text is printed in a font Word chooses. Other languages: zh-Hans, zh-Hant, ko. Blank: none.")),
                         v(study_page_value(rv$p, "font_lang")),
                         placeholder = "east_asian = ja", width = "13em"),
        shiny::textInput(updateOn = "blur", "pg_font_size", t("Font size, pt (font_size_half_points)"),
                         .points(study_page_value(rv$p, "font_size_half_points")),
                         placeholder = "9", width = "8em")),
      shiny::div(
        class = "d-flex flex-wrap gap-2 align-items-center mb-2",
        .btn("std_defaults", t("Fill in from the company standard (only what is missing)"),
             class = "btn-sm btn-outline-primary"),
        help_tip(t("For a study made without them: the study's tokens, the statistics' decimals, the report files' settings, populations and data catalog. Nothing already there is changed. The study's look (headers, footers, table look, font) is its copy of its series: change it in step 4 page.")))),
      # the study standard's plan_cells(), and the company standard's
      # items it differs in, copied one by one (#454)
      .study_section("cells", builder_label(.verb_meaning("plan_cells"), "plan_cells", "fn", lang),
                     shiny::div(class = "small text-muted mb-1", t("Study standard")),
                     shiny::uiOutput("std_cells_ui")))
  })
  output$std_cells_ui <- shiny::renderUI({
    shiny::req(shows_open())
    rv$p
    guarded(.cells_std_ui(rv$p, lang))
  })
  shiny::observeEvent(input$std_cells_copy, {
    if (!has_study()) return()
    keys <- input$std_cells_pick
    if (!length(keys)) return(notify(t("Tick the items to copy.")))
    sc <- .cells_company_apply(.cells_study(rv$p), keys)
    p2 <- guarded(.spec_set_study_cells(rv$p, sc))
    if (is.null(p2)) return()
    rv$p <- p2
    bump()
    notify(sprintf(t("Copied from the company standard: %s (save to keep them)"),
                   paste(keys, collapse = ", ")))
  })
  output$study_actions <- shiny::renderUI({
    shiny::req(shows_open())
    lay <- study_layout()
    # one group each: Export, Import, Restore -- a name and a ? (the long
    # text is the help), nothing between them that reads as another's note
    grp <- function(title, tip, ...) shiny::div(
      class = "border rounded px-2 pt-1 pb-2 mb-2",
      shiny::div(class = "small fw-bold mb-1", with_tip(title, tip)),
      ...)
    .study_section("files", with_tip(t("Files"), t("To edit the definition outside the app: export the files, edit the YAML files of the copy (rename it as you like), and import it back. Do not edit spec/ in place: if you do, the app asks before it takes the change in.")),
      shiny::tags$details(
        shiny::tags$summary(t("Folders")),
        shiny::tags$pre(class = "small", paste(
          sprintf("%-15s %s", paste0(lay, "/"),
                  .study_folder_notes(names(lay), t)),
          collapse = "\n"))),
      grp(t("Export"), t("A copy of spec/ and study.yml as a zip of YAML files: edit the files of the copy, rename it as you like, and bring it back with Import."),
        shiny::downloadButton("spec_files_zip", t("Export the definition files"),
                              class = "btn-sm")),
      grp(t("Import definition files"), t("Edit the YAML files of the exported copy, then choose it here: a screen shows which files differ, and only those you check are taken in; the files before are kept in spec/.backup. This is the study's definition, not the company standards."),
        shiny::fileInput(
          "spec_import", NULL, placeholder = t("(an edited copy: .yml, .json or the zip)"),
          multiple = TRUE, accept = c(if (.xlsx_import) ".xlsx", ".yml", ".yaml", ".json", ".zip"),
          width = "100%", buttonLabel = t("Browse..."))),
      grp(t("Restore from a backup"), t("Every import keeps the files as they were in spec/.backup/. Choose one to bring the study back to it (the study as it is now is kept first): the way to undo a wrong edit."),
        .btn("restore_open", t("Restore from a backup ..."),
             class = "btn-sm btn-outline-secondary")),
      shiny::div(class = "d-flex flex-wrap gap-2 align-items-center rp-upload mb-2",
                 .btn("ars_open", t("Export the analyses as CDISC ARS"),
                      class = "btn-sm btn-outline-secondary"),
                 shiny::downloadButton("study_zip",
                                       t("Download the study (zip)"),
                                       class = "btn-sm"),
                 shiny::checkboxInput("zip_data", t("with data"))),
      .btn("study_folder", t("Open the study folder")))
  })
  for (k in c("title", "short_title", "compound", "phase", "description")) local({
    key <- k
    shiny::observeEvent(input[[paste0("m_", key)]], {
      v <- trimws(input[[paste0("m_", key)]])
      v <- if (nzchar(v)) v else NA_character_
      if (!identical(rv$meta[[key]], v)) rv$meta[[key]] <- v
    }, ignoreInit = TRUE)
  })
  for (k in .study_token_names) local({
    key <- k
    shiny::observeEvent(input[[paste0("tok_", key)]], {
      v <- trimws(input[[paste0("tok_", key)]])
      now <- study_token(rv$p, key)
      if (!identical(if (is.na(now)) "" else now, v)) {
        rv$p <- set_study_token(rv$p, key, v)
      }
    }, ignoreInit = TRUE)
  })
  shiny::observeEvent(input$pg_font, {
    v <- trimws(input$pg_font)
    now <- study_page_value(rv$p, "font")
    if (!identical(if (is.na(now)) "" else now, v)) {
      # (the study's copy of its series takes it: the Page tab's study edit)
      p2 <- guarded(set_study_page_value(rv$p, "font", v))
      if (!is.null(p2)) rv$p <- p2
    }
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$pg_font_lang, {
    v <- trimws(input$pg_font_lang)
    now <- study_page_value(rv$p, "font_lang")
    if (!identical(if (is.na(now)) "" else now, v)) {
      p2 <- guarded(set_study_page_value(rv$p, "font_lang", v))
      if (!is.null(p2)) rv$p <- p2
    }
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$pg_font_size, {
    v <- trimws(input$pg_font_size)
    hp <- if (nzchar(v)) .half_points(v) else NA_character_
    if (nzchar(v) && is.na(hp)) {
      return(notify(t("The size is a number of points (9, 10 ...)."), "warning"))
    }
    if (!identical(study_page_value(rv$p, "font_size_half_points"), hp)) {
      p2 <- guarded(set_study_page_value(rv$p, "font_size_half_points", hp))
      if (!is.null(p2)) rv$p <- p2
    }
  }, ignoreInit = TRUE)
  # the study's rounding: options.yml's `rounding:`
  shiny::observeEvent(input$rounding, {
    v <- input$rounding
    if (!nzchar(v) || identical(.forced_rounding(rv$p), v)) return()
    p2 <- guarded(.spec_set_rounding(rv$p, v))
    if (!is.null(p2)) rv$p <- p2
  }, ignoreInit = TRUE)
  # the treatment variable: study.yml's settings: treatment: (blank: none)
  shiny::observeEvent(input$study_treatment, {
    v <- trimws(input$study_treatment)
    v <- if (nzchar(v)) v else NA_character_
    if (!identical(.study_setting(rv$p, "treatment"), v)) {
      p2 <- guarded(.spec_set_study_value(rv$p, c("settings", "treatment"), v))
      if (!is.null(p2)) rv$p <- p2
    }
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$study_folder, .open_folder(rv$study$path))
  # Export: a copy of the definition files to edit; Import: an edited copy
  # back, checked in a temporary folder first, taken in file by file
  output$spec_files_zip <- shiny::downloadHandler(
    filename = function() paste0(rv$study$meta$study_id, "_definition_",
                                 format(Sys.time(), "%Y%m%d-%H%M"), ".zip"),
    content = function(file) export_spec_files(rv$study$meta$study_id, file))
  # a choice of the import dialog: the file, what changed in a few words, and
  # opened, every place with its whole text before and after
  import_choice <- function(i, pv) {
    d <- pv$changes[[pv$parts[i]]]
    val <- function(v) if (is.na(v)) shiny::span(class = "text-muted", t("none")) else v
    shiny::tagList(
      shiny::strong(pv$labels[i]),
      if (!NROW(d)) shiny::div(class = "small", pv$summary[i]) else shiny::tags$details(
        class = "small",
        shiny::tags$summary(pv$summary[i]),
        shiny::tags$table(
          class = "table table-sm mb-1",
          shiny::tags$thead(shiny::tags$tr(lapply(c(t("Place"), t("In the study"), t("In the copy")), shiny::tags$th))),
          shiny::tags$tbody(lapply(seq_len(nrow(d)), function(k) shiny::tags$tr(
            shiny::tags$td(d$place[k]), shiny::tags$td(val(d$before[k])), shiny::tags$td(val(d$after[k]))))))))
  }
  # the dialog that follows an import (or a restore): what differs, the
  # files to take in
  show_import_modal <- function(pv, names) {
    if (!pv$ok) {
      return(shiny::showModal(shiny::modalDialog(
        title = sprintf(t("The files cannot be imported: %s"), names),
        shiny::p(t("Nothing was changed. Fix the copy and import it again.")),
        spec_problems_table(pv$problems),
        size = "l", easyClose = TRUE, footer = shiny::modalButton(t("Close")))))
    }
    if (!length(pv$parts)) {
      return(notify(paste(c(sprintf(t("%s is the same as the study's definition: nothing to import."), names),
                            pv$problems$message), collapse = " ")))
    }
    shiny::showModal(shiny::modalDialog(
      title = sprintf(if (!is.null(rv$import$backup)) t("Restore a backup: %s") else t("Import definition files: %s"), names),
      # which file was read, and as which of the study's
      shiny::p(class = "small mb-1",
               if (!is.null(rv$import$backup)) t("The backup was read. Choose the files to bring back.") else
                 t("The chosen files were read. Choose the files to take in.")),
      if (is.null(rv$import$backup)) shiny::p(class = "small text-muted mb-2",
               sprintf(t("Read as %s."), paste(pv$files, collapse = ", "))),
      shiny::checkboxGroupInput("import_parts", t("Files that differ (take in the ones checked)"),
                                choiceValues = pv$parts, choiceNames = lapply(seq_along(pv$parts), import_choice, pv = pv),
                                selected = pv$parts, width = "100%"),
      shiny::p(class = "small",
               t("A file checked is replaced whole by the copy's version; a file not checked stays as the study has it.")),
      if (length(pv$outputs)) shiny::p(class = "small",
        paste0(t("Reports"), ": ", paste(pv$outputs, collapse = ", "))),
      if (!is.null(pv$problems) && nrow(pv$problems)) shiny::tagList(
        shiny::p(class = "small text-warning", t("Warnings (the import is not stopped by them):")),
        spec_problems_table(pv$problems)),
      shiny::p(class = "small text-muted",
               t("Before anything changes, the study's files as they are now are kept in spec/.backup/<date>-<time>/; then the study is saved. Cancel changes nothing.")),
      size = "l", easyClose = FALSE,
      footer = shiny::tagList(
        shiny::modalButton(t("Cancel")),
        .btn("import_ok", t("Import the files checked"), class = "btn-primary"))))
  }
  shiny::observeEvent(input$spec_import, {
    shiny::req(has_study())
    f <- input$spec_import
    # an import saves the study: unsaved changes would go in with it
    if (isTRUE(dirty())) {
      return(notify(t("There are unsaved changes. Save first, then choose the file again."), "warning"))
    }
    if (leave_stop(leaving_study)) return()
    # (the import from Excel is off: a workbook stops here, in one sentence)
    if (!.xlsx_import && any(.is_workbook(f$name))) {
      return(notify(t("The import from Excel is not available: edit the YAML files or the app."), "warning"))
    }
    dir <- tempfile("import")
    dir.create(dir)
    tmp <- file.path(dir, f$name)
    file.copy(f$datapath, tmp)
    src <- if (length(tmp) == 1L) tmp else dir
    pv <- guarded(try_study(preview_spec_import(rv$study$meta$study_id, src)))
    if (is.null(pv)) return()
    names <- paste(f$name, collapse = ", ")
    rv$import <- list(path = src, preview = pv, names = names)
    show_import_modal(pv, names)
  })
  shiny::observeEvent(input$restore_open, {
    shiny::req(has_study())
    b <- list_spec_backups(rv$study$meta$study_id)
    if (!nrow(b)) {
      return(notify(t("There is no backup yet: an import keeps the files as they were.")))
    }
    shiny::showModal(shiny::modalDialog(
      title = t("Restore from a backup"),
      shiny::selectInput("restore_pick", t("Backup (the files as they were before an import)"),
                         stats::setNames(b$name, sprintf("%s (%d)",
                           format(b$time, "%Y-%m-%d %H:%M:%S"), b$files)),
                         width = "100%"),
      shiny::p(class = "small text-muted",
               t("Next you see what would change; nothing is taken in until you choose.")),
      footer = shiny::tagList(shiny::modalButton(t("Cancel")),
                              .btn("restore_show", t("Show what would change"),
                                   class = "btn-primary"))))
  })
  shiny::observeEvent(input$restore_show, {
    shiny::req(has_study())
    if (!dlg_require(c(restore_pick = t("Backup (the files as they were before an import)")))) return()
    id <- rv$study$meta$study_id
    pv <- guarded(try_study(preview_spec_backup(id, input$restore_pick)))
    if (is.null(pv)) return()
    rv$import <- list(path = NULL, preview = pv, backup = input$restore_pick,
                      names = input$restore_pick)
    shiny::removeModal()
    show_import_modal(pv, input$restore_pick)
  })
  shiny::observeEvent(input$import_ok, {
    im <- rv$import
    shiny::req(has_study(), !is.null(im))
    parts <- input$import_parts
    if (!length(parts)) return(notify(t("Check a file to import"), "warning"))
    if (isTRUE(dirty())) {
      return(notify(t("There are unsaved changes. Save first."), "warning"))
    }
    if (leave_stop(leaving_study)) return()
    shiny::removeModal()
    s <- guarded(try_study(if (!is.null(im$backup)) {
      restore_spec_backup(rv$study$meta$study_id, im$backup, parts = parts)
    } else import_spec_files(rv$study$meta$study_id, im$path, parts = parts)))
    rv$import <- NULL
    if (is.null(s)) return()
    say_save_notes(s$path)
    rv$study <- s
    rv$saved <- s$planner
    rv$meta <- rv$saved_meta <- s$meta[.study_fields()]
    backup <- sub(paste0("^", s$path, "/"), "", s$backup)
    rv$spec <- list(status = "imported", parts = parts, outputs = s$spec$outputs,
                    from = im$names, backup = backup)
    rv$status_ver <- rv$status_ver + 1L
    rv$ard_ver <- rv$ard_ver + 1L
    rv$studies_ver <- rv$studies_ver + 1L
    take_planner(rv$saved)
    notify(sprintf(t("Imported: %s. The files before are in %s."),
                   paste(.part_labels(parts), collapse = ", "), backup))
  })
  # -- CDISC ARS: a dialog with the checks, then the files ----------------
  # built once when the dialog opens and again when the profile changes;
  # both downloads write what is shown
  ars_built <- shiny::reactiveVal(NULL)
  ars_build_now <- function(profile) {
    b <- guarded(.ars_build(current_study(), profile))
    ars_built(b)
    b
  }
  shiny::observeEvent(input$ars_open, {
    shiny::req(has_study())
    if (!nrow(rv$p$ard$analyses)) {
      return(notify(t("The study has no analyses in its ARD definition."), "warning"))
    }
    if (is.null(ars_build_now("cdisc"))) return()
    shiny::showModal(shiny::modalDialog(
      title = sprintf(t("CDISC ARS: %s"), rv$study$meta$study_id),
      shiny::radioButtons("ars_profile", NULL, inline = TRUE,
                          choiceNames = c(t("CDISC (to exchange)"),
                                          t("siera (to run with siera)")),
                          choiceValues = c("cdisc", "siera")),
      shiny::uiOutput("ars_summary"),
      size = "l", easyClose = TRUE,
      footer = shiny::tagList(
        # the three the same size: modalButton() has no class of its own
        shiny::tags$button(type = "button", class = "btn btn-sm btn-default",
                           `data-dismiss` = "modal", `data-bs-dismiss` = "modal",
                           t("Close")),
        shiny::downloadButton("ars_json", t("JSON only"), class = "btn-sm"),
        shiny::downloadButton("ars_zip", t("JSON, Excel and the checks (zip)"),
                              class = "btn-sm btn-primary"))))
  })
  shiny::observeEvent(input$ars_profile, {
    b <- ars_built()
    if (!is.null(b) && !identical(b$profile, input$ars_profile)) {
      ars_build_now(input$ars_profile)
    }
  }, ignoreInit = TRUE)
  output$ars_summary <- shiny::renderUI({
    b <- ars_built()
    shiny::req(b)
    .ars_summary_ui(b, t)
  })
  shiny::observeEvent(input$ars_goto, {
    b <- ars_built()
    i <- suppressWarnings(as.integer(input$ars_goto))
    shiny::req(b, !is.na(i), i >= 1L, i <= nrow(b$problems))
    shiny::removeModal()
    review_jump(.ars_jump_row(b$problems[i, ]))
  })
  ars_file <- function(ext) paste0(rv$study$meta$study_id, "_ars",
                                   if (identical(input$ars_profile, "siera")) "_siera", ext)
  output$ars_json <- shiny::downloadHandler(
    filename = function() ars_file(".json"),
    content = function(file) {
      d <- tempfile("ars")
      f <- .ars_write(ars_built(), d, parts = "json")
      file.copy(f[["json"]], file, overwrite = TRUE)
    })
  output$ars_zip <- shiny::downloadHandler(
    filename = function() ars_file(".zip"),
    content = function(file) {
      d <- tempfile("ars")
      .ars_write(ars_built(), d)
      zip::zipr(file, list.files(d, full.names = TRUE))
    })
  output$study_zip <- shiny::downloadHandler(
    filename = function() paste0(rv$study$meta$study_id, ".zip"),
    content = function(file) {
      export_study_zip(rv$study, file, data = isTRUE(input$zip_data))
    })

  # -- the report chosen in the sidebar --------------------------------
  # (the page's word: the server's own choice, report_choose(), is over)
  shiny::observeEvent(input$target, {
    if (!input$target %in% c("", tgt_sent()$was)) tgt_sent(NULL)
  }, priority = 200)
  # The list is drawn again at every change of the study (rv$ver).  It says
  # which report is chosen only when the server chooses one itself -- the
  # first fill (the start report), a report added or copied (rv$want, the
  # page's news tgt_pick()), or when the page's choice is no longer in the
  # list; otherwise the page keeps its own choice: what the server read of it
  # (input$target) can be behind a pick still on its way, and sent back it
  # replaced the pick (#1064, #1469).  A list that reads as the last one sent
  # is not sent; another one goes without a choice, and the page sets it
  # keeping its own (.target_choices_js).
  tgt_last <- new.env()
  shiny::observe({
    rv$ver
    p <- shiny::isolate(rv$p)
    ids <- if (is.null(p)) character() else output_ids(p)
    pick <- shiny::isolate(tgt_pick())
    cur <- pick %||% shiny::isolate(input$target)
    ch <- if (is.null(p)) c("-" = .no_rows) else
      c(if (!length(ids)) c("-" = .no_rows), stats::setNames(list(
        stats::setNames(ids, ids), .default_rows), c(t("Reports"), t("Study standard"))))
    vals <- c(ids, .default_rows, if (!length(ids)) .no_rows)
    want <- shiny::isolate(rv$want)
    rv$want <- NULL
    # (a study just opened that has no report: nothing chosen)
    if (length(want) && is.na(want) && !length(ids)) want <- .no_rows
    server_chose <- (length(want) && !is.na(want) && want %in% vals) || !is.null(pick)
    if (!server_chose && !is.null(tgt_last$ch) && !is.null(cur) && cur %in% vals) {
      if (!identical(ch, tgt_last$ch)) session$sendCustomMessage("rp-target-choices", .target_choices_msg(ch))
      tgt_last$ch <- ch
      return()
    }
    sel <- if (length(want) && !is.na(want) && want %in% vals) want else
      if (!is.null(cur) && cur %in% vals) cur else
        if (length(ids)) ids[1L] else .no_rows
    tgt_last$ch <- ch
    shiny::updateSelectInput(session, "target", choices = ch, selected = sel)
  })
  # the Template series card (R/srv_series.R)
  .srv_part(.srv_series, environment())
  .srv_keep(environment())
}

# The body of an error notification: the message as text that can be
# selected, and a button that copies exactly that text (the script is
# .error_note_js, in the page header of app_ui()).
.error_note_ui <- function(msg, t = identity) {
  shiny::tagList(
    shiny::div(class = "tp-error-text", msg),
    shiny::tags$button(
      type = "button", class = "btn btn-sm btn-outline-secondary tp-copy-error",
      `data-copied` = t("Copied"), t("Copy the message")))
}

.error_note_css <- "
.tp-error-text { white-space: pre-wrap; user-select: text; max-height: 40vh;
  overflow-y: auto; margin-bottom: 6px; word-break: break-word; }
"

.error_note_js <- "
$(document).on('click', '.tp-copy-error', function() {
  var btn = this;
  var txt = $(btn).siblings('.tp-error-text').text();
  var done = function() {
    var old = btn.getAttribute('data-label') || btn.textContent;
    btn.setAttribute('data-label', old);
    btn.textContent = btn.getAttribute('data-copied');
    setTimeout(function() { btn.textContent = old; }, 1500);
  };
  var fallback = function() {
    var ta = document.createElement('textarea');
    ta.value = txt;
    ta.style.position = 'fixed';
    ta.style.opacity = '0';
    document.body.appendChild(ta);
    ta.select();
    try { document.execCommand('copy'); done(); } catch (e) {}
    document.body.removeChild(ta);
  };
  if (navigator.clipboard && window.isSecureContext) {
    navigator.clipboard.writeText(txt).then(done, fallback);
  } else {
    fallback();
  }
});
"

# The report list as the page sets it (.target_choices_js): the groups
# (label, values and their labels), from the choices of updateSelectInput()
# -- a plain vector (no study: one row) is one group of no label
.target_choices_msg <- function(ch) {
  grp <- function(label, v) list(label = label, values = I(unname(as.character(v))),
                                 labels = I(names(v) %||% unname(as.character(v))))
  if (is.list(ch)) {
    unname(Map(grp, names(ch), ch))
  } else {
    list(grp(NA_character_, ch))
  }
}

# The page's half: new options for the report select, its own choice kept and
# nothing sent to the server (silent: no change event, so no "nothing
# chosen" in between)
.target_choices_js <- paste(
  "Shiny.addCustomMessageHandler('rp-target-choices', function(groups) {",
  "  var el = document.getElementById('target'), s = el && el.selectize;",
  "  if (!s) return;",
  "  var cur = s.getValue();",
  "  s.clear(true); s.clearOptions(true); s.clearOptionGroups();",
  "  groups.forEach(function(g) {",
  "    var gid = g.label === null ? null : String(g.label);",
  "    if (gid !== null) s.addOptionGroup(gid, {label: gid, value: gid});",
  "    g.values.forEach(function(v, i) {",
  "      var o = {value: v, label: g.labels[i]}; if (gid !== null) o.optgroup = gid; s.addOption(o); }); });",
  "  s.refreshOptions(false);",
  "  if (cur && s.options[cur]) s.setValue(cur, true);",
  "});", sep = "\n")
