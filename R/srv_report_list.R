# app_server(): report list -- moved from R/app.R as it was.  Run in
# app_server()'s environment (.srv_part()); what it makes is copied back
# there for the parts after it (.srv_keep()).
.srv_report_list <- function() {
  # the list to choose a report from: searched, by section, by state
  # (the marks a run in the background changed come as run_marks(), put in
  # place: the list is not drawn again for them; `seq` says which is newer)
  mark_clock <- new.env()
  mark_clock$n <- 0
  # the rows as made last, with what they were made from (R/report_marks.R):
  # an edit of one report works out that report's alone.  Not a reactive: a
  # run ending must not draw the list again (#9184), but a list drawn for
  # another reason has the runs as they are.
  marks_memo <- new.env()
  # (the marks hash every report's ARD inputs: seconds for a big study.  The
  # list is on Make a report and Review: made when one of them is opened,
  # and from then on.  With no tabs -- a session without the page -- at once)
  reports_seen <- shiny::reactiveVal(FALSE)
  shiny::observe({
    if (reports_seen()) return()
    nav <- input$nav
    if (is.null(nav) || nav %in% c("make", "review")) reports_seen(TRUE)
  })
  # (another study opened from a tab without the list: none again)
  shiny::observeEvent(study_open(), {
    if (!is.null(input$nav) && !input$nav %in% c("make", "review")) reports_seen(FALSE)
  }, priority = 100)
  # (an edit's bump of the status is no change outside: .status_edited())
  outside <- function() rv$status_ver - (shiny::isolate(rv$status_edits) %||% 0L)
  picker_rows <- shiny::reactive({
    rv$ver
    rv$status_ver
    # what the list shows changed (not a table's cell, say)
    p_list()
    seen <- reports_seen()
    p <- shiny::isolate(rv$p)
    if (is.null(p) || !has_study()) return(.report_rows(new_planner()))
    shiny::req(seen)
    # the ARD's state and the runs' from the latest official runs, read from
    # their files
    # (study_status() writes every program again: slow for a big study)
    # (the rows of the reports an edit changed alone, R/report_marks.R)
    marks_memo$rows <- .report_marks_next(shiny::isolate(current_study()), ver = outside(),
                                          was = marks_memo$rows)
    d <- marks_memo$rows$d
    mark_clock$n <- mark_clock$n + 1
    attr(d, "seq") <- mark_clock$n
    d
  })
  # Made ahead behind the study's list (behind_run()), a few reports at a
  # time: Make a report opened ends what is left.  TRUE: none left
  marks_ahead <- function() {
    if (shiny::isolate(reports_seen())) return(TRUE)
    marks_memo$rows <- .report_marks_next(shiny::isolate(current_study()), ver = shiny::isolate(outside()),
                                          was = marks_memo$rows, secs = 0.1)
    !length(marks_memo$rows$todo)
  }
  # The rows as the list at the left (and the Check tab's) shows them: a moment after an edit or a
  # save, when what was edited is on the screen (every report's row is worked
  # out again for them).  At once when a study is opened or its reports are
  # others (one added, renamed, taken out).  Option tflplanner.list_late: the
  # pause in ms; 0, in the tests, for none
  list_late_ms <- getOption("tflplanner.list_late",
                            if (identical(Sys.getenv("TESTTHAT"), "true")) 0 else 500)
  list_ids <- p_part(function(p) output_ids(p))
  list_edit <- shiny::reactive({
    p_list()
    list(rv$ver, rv$status_ver)
  })
  list_edit_late <- if (list_late_ms > 0) shiny::debounce(list_edit, list_late_ms)
  list_rows <- if (is.null(list_edit_late)) picker_rows else shiny::reactive({
    list_edit_late()
    reports_seen()
    study_open()
    list_ids()
    has_study()
    shiny::isolate(picker_rows())
  })
  run_marks <- shiny::reactiveVal(NULL)
  # -- the check (#288) ------------------------------------------------------
  # One check the whole app reads: the Check tab, the report head's and the
  # list's counts.  Made when the user asks for it by the tab's buttons and by
  # nothing else -- no opening, switch, edit or save starts one -- and kept with
  # its time until asked again (4-2-1-2-1, -3).  Its rows are study_review()'s
  # (the definition, the catalogs, the facts of the data kept from the last
  # read, no file read), then what tflspec's check would stop on, a report at a
  # time (R/check_bg.R).  "Check with the data too" reads the files whose facts
  # are stale first; "Check as the programs read it" adds the deep check's rows
  # (kept while the definition is the one checked).
  review_deep <- shiny::reactiveVal(NULL)
  # (in the app, made in an R process of its own, the session's worker
  # (R/review_bg.R), started at the first check: nothing on the screen waits
  # for it, 8-7-7-1.  In a session with no app -- the tests -- made here)
  review_bg <- if (.review_bg_on()) .review_bg_new()
  if (!is.null(review_bg)) session$onSessionEnded(function() .review_bg_stop(review_bg))
  # the study as it was when checked, with study_review()'s rows; the reports
  # checked so far with their rows; how many; does it run
  check_was <- shiny::reactiveVal(NULL)
  check_rows <- shiny::reactiveVal(NULL)
  check_left <- shiny::reactiveVal(NULL)
  check_wait <- shiny::reactiveVal(FALSE)
  check_job <- new.env()
  check_job$kept <- new.env(parent = emptyenv())
  # (study_review()'s rows are shown with the first reports' own: those of the
  # check before stand till then)
  check_show <- function() {
    if (is.null(check_job$next_was)) return()
    check_was(check_job$next_was)
    check_job$next_was <- NULL
    check_rows(NULL)
  }
  check_base <- function(res) {
    if (!is.null(res$error)) message("tflplanner: the review: ", res$error)
    s <- check_job$study
    if (is.null(res$rows) || !identical(res$path, s$path)) return()
    check_job$next_was <- list(path = s$path, p = s$planner, reads = .check_reads(s), r = res$rows, at = Sys.time(),
                               stamps = if (.review_read_data(res$rows)) .data_stamps(s))
  }
  check_take <- function(x) {
    check_show()
    check_rows(x[c("path", "rows", "places", "done")])
    check_left(if (x$left > 0L) c(done = x$total - x$left, total = x$total))
  }
  check_end <- function() {
    check_show()
    check_wait(FALSE)
    check_left(NULL)
  }
  check_press <- function() {
    if (!shiny::isolate(has_study())) return()
    s <- shiny::isolate(current_study())
    check_job$study <- s
    check_job$next_was <- NULL
    check_left(NULL)
    first <- list(first = shiny::isolate(input$target))
    if (!is.null(review_bg)) {
      sent <- tryCatch(.review_bg_send(review_bg, s, lang, check = first), error = function(e) {
        message("tflplanner: the check is made in the session, its process could not be started: ", conditionMessage(e))
        NULL
      })
      check_job$n <- sent
      if (!is.null(sent)) return(check_wait(TRUE))
    }
    job <- list(n = 0L, study = s, lang = lang, home = tflplanner_home(), options = list(), check = first)
    res <- .review_bg_job(job)
    check_base(res)
    .check_bg_run(job, check_job$kept, made = attr(res$rows, "facts_made") %||% NA, give = check_take)
    check_end()
  }
  # the worker's rows taken as they come, looked for while it makes them
  shiny::observe({
    if (!check_wait()) return()
    shiny::invalidateLater(250)
    # (before the look: what it gave and then ended is taken)
    ended <- !.review_bg_alive(review_bg)
    res <- .review_bg_take(review_bg)
    if (!is.null(res) && res$n >= check_job$n) check_base(res)
    x <- .check_bg_take(review_bg)
    if (!is.null(x) && x$n >= check_job$n) {
      check_take(x)
      if (x$left == 0L) return(check_end())
    }
    if (ended) check_end()
  })
  # (another study opened: its check is not asked for)
  shiny::observeEvent(study_open(), {
    if (!check_wait() || identical(check_job$study$path, rv$study$path)) return()
    .review_bg_stop(review_bg)
    review_bg$got <- review_bg$n
    check_job$next_was <- NULL
    check_end()
  }, ignoreInit = TRUE)
  # the last check of this study, as the Check tab lists it (NULL: none yet)
  check_last <- shiny::reactive({
    was <- check_was()
    study_open()
    if (is.null(was) || !has_study()) return(NULL)
    s <- shiny::isolate(current_study())
    if (!identical(was$path, s$path)) return(NULL)
    dp <- review_deep()
    ck <- check_rows()
    ids <- output_ids(was$p)
    # (while it runs, a row the check may say in its own words waits for its
    # report: no row on the screen goes)
    wait <- if (!is.null(check_left())) setdiff(ids, ck$done)
    .review_with(was$r, list(.check_files(rv$spec, ids, lang),
                         if (!is.null(dp) && identical(dp$p, was$p)) dp$rows, ck$rows),
                 ck$places, wait)
  })
  session$userData$check_now <- check_last
  # ... when it was, whether the study has changed since, whether one runs
  check_state <- shiny::reactive({
    if (!has_study()) return(NULL)
    none <- is.null(check_last())
    list(at = if (!none) check_was()$at,
         changed = !none && !identical(check_was()$p, rv$p),
         running = check_wait(), left = check_left())
  })
  session$userData$check_state <- check_state
  # The counts of the reports checked that are as they were then, a row each
  # (0 too): one with no row is not known -- not checked, or changed since, it
  # or what it reads of the study or (a check with the data) a data file --
  # and said so, never as nothing found.  The files are looked at when the
  # user does something, not by the clock
  review_counts <- shiny::reactive({
    r <- check_last()
    if (is.null(r)) return(NULL)
    was <- check_was()
    input$nav
    input$target
    rv$p
    rv$meta
    s <- shiny::isolate(current_study())
    ids <- if (is.null(was$stamps) || identical(was$stamps, .data_stamps(s))) {
      .check_unchanged(was$reads, .check_reads(s), check_rows()$done)
    } else character()
    .review_counts(r, ids)
  })
  session$userData$review_counts <- review_counts
  # What the review's rules say of the definition of report `id` as it is now,
  # for the report's own forms: worked out where it is read, for that report
  # alone, and kept while what it is made from is the same
  report_review_kept <- new.env(parent = emptyenv())
  report_review <- function(id) {
    study_open()
    p_ard()
    check_was()
    if (!has_study()) return(NULL)
    .review_of_report(shiny::isolate(current_study()), id, lang, report_review_kept)
  }
  # a row of the review, gone to: the report chosen, its page, the tabs,
  # the inputs (an analysis, an analysis data, a code list, a figure's
  # piece) and the grid's row flashed (R/review_ui.R)
  # (called from the Check tab's module: run in the app's own session, so
  # the tabs it chooses are the app's, not ids inside the module)
  review_jump <- function(row) shiny::withReactiveDomain(session, {
    id <- row$output_id
    if (!is.na(id) && id %in% output_ids(rv$p)) {
      shiny::updateSelectInput(session, "target", selected = id)
    }
    tg <- .review_target(row, rv$p)
    if (!is.null(tg$go)) go(tg$go)
    for (n in names(tg$nav)) bslib::nav_select(n, tg$nav[[n]])
    msg <- list(inputs = tg$inputs, grid = tg$grid, keycols = as.list(tg$keycols),
                key = tg$key, field = tg$field,
                row_index = if (is.na(tg$row_index)) NULL else tg$row_index)
    session$onFlushed(function() session$sendCustomMessage("review-focus", msg),
                      once = TRUE)
  })
  session$userData$review_jump <- review_jump
  review_mod <- review_server(
    "review", review = check_last, state = check_state, counts = review_counts, rows = list_rows,
    jump = review_jump,
    run_light = check_press,
    run_data = function() {
      s <- current_study()
      n <- max(1L, nrow(.study_rows(rv$p, "datasets")))
      shiny::withProgress(message = t("Reading the data for the check"), value = 0, {
        guarded(review_facts(s, progress = function(d)
          shiny::incProgress(1 / n, detail = d)))
      })
      check_press()
    },
    run_deep = function() {
      p <- rv$p
      rows <- NULL
      shiny::withProgress(message = t("Reading the definition as the programs do"), {
        rows <- guarded(.rule_p01(rv$study$path))
      })
      rows <- .review_language(rows %||% .review_bind(list()), lang)
      review_deep(list(p = p, rows = rows))
      if (!nrow(rows)) notify(t("The definition reads without errors")) else
        notify(t("The definition has errors (see the Check tab)"), "error")
      check_press()
    },
    lang = lang)
  # a count of the head or the list: to the Check tab, that report's items of
  # the last check (of one level, or all)
  shiny::observeEvent(input$review_goto, {
    g <- input$review_goto
    bslib::nav_select("nav", "review")
    review_mod$set_filter(g$id, g$level %||% names(.review_level_words))
  })

  # (the list marks the report shown: while the study's unsaved changes
  # are asked about, the one still open, not the one clicked -- current()
  # is that report; the study standard's row is no report, as chosen)
  report_picker_server(
    "rp", list_rows, now = shiny::reactive(current() %||% input$target),
    pick = function(v) shiny::updateSelectInput(session, "target", selected = v),
    fixed = stats::setNames(list(t("Study standard")), .default_rows),
    lang = lang,
    counts = review_counts, goto = "review_goto", marks = run_marks, again = shiny::reactive(rp_again()))
  # the report list's and the runs' search: DT's own, on a hidden column
  # of the normalized text (the rows keep their numbers)
  shiny::observeEvent(input$outputs_q, .report_dt_set_search(session, "outputs", input$outputs_q))
  shiny::observeEvent(input$status_q, .report_dt_set_search(session, "status", input$status_q))
  # (the one the server has just chosen comes before what the page still says)
  target <- shiny::reactive(.target_value(tgt_pick() %||% input$target))
  current_now <- shiny::reactive({
    tg <- target()
    ids <- output_ids(rv$p)
    if (is.na(tg) || !nzchar(tg) || !length(ids)) return(NULL)
    if (tg %in% ids) return(tg)
    # (the one the page has is gone -- deleted, discarded: the first, as the
    # chooser is told; one with rows but not on the report list is no report)
    if (!tg %in% output_ids(rv$p)) ids[1L]
  })
  # The report chosen, passed on only when it changes.  It reads rv$p (is
  # the report still there?), which every edit writes: as a reactive, each
  # edit invalidated everything drawn for the report -- the table builder's
  # form among them, redrawn (closed, the text lost) while being typed in.
  current <- shiny::reactiveVal(NULL)
  # (for shiny::testServer())
  session$userData$current <- current
  shiny::observe({
    v <- current_now()
    if (!identical(v, shiny::isolate(current()))) .waiting_take(session)
    if (!switch_ask(v)) current(v)
  }, priority = 100)
  # (a form's value counts only for what the form was shown for)
  .form_subject_server(session, list(
    report = function() paste0(rv$study$meta$study_id, "|", current() %||% input$target),
    study = function() rv$study$meta$study_id %||% ""), t)
  .settle_server(session)
  # Another report chosen while the study has unsaved changes: asked first
  # -- Save (then open it), Discard (every unsaved change, then open it) or
  # Cancel (stay on this one).  The forms apply their edits at once, so the
  # changes are the study's, not the report's form's; they are kept while
  # moving between reports only when the question is answered so.  Not
  # asked when the server chose the report (added, copied) or the report
  # went away.
  switch_to <- new.env(parent = emptyenv())
  rp_again <- shiny::reactiveVal(0L)
  switch_ask <- function(v) {
    old <- shiny::isolate(current())
    if (!is.null(switch_to$v) && identical(v, old)) {
      # (back to the open one while asked about another: nothing to ask)
      switch_to$v <- switch_to$from <- NULL
      shiny::removeModal()
    }
    if (is.null(old) || is.null(v) || identical(v, old)) return(FALSE)
    unsaved <- isTRUE(shiny::isolate(dirty()))
    lost <- length(shiny::isolate(leaving_loses())) > 0L
    if (!(unsaved || lost) || !is.null(shiny::isolate(tgt_pick()))) return(FALSE)
    if (!identical(shiny::isolate(target()), v)) return(FALSE)
    # (the save for it was refused, and that question is open: it stays)
    if (isTRUE(save_next$asked)) return(TRUE)
    # (asked already: the question stays until it is answered)
    if (identical(switch_to$v, v)) return(TRUE)
    switch_to$v <- v
    switch_to$from <- old
    switch_to$n <- (switch_to$n %||% 0L) + 1L
    # (each answer says which question it was given to)
    answer <- function(id, label, class) {
      .btn(id, label, class = class, onclick = sprintf("Shiny.setInputValue('switch_n', %d);", switch_to$n))
    }
    if (!unsaved) {
      # (a column being made alone: nothing of the study to save or discard)
      leave_modal(answer("switch_leave", t("Open without saving"), "btn-outline-danger"),
                  cancel = answer("switch_cancel", t("Cancel"), "btn-default"))
      return(TRUE)
    }
    shiny::showModal(shiny::modalDialog(
      title = sprintf(t("%s has changes that are not saved"), shiny::isolate(rv$study$meta$study_id)),
      shiny::p(sprintf(t("Save them before opening %s, or discard them (every unsaved change of the study goes)."), v)),
      leaving_note(),
      footer = shiny::tagList(
        answer("switch_cancel", t("Cancel"), "btn-default"),
        answer("switch_discard", t("Discard changes"), "btn-outline-danger"),
        answer("switch_save", t("Save"), "btn-primary")),
      easyClose = FALSE))
    TRUE
  }
  # (an answer to a question another has taken the place of is none: the one
  # asked now stays, and nothing is saved, discarded or opened)
  switch_mine <- function() is.null(input$switch_n) || input$switch_n == switch_to$n
  switch_done <- function(go_on) {
    v <- switch_to$v
    from <- switch_to$from
    switch_to$v <- switch_to$from <- NULL
    if (is.null(v)) return()
    if (go_on) {
      typed_drop()
      return(current(v))
    }
    shiny::updateSelectInput(session, "target", selected = from)
    # (the folded chooser says the report it was given: back to the open one)
    rp_again(shiny::isolate(rp_again()) + 1L)
  }
  shiny::observeEvent(input$switch_cancel, {
    shiny::req(switch_mine())
    shiny::removeModal()
    switch_done(FALSE)
  })
  shiny::observeEvent(input$switch_leave, {
    shiny::req(switch_mine())
    shiny::removeModal()
    switch_done(TRUE)
  })
  shiny::observeEvent(input$switch_discard, {
    shiny::req(switch_mine())
    shiny::removeModal()
    discard_now()
    switch_done(TRUE)
  })
  # (a save that could not be made says why in its own dialog: the report
  # stays; asked there and answered "Save as it is", the other one is opened)
  shiny::observeEvent(input$switch_save, {
    shiny::req(switch_mine())
    shiny::removeModal()
    v <- switch_to$v
    if (!do_save(leaves = "open", then = function() {
      switch_to$v <- v
      shiny::updateSelectInput(session, "target", selected = v)
      switch_done(TRUE)
    })) switch_done(FALSE)
  })
  # (another report chosen: a new table only drawn, nothing changed, is
  # put back as it was)
  shiny::observeEvent(current(), {
    if (is.null(held$p)) return()
    if (identical(rv$p, held$p)) rv$p <- held$before
    held$p <- held$before <- NULL
  }, ignoreInit = TRUE)
  # (the report's cards in its scope: a function of its template's series
  # has a card as tflspec's have, tflspec#1096 -- .cards_scope_set(); set
  # before the cards are drawn, again when the study's copies change; while
  # Make a report is not shown no card is drawn, tpl_step_open())
  shiny::observe({
    if (!on_make()) return()
    id <- current()
    tpl_copies_ver()
    dir <- rv$study$path
    sp <- shiny::isolate(rv$p)$spec
    o <- if (!is.null(id)) sp$outputs[[id]]
    # (the study's spec when it knows its folder: the report is resolved
    # once, with its copy of the series; else the folder)
    st <- if (inherits(sp$study, "tfl_study_spec") && !is.null(sp$study$dir)) sp$study else dir
    .cards_scope_set(o, st)
  }, priority = 50)
  session$onSessionEnded(function() .cards_scope_set(NULL))

  # -- where the user is ---------------------------------------------------
  # A report's screens are the Reports tab's sub-tabs (the list, its
  # content by its kind, its page, its code); the logic knows them by the
  # pages they were: tables / lf / content, report_spec (page).
  # (told only when it is another kind: an edit does not draw the kind's
  # editor again under what is being typed)
  report_kind <- .changed_only(function() {
    id <- current()
    if (is.null(id)) "" else report_info(rv$p, id)$type
  })
  output$report_kind <- shiny::renderText(report_kind())
  shiny::outputOptions(output, "report_kind", suspendWhenHidden = FALSE)
  # (the open study has no report, and the study standard's or every row was
  # not chosen: Make a report says so and shows no step)
  output$no_reports <- shiny::renderText({
    p_list()
    none <- has_study() && !NROW(shiny::isolate(rv$p)$outputs)
    if (none && !identical(input$target %||% .no_rows, .default_rows)) "yes" else ""
  })
  shiny::outputOptions(output, "no_reports", suspendWhenHidden = FALSE)
  page <- shiny::reactive({
    nav <- input$nav %||% ""
    if (!identical(nav, "make")) return(nav)
    switch(input$step %||% "data",
      # (the analysis data and the ARD: both were the first step's page)
      data = "ard",
      ard = "ard",
      content = switch(report_kind(), table = "tables", listing = "lf",
                       figure = "content", "outputs"),
      page = if (identical(input$page_right, "code")) "code" else "report_spec",
      "outputs")
  })
  # Whether the report list's page is the one shown: the builder, once the
  # server opens it, reaches input$nav a round trip later (`to_make`: the step
  # it opens there)
  to_make <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$nav, to_make(NULL), priority = 100)
  on_list <- shiny::reactive(is.null(to_make()) && identical(input$nav %||% "outputs", "outputs"))
  # ... and whether Make a report is (with no tabs, a session without the
  # page: as if it were)
  on_make <- shiny::reactive(!is.null(to_make()) || is.null(input$nav) || identical(input$nav, "make"))
  # a page: its top tab, and for a report's, its step (and the step's tab)
  go <- function(where) {
    # (`adata`: the analysis data, step 1)
    step <- switch(where, adata = "data", ard = "ard",
                   tables = , lf = , content = "content",
                   report_spec = "page", NULL)
    if (is.null(step)) {
      to_make(NULL)
      return(bslib::nav_select("nav", where))
    }
    if (!identical(shiny::isolate(input$nav), "make")) to_make(step)
    bslib::nav_select("nav", "make")
    bslib::nav_select("step", step)
    if (identical(step, "page")) bslib::nav_select("page_right", "spec")
  }
  # The report chosen in the list: where its kind is made, as buttons
  output$report_moves <- shiny::renderUI({
    id <- current()
    moves <- .type_moves[[report_kind()]]
    if (is.null(id) || !length(moves)) return(NULL)
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-center my-2",
      shiny::span(class = "small text-muted",
                  sprintf(t("%s (%s):"), id, t(.type_labels[[report_kind()]]))),
      lapply(names(moves), function(to) shiny::tags$button(
        type = "button", class = "btn btn-sm btn-outline-primary",
        onclick = sprintf("Shiny.setInputValue('report_move', '%s', {priority: 'event'})", to),
        t(moves[[to]]))))
  })
  shiny::observeEvent(input$report_move, go(input$report_move))
  # the tabs this kind of report has nothing on, faded (still clickable)
  shiny::observe({
    k <- report_kind()
    idle <- .type_idle_tabs[[k]] %||% character()
    src <- if (identical(k, "figure") && !is.null(current())) .fig_ard_source(rv$p, current())
    if (!is.null(src) && src$kind != "none") idle <- setdiff(idle, "ard")
    # (a template listing: its analysis step has the template's arguments)
    tpl <- !is.null(current()) && !is.null(.tpl_of(rv$p, current()))
    if (tpl) idle <- setdiff(idle, "ard")
    session$sendCustomMessage("rp-idle-tabs", as.list(idle))
    # a code SPEC listing has no ARD: its tab is shut, and says why
    shut <- identical(k, "listing") && !tpl
    session$sendCustomMessage("rp-step-disable", list(
      step = "ard", disabled = shut,
      title = if (shut) t("A listing has no ARD") else ""))
    # the ARD definition: a figure's only when it has its own analyses
    session$sendCustomMessage("rp-ard-def", !identical(k, "figure") ||
                                identical(src$kind, "own"))
  })
  output$ard_kind_note <- shiny::renderUI({
    k <- report_kind()
    if (identical(k, "figure") && !is.null(current())) {
      none <- identical(.fig_ard_source(rv$p, current())$kind, "none")
      return(shiny::tagList(
        if (none) shiny::p(class = "text-muted small mb-1", t("No ARD for this figure (optional)")),
        fig_ard_ui(current())))
    }
    # a report whose ARD was taken in: its analyses here are not used
    f <- if (!is.null(current())) .ard_import_of(rv$p, current())
    if (!is.null(f)) {
      own <- nrow(ard_rows(rv$p, "analyses", current())) > 0L
      imp_ver()
      log <- ard_imports(rv$study)
      out <- identical(log$state[match(f, log$file)], "removed")
      return(shiny::div(
        class = paste("alert py-1 small d-flex flex-wrap gap-2 align-items-center",
                      if (out) "alert-danger" else "alert-warning"),
        shiny::span(sprintf(if (out) t("%s uses an ARD that was taken out (%s): take it in again, or go back to its own ARD definition.") else
          t("%s uses an ARD taken in (%s): the analyses here are not used for it."),
                            current(), f)),
        if (own) .btn("imp_compare_cur", t("Compare"), class = "btn-sm btn-outline-secondary py-0")))
    }
    if (!k %in% names(.type_idle_tabs) || !"ard" %in% .type_idle_tabs[[k]]) {
      return(NULL)
    }
    shiny::div(class = "alert alert-info py-1 small", t("A listing has no ARD"))
  })
  .srv_keep(environment())
}
