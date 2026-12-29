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
    marks_memo$rows <- .report_marks_next(shiny::isolate(current_study()), ver = rv$status_ver,
                                          was = marks_memo$rows)
    d <- marks_memo$rows$d
    mark_clock$n <- mark_clock$n + 1
    attr(d, "seq") <- mark_clock$n
    d
  })
  # Made ahead while the study's list is on the screen, a few reports at a
  # time, the page answering between: Make a report opened ends what is left
  marks_ahead <- function(dir) {
    if (session$isClosed() || !identical(shiny::isolate(rv$study$path), dir)) return(invisible(NULL))
    if (shiny::isolate(reports_seen())) return(runs_look_ahead(dir))
    marks_memo$rows <- .report_marks_next(shiny::isolate(current_study()), ver = shiny::isolate(rv$status_ver),
                                          was = marks_memo$rows, secs = 0.1)
    later::later(function() if (length(marks_memo$rows$todo)) marks_ahead(dir) else runs_look_ahead(dir), 0.05)
    invisible(NULL)
  }
  # The rows as the list at the left (and the Check tab's) shows them: a moment after an edit or a
  # save, when what was edited is on the screen (every report's row is worked
  # out again for them).  At once when a study is opened or its reports are
  # others (one added, renamed, taken out).  Option tflplanner.list_late: the
  # pause in ms; 0, in the tests, for none
  list_late_ms <- getOption("tflplanner.list_late",
                            if (identical(Sys.getenv("TESTTHAT"), "true")) 0 else 500)
  list_ids <- p_part(function(p) p$outputs$output_id)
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
  # -- the review (#288) -----------------------------------------------------
  # One review the whole app reads: the Check tab, the report head's
  # counts, the picker's numbers, the analyses' badge.  The light one --
  # the definition, the catalogs, the facts of the data kept from the last
  # read, no file read -- made when a study is opened, 2 s after edits
  # pause, after a save or an ARD made; "Check with the data too" reads the
  # files whose facts are stale, "Check as the programs read it" adds the
  # deep check's rows (kept while the definition is the one checked).
  review_ver <- shiny::reactiveVal(0L)
  review_deep <- shiny::reactiveVal(NULL)
  review_p <- shiny::debounce(shiny::reactive(rv$p), 2000)
  # (not in the session's first flush: the page is drawn first, the
  # review's counts come a moment later -- #440, the first render)
  review_go <- shiny::reactiveVal(FALSE)
  session$onFlushed(function() if (!session$isClosed()) review_go(TRUE), once = TRUE)
  # (nor while the Study tab is the only one seen: nothing on it shows the
  # review, and a big study's review takes seconds at the start.  Made once
  # another tab is opened, and kept from then on; with no tabs -- a session
  # without the page -- as before)
  # ... and then in the server's next turn, not in the one that draws the
  # tab: the report list is there and usable first, its counts "..." till
  # the review is made (8-7-7, 2: nothing on the list needs them)
  review_seen <- shiny::reactiveVal(FALSE)
  review_wait <- shiny::reactiveVal(FALSE)
  shiny::observe({
    if (review_seen()) return()
    nav <- input$nav
    if (is.null(nav)) return(review_seen(TRUE))
    if (identical(nav, "study") || shiny::isolate(review_wait())) return()
    review_wait(TRUE)
    session$onFlushed(function() if (!session$isClosed()) review_seen(TRUE), once = TRUE)
  })
  # (nor while a report is being opened: the last review is kept till it
  # is drawn -- tpl_mode_send(), review_src())
  review_hold <- shiny::reactiveVal(FALSE)
  review_last <- new.env()
  shiny::observe({
    if (!review_hold()) return()
    shiny::invalidateLater(8000)
    if (!is.null(review_last$held) && difftime(Sys.time(), review_last$held, units = "secs") > 7) {
      review_last$held <- NULL
      review_hold(FALSE)
    } else if (is.null(review_last$held)) review_last$held <- Sys.time()
  })
  # (in the app, made in an R process of its own, the session's worker
  # (R/review_bg.R): an edit does not wait for the review, the last rows
  # are kept till the new ones come -- 8-7-7-1, #1203.  In a session with no
  # app -- the tests -- made here, as before)
  review_bg <- if (.review_bg_on()) .review_bg_new()
  if (!is.null(review_bg)) session$onSessionEnded(function() .review_bg_stop(review_bg))
  review_bg_wait <- shiny::reactiveVal(FALSE)
  session$userData$review_waiting <- function() shiny::isolate(review_bg_wait())
  # the worker's rows taken last: list(path = the study's folder, r = the
  # rows) (a reactiveVal: rows the same as before draw nothing again)
  review_rows <- shiny::reactiveVal(NULL)
  review_made <- function(res) {
    if (!is.null(res$error)) message("tflplanner: the review: ", res$error)
    review_rows(list(path = res$path, r = res$rows))
    check_base(res)
  }
  # the Check tab's list (4-2-1-2-1, -3): made when the user asks for it by
  # its buttons, and kept with its time until asked
  # again; opening the tab starts nothing.  The review's rows as they were
  # then (`check_was`), and what tflspec's check would stop on (R/check_bg.R),
  # a report at a time after them; a report's last rows stay till it is
  # checked again.  An edit while it runs: it goes on with the study as it is
  # now.  The marks at the reports are the review's own, made as before
  check_ask <- shiny::reactiveVal(0L)
  check_was <- shiny::reactiveVal(NULL)
  check_rows <- shiny::reactiveVal(NULL)
  check_left <- shiny::reactiveVal(NULL)
  check_wait <- shiny::reactiveVal(FALSE)
  check_job <- new.env()
  check_job$asked <- 0L
  check_job$kept <- new.env(parent = emptyenv())
  check_take <- function(x) {
    check_rows(list(path = x$path, r = x$rows, places = x$places))
    check_left(if (x$left > 0L) c(done = x$total - x$left, total = x$total))
  }
  # the review's rows of the study a check was asked for
  check_base <- function(res) {
    if (is.null(check_job$n) || res$n < check_job$n) return()
    check_job$n <- NULL
    check_was(list(path = res$path, p = check_job$p, r = res$rows, at = Sys.time()))
  }
  # the study sent to the worker: `s` as it is, checked too when `check`
  check_send <- function(s, check) {
    first <- if (check) list(first = shiny::isolate(input$target))
    sent <- if (!is.null(review_bg)) {
      tryCatch(.review_bg_send(review_bg, s, lang, check = first), error = function(e) NULL)
    }
    if (check) {
      check_job$n <- sent %||% 0L
      check_job$p <- s$planner
      check_job$path <- s$path
    }
    if (!is.null(sent)) {
      review_bg_wait(TRUE)
      check_wait(check)
      return()
    }
    # (no worker, or no process could be started: made here)
    job <- list(n = 0L, study = s, lang = lang, home = tflplanner_home(), options = list(),
                check = first)
    res <- .review_bg_job(job)
    if (!is.null(review_bg)) review_made(res)
    if (check) {
      check_base(res)
      .check_bg_run(job, check_job$kept, made = attr(res$rows, "facts_made") %||% NA,
                    give = check_take)
    }
  }
  check_press <- function() {
    check_peek(NULL)
    shiny::isolate(check_ask(check_ask() + 1L))
    if (is.null(review_bg)) check_send(shiny::isolate(current_study()), TRUE)
  }
  shiny::observe({
    if (!check_wait()) return()
    shiny::invalidateLater(500)
    x <- .check_bg_take(review_bg)
    if (is.null(x)) {
      # (the worker has ended: no more rows come)
      if (!.review_bg_alive(review_bg)) {
        check_wait(FALSE)
        check_left(NULL)
      }
      return()
    }
    check_take(x)
    if (x$left == 0L && x$n >= review_bg$n) check_wait(FALSE)
  })
  # the study sent to the worker when what the review reads has changed, or
  # a check is asked for
  shiny::observe({
    if (is.null(review_bg) || !has_study() || !review_go() || !review_seen() ||
        review_hold()) return()
    ask <- list(review_p(), review_ver(), rv$status_ver, rv$ard_ver, study_open(), check_ask())
    if (identical(ask, review_bg$ask)) return()
    review_bg$ask <- ask
    s <- shiny::isolate(current_study())
    # (one still running goes on, in the same study)
    going <- shiny::isolate(check_wait()) && identical(check_job$path, s$path)
    if (!going) check_left(NULL)
    check <- going || check_ask() > check_job$asked
    check_job$asked <- check_ask()
    check_send(s, check)
  })
  # ... and its rows taken as they come: looked for 4 times a second while
  # it makes them, not otherwise
  shiny::observe({
    if (!review_bg_wait()) return()
    shiny::invalidateLater(250)
    res <- .review_bg_take(review_bg)
    if (is.null(res)) return()
    review_made(res)
    if (!.review_bg_pending(review_bg)) review_bg_wait(FALSE)
  })
  # What the review is made from, said when it is another: the worker's
  # newest rows (an edit alone draws nothing again), or in a session without
  # one what study_review() reads.  While a report is being opened it stays
  # what it was, and the end of that is no change
  review_src <- .changed_only(function() {
    if (!has_study() || !review_go() || !review_seen()) return(NULL)
    if (review_hold()) return(shiny::isolate(review_src()))
    c(if (!is.null(review_bg)) list(rows = review_rows()) else
        list(review_p(), review_ver(), rv$status_ver, rv$ard_ver),
      list(study_open(), spec = rv$spec, deep = review_deep()))
  })
  review_light <- function(src, s) {
    if (!is.null(review_bg)) return(if (identical(src$rows$path, s$path)) src$rows$r)
    tryCatch(study_review(s, data = "cached", ard = TRUE, lang = lang),
             error = function(e) {
               message("tflplanner: the review: ", conditionMessage(e))
               NULL
             })
  }
  review_now <- shiny::reactive({
    src <- review_src()
    if (is.null(src)) return(NULL)
    s <- shiny::isolate(current_study())
    r <- review_light(src, s)
    if (is.null(r)) return(NULL)
    dp <- src$deep
    .review_with(r, list(.check_files(src$spec, s$planner$outputs$output_id, lang),
                         if (!is.null(dp) && identical(dp$p, s$planner)) dp$rows))
  })
  session$userData$review_now <- review_now
  # the last check of this study, as the Check tab lists it (NULL: none yet)
  check_last <- shiny::reactive({
    was <- check_was()
    study_open()
    if (is.null(was) || !has_study()) return(NULL)
    s <- shiny::isolate(current_study())
    if (!identical(was$path, s$path)) return(NULL)
    dp <- review_deep()
    ck <- check_rows()
    if (!identical(ck$path, was$path)) ck <- NULL
    .review_with(was$r, list(.check_files(rv$spec, was$p$outputs$output_id, lang),
                             if (!is.null(dp) && identical(dp$p, was$p)) dp$rows, ck$r),
                 ck$places)
  })
  # ... and what the tab lists: a report whose count was clicked has the items
  # that count is of -- the review's, known already; nothing is checked -- and
  # the last check's own, till a check is asked for
  check_peek <- shiny::reactiveVal(NULL)
  check_now <- shiny::reactive({
    r <- check_last()
    id <- check_peek()
    if (is.null(id)) return(r)
    now <- review_now()
    if (is.null(now)) return(r)
    now <- now[now$output_id %in% id, , drop = FALSE]
    if (is.null(r)) return(now)
    ck <- .review_place(check_rows()$r)
    old <- r[!r$output_id %in% id | .review_place(r) %in% ck, , drop = FALSE]
    .review_with(r[0L, , drop = FALSE], list(.check_drop_same(now, ck), old))
  })
  session$userData$check_now <- check_now
  # ... when it was, whether the study has changed since, whether one runs
  check_state <- shiny::reactive({
    if (!has_study()) return(NULL)
    none <- is.null(check_last())
    review_p()
    list(at = if (!none) check_was()$at,
         changed = !none && !identical(check_was()$p, shiny::isolate(rv$p)),
         running = check_wait(), left = check_left())
  })
  session$userData$check_state <- check_state
  review_counts <- shiny::reactive({
    if (review_wait() && !review_seen()) return(.review_counts_waiting())
    r <- review_now()
    # (the worker making the study's first rows: "..." too)
    if (is.null(r) && !is.null(review_bg) && review_bg_wait()) return(.review_counts_waiting())
    if (is.null(r) || !nrow(r)) NULL else .review_counts(r)
  })
  # a row of the review, gone to: the report chosen, its page, the tabs,
  # the inputs (an analysis, an analysis data, a code list, a figure's
  # piece) and the grid's row flashed (R/review_ui.R)
  # (called from the Check tab's module: run in the app's own session, so
  # the tabs it chooses are the app's, not ids inside the module)
  review_jump <- function(row) shiny::withReactiveDomain(session, {
    id <- row$output_id
    if (!is.na(id) && id %in% rv$p$outputs$output_id) {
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
    "review", review = check_now, state = check_state, rows = list_rows,
    jump = review_jump,
    run_light = check_press,
    run_data = function() {
      s <- current_study()
      n <- max(1L, nrow(rv$p$ard$datasets))
      shiny::withProgress(message = t("Reading the data for the check"), value = 0, {
        guarded(review_facts(s, progress = function(d)
          shiny::incProgress(1 / n, detail = d)))
      })
      review_ver(review_ver() + 1L)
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
      review_ver(review_ver() + 1L)
      check_press()
    },
    lang = lang)
  # the report head's counts: to the Check tab, that report and level, its
  # items there at once (check_now())
  shiny::observeEvent(input$review_goto, {
    g <- input$review_goto
    bslib::nav_select("nav", "review")
    review_mod$set_filter(g$id, g$level)
    check_peek(g$id)
  })

  # (the list marks the report shown: while the study's unsaved changes
  # are asked about, the one still open, not the one clicked -- current()
  # is that report; a row that is no report, the study defaults or every
  # row, as chosen)
  report_picker_server(
    "rp", list_rows, now = shiny::reactive(current() %||% input$target),
    pick = function(v) shiny::updateSelectInput(session, "target", selected = v),
    fixed = stats::setNames(list(t("Study standard"), t("ALL (every row)")),
                            c(.default_rows, .all_rows)),
    lang = lang,
    counts = review_counts, marks = run_marks, again = shiny::reactive(rp_again()))
  # the report list's and the runs' search: DT's own, on a hidden column
  # of the normalized text (the rows keep their numbers)
  shiny::observeEvent(input$outputs_q, .report_dt_set_search(session, "outputs", input$outputs_q))
  shiny::observeEvent(input$status_q, .report_dt_set_search(session, "status", input$status_q))
  target <- shiny::reactive(.target_value(input$target))
  current_now <- shiny::reactive({
    # (a report the server has just chosen -- added, copied -- is the one
    # before the page says so: tgt_sent, #440)
    tg0 <- target()
    tg <- tgt_pick() %||% tg0
    if (!is.null(rv$p) && !is.na(tg) && nzchar(tg) &&
        tg %in% rv$p$outputs$output_id) tg else NULL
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
    if (is.null(old) || is.null(v) || identical(v, old)) return(FALSE)
    unsaved <- isTRUE(shiny::isolate(dirty()))
    lost <- length(shiny::isolate(leaving_loses())) > 0L
    if (!(unsaved || lost) || !is.null(tgt_pick())) return(FALSE)
    if (!identical(shiny::isolate(target()), v)) return(FALSE)
    # (asked already: the question stays until it is answered)
    if (identical(switch_to$v, v)) return(TRUE)
    switch_to$v <- v
    switch_to$from <- old
    if (!unsaved) {
      # (a column being made alone: nothing of the study to save or discard)
      leave_modal(.btn("switch_leave", t("Open without saving"), class = "btn-outline-danger"),
                  cancel = .btn("switch_cancel", t("Cancel"), class = "btn-default"))
      return(TRUE)
    }
    shiny::showModal(shiny::modalDialog(
      title = sprintf(t("%s has changes that are not saved"), shiny::isolate(rv$study$meta$study_id)),
      shiny::p(sprintf(t("Save them before opening %s, or discard them (every unsaved change of the study goes)."), v)),
      leaving_note(),
      footer = shiny::tagList(
        .btn("switch_cancel", t("Cancel"), class = "btn-default"),
        .btn("switch_discard", t("Discard changes"), class = "btn-outline-danger"),
        .btn("switch_save", t("Save"), class = "btn-primary")),
      easyClose = FALSE))
    TRUE
  }
  switch_done <- function(go_on) {
    v <- switch_to$v
    from <- switch_to$from
    switch_to$v <- switch_to$from <- NULL
    if (is.null(v)) return()
    if (go_on) {
      adata_drv$drop()
      return(current(v))
    }
    shiny::updateSelectInput(session, "target", selected = from)
    # (the folded chooser says the report it was given: back to the open one)
    rp_again(shiny::isolate(rp_again()) + 1L)
  }
  shiny::observeEvent(input$switch_cancel, {
    shiny::removeModal()
    switch_done(FALSE)
  })
  shiny::observeEvent(input$switch_leave, {
    shiny::removeModal()
    switch_done(TRUE)
  })
  shiny::observeEvent(input$switch_discard, {
    shiny::removeModal()
    discard_now()
    switch_done(TRUE)
  })
  # (a save that could not be made says why in its own dialog: the report
  # stays)
  shiny::observeEvent(input$switch_save, {
    shiny::removeModal()
    switch_done(isTRUE(do_save()))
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
  # before the cards are drawn, again when the study's copies change)
  shiny::observe({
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
  report_kind <- shiny::reactive({
    id <- current()
    if (is.null(id)) "" else report_info(rv$p, id)$type
  })
  output$report_kind <- shiny::renderText(report_kind())
  shiny::outputOptions(output, "report_kind", suspendWhenHidden = FALSE)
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
  # server opens it, reaches input$nav a round trip later (`to_make`)
  to_make <- shiny::reactiveVal(FALSE)
  shiny::observeEvent(input$nav, to_make(FALSE), priority = 100)
  on_list <- shiny::reactive(!to_make() && identical(input$nav %||% "outputs", "outputs"))
  # a page: its top tab, and for a report's, its step (and the step's tab)
  go <- function(where) {
    # (`adata`: the analysis data, step 1; `data` is the Data tab's name)
    step <- switch(where, adata = "data", ard = "ard",
                   tables = , lf = , content = "content",
                   report_spec = "page", NULL)
    if (is.null(step)) {
      to_make(FALSE)
      return(bslib::nav_select("nav", where))
    }
    if (!identical(shiny::isolate(input$nav), "make")) to_make(TRUE)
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
