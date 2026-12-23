# app_server(): report list -- moved from R/app.R as it was.  Run in
# app_server()'s environment (.srv_part()); what it makes is copied back
# there for the parts after it (.srv_keep()).
.srv_report_list <- function() {
  # the list to choose a report from: searched, by section, by state
  # (the marks a run in the background changed come as run_marks(), put in
  # place: the list is not drawn again for them; `seq` says which is newer)
  mark_clock <- new.env()
  mark_clock$n <- 0
  # the ARD's state from the latest official runs: worked out again when
  # the ARD's definition, the study's files or the runs changed, not at each
  # edit of a title or a listing (the list is drawn again for those).  Not a
  # reactive: a run ending must not draw the list again (#9184), but a list
  # drawn for another reason has the runs as they are.
  run_ard_memo <- new.env()
  run_ard_state <- function() {
    s <- shiny::isolate(current_study())
    p <- shiny::isolate(rv$p)
    key <- list(s$path, .run_index_stamp(s$path), shiny::isolate(rv$status_ver),
                p$ard, p$sheets$codelists, p$setup, p$study)
    if (!is.null(run_ard_memo$key) && identical(run_ard_memo$key, key)) return(run_ard_memo$st)
    st <- tryCatch(ard_status(s, from = "run"), error = function(e) NULL)
    run_ard_memo$key <- key
    run_ard_memo$st <- st
    st
  }
  # (it hashes every report's ARD inputs: seconds for a big study.  Worked
  # out once a tab that shows the marks is opened -- the report list, Make
  # a report, Review -- and from then on; till then the rows have the runs'
  # marks only.  With no tabs -- a session without the page -- as before)
  reports_seen <- shiny::reactiveVal(FALSE)
  shiny::observe({
    if (reports_seen()) return()
    nav <- input$nav
    if (is.null(nav) || nav %in% c("outputs", "make", "review")) reports_seen(TRUE)
  })
  picker_rows <- shiny::reactive({
    rv$ver
    rv$status_ver
    # what the list shows changed (not a table's cell, say)
    p_list()
    seen <- reports_seen()
    p <- shiny::isolate(rv$p)
    if (is.null(p) || !has_study()) return(.report_rows(new_planner()))
    # the ARD's state and the runs' from the latest official runs, read from
    # their files
    # (study_status() writes every program again: slow for a big study)
    d <- .report_rows(p, if (seen) run_ard_state(),
                      tryCatch(.report_run_light(shiny::isolate(current_study())),
                               error = function(e) NULL))
    mark_clock$n <- mark_clock$n + 1
    attr(d, "seq") <- mark_clock$n
    d
  })
  # The rows as the list at the left (and the Review tab's) shows them: a moment after an edit or a
  # save, when what was edited is on the screen (every report's row is worked
  # out again for them).  At once when a study is opened or its reports are
  # others (one added, renamed, taken out).  Option tflplanner.list_late: the
  # pause in ms; 0, in the tests, for none
  list_late_ms <- getOption("tflplanner.list_late",
                            if (identical(Sys.getenv("TESTTHAT"), "true")) 0 else 500)
  list_ids <- p_part(function(p) p$outputs$output_id)
  list_edit <- shiny::reactive({
    p_list()
    list(rv$ver, rv$status_ver, reports_seen())
  })
  list_edit_late <- if (list_late_ms > 0) shiny::debounce(list_edit, list_late_ms)
  list_rows <- if (is.null(list_edit_late)) picker_rows else shiny::reactive({
    list_edit_late()
    study_open()
    list_ids()
    has_study()
    shiny::isolate(picker_rows())
  })
  run_marks <- shiny::reactiveVal(NULL)
  # -- the review (#288) -----------------------------------------------------
  # One review the whole app reads: the Review tab, the report head's
  # counts, the picker's numbers, the analyses' badge.  The light one --
  # the definition, the catalogs, the facts of the data kept from the last
  # read, no file read -- made when a study is opened, 2 s after edits
  # pause, after a save or an ARD made; "Review with the data" reads the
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
  # is drawn -- tpl_mode_send())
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
  }
  # what tflspec's check would stop on (4-2-1-2, R/check_bg.R): made by the
  # worker after its review once the Review tab has been opened, the rows
  # added as they come; the last ones stay till a report is checked again
  check_on <- shiny::reactiveVal(FALSE)
  shiny::observe(if (identical(input$nav, "review")) check_on(TRUE))
  check_rows <- shiny::reactiveVal(NULL)
  check_left <- shiny::reactiveVal(NULL)
  check_wait <- shiny::reactiveVal(FALSE)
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
    check_rows(list(path = x$path, r = x$rows, places = x$places))
    check_left(if (x$left > 0L) c(done = x$total - x$left, total = x$total))
    if (x$left == 0L && x$n >= review_bg$n) check_wait(FALSE)
  })
  # the study sent to the worker when what the review reads has changed
  shiny::observe({
    if (is.null(review_bg) || !has_study() || !review_go() || !review_seen() ||
        review_hold()) return()
    ask <- list(review_p(), review_ver(), rv$status_ver, rv$ard_ver, study_open(), check_on())
    if (identical(ask, review_bg$ask)) return()
    review_bg$ask <- ask
    s <- shiny::isolate(current_study())
    check <- if (check_on()) list(first = shiny::isolate(input$target))
    sent <- tryCatch(.review_bg_send(review_bg, s, lang, check = check), error = function(e) NULL)
    # (no process could be started: made here, as before)
    if (is.null(sent)) {
      review_made(.review_bg_job(list(n = 0L, study = s, lang = lang, home = tflplanner_home(),
                                      options = list())))
    } else {
      review_bg_wait(TRUE)
      if (!is.null(check)) check_wait(TRUE)
    }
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
  review_light <- function() {
    if (!is.null(review_bg)) {
      # (the worker's newest rows, while they are this study's: an edit
      # alone draws nothing again)
      x <- review_rows()
      study_open()
      path <- shiny::isolate(rv$study$path)
      return(if (!is.null(x) && identical(x$path, path)) x$r)
    }
    review_p()
    review_ver()
    rv$status_ver
    rv$ard_ver
    study_open()
    s <- shiny::isolate(current_study())
    tryCatch(study_review(s, data = "cached", ard = TRUE, lang = lang),
             error = function(e) {
               message("tflplanner: the review: ", conditionMessage(e))
               NULL
             })
  }
  review_now <- shiny::reactive({
    if (!has_study() || !review_go() || !review_seen()) return(NULL)
    if (review_hold()) return(review_last$r)
    r <- review_light()
    if (is.null(r)) return(NULL)
    s <- shiny::isolate(current_study())
    dp <- review_deep()
    ck <- check_rows()
    if (!is.null(ck) && !identical(ck$path, s$path)) ck <- NULL
    more <- list(.check_files(rv$spec, s$planner$outputs$output_id, lang),
                 if (!is.null(dp) && identical(dp$p, s$planner)) dp$rows,
                 ck$r)
    if (length(ck$places) || sum(vapply(more, NROW, 1L))) {
      keep <- attributes(r)
      keep <- keep[intersect(names(keep), c("facts_made", "facts_of", "off"))]
      r <- .review_bind(c(list(.check_drop_same(r, ck$places)), more))
      for (k in names(keep)) attr(r, k) <- keep[[k]]
    }
    review_last$r <- r
    r
  })
  session$userData$review_now <- review_now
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
  # (called from the Review tab's module: run in the app's own session, so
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
    "review", review = review_now, checking = check_left, rows = list_rows,
    jump = review_jump,
    run_light = function() review_ver(review_ver() + 1L),
    run_data = function() {
      s <- current_study()
      n <- max(1L, nrow(rv$p$ard$datasets))
      shiny::withProgress(message = t("Reading the data for the review"), value = 0, {
        guarded(review_facts(s, progress = function(d)
          shiny::incProgress(1 / n, detail = d)))
      })
      review_ver(review_ver() + 1L)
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
        notify(t("The definition has errors (see the Review tab)"), "error")
      review_ver(review_ver() + 1L)
    },
    lang = lang)
  # the report head's counts: to the Review tab, that report and level
  shiny::observeEvent(input$review_goto, {
    g <- input$review_goto
    bslib::nav_select("nav", "review")
    review_mod$set_filter(g$id, g$level)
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
    lang = lang, folded = shiny::reactive(identical(input$side, FALSE)),
    counts = review_counts, marks = run_marks)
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
  # Another report chosen while the study has unsaved changes: asked first
  # -- Save (then open it), Discard (every unsaved change, then open it) or
  # Cancel (stay on this one).  The forms apply their edits at once, so the
  # changes are the study's, not the report's form's; they are kept while
  # moving between reports only when the question is answered so.  Not
  # asked when the server chose the report (added, copied) or the report
  # went away.
  switch_to <- new.env(parent = emptyenv())
  switch_ask <- function(v) {
    old <- shiny::isolate(current())
    if (is.null(old) || is.null(v) || identical(v, old)) return(FALSE)
    if (!isTRUE(shiny::isolate(dirty())) || !is.null(tgt_pick())) return(FALSE)
    if (!identical(shiny::isolate(target()), v)) return(FALSE)
    # (asked already: the question stays until it is answered)
    if (identical(switch_to$v, v)) return(TRUE)
    switch_to$v <- v
    switch_to$from <- old
    shiny::showModal(shiny::modalDialog(
      title = sprintf(t("%s has changes that are not saved"), shiny::isolate(rv$study$meta$study_id)),
      shiny::p(sprintf(t("Save them before opening %s, or discard them (every unsaved change of the study goes)."), v)),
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
    if (go_on) return(current(v))
    shiny::updateSelectInput(session, "target", selected = from)
  }
  shiny::observeEvent(input$switch_cancel, {
    shiny::removeModal()
    switch_done(FALSE)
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
    # (a template report has no ARD step: its step 1 is the content's)
    if (identical(step, "ard") && !is.null(current()) && !is.null(.tpl_of(rv$p, current()))) {
      step <- "content"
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
