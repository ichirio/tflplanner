# app_server(): data run -- moved from R/app.R as it was.  Run in
# app_server()'s environment (.srv_part()); what it makes is copied back
# there for the parts after it (.srv_keep()).
.srv_data_run <- function() {
  # the data files the catalog (ARD tab > datasets) does not have yet go in,
  # and a row whose file came in another form (a new study's adsl.rds, an
  # adsl.xpt put in the folder) takes the file that is there, as when the
  # study is opened
  # (said, and left to save, as then).  (Files only added, nobody edited
  # anything: a study that was saved is saved again)
  to_catalog <- function() {
    if (!has_study()) return()
    was_clean <- !isTRUE(dirty())
    dl <- .datasets_as_delivered(rv$p, rv$study$path)
    p2 <- guarded(catalog_add_files(dl$planner, data_files()))
    if (is.null(p2)) return()
    added <- attr(p2, "added")
    switched <- nrow(dl$changed) > 0L
    if (!length(added) && !switched) return()
    attr(p2, "added") <- NULL
    rv$p <- p2
    bump()
    if (switched) say_delivered(dl$changed) else if (was_clean) do_save()
    if (length(added)) notify(sprintf(t("In the data catalog now: %s"), paste(added, collapse = ", ")))
  }
  shiny::observeEvent(input$data_open, .open_folder(
    file.path(rv$study$path, study_layout()[[data_pill()]])))
  # the Data tab opened: the files that have no row get one (once a study)
  data_seen <- shiny::reactiveVal("")
  shiny::observeEvent(list(input$nav, study_open()), {
    if (!identical(input$nav, "study_data") || !has_study()) return()
    id <- rv$study$meta$study_id
    if (identical(data_seen(), id)) return()
    data_seen(id)
    to_catalog()
  })
  data_head <- shiny::reactive({
    # a row selection can outlive the list it was made in (the list is
    # drawn again when the study or the folder changes): read only a file
    # that is there
    r <- input$hot_ard_datasets_select$select$r
    shiny::req(length(r) == 1L)
    d <- ds_sub()
    shiny::req(r >= 1L, r <= nrow(d), !is.na(d$path[r]))
    path <- .data_file(rv$study$path, .dataset_delivered(rv$study$path, d$path[r]))
    shiny::req(file.exists(path))
    guarded(read_data_head(path, n = Inf))
  })
  output$data_head <- DT::renderDT({
    d <- data_head()
    shiny::req(d)
    DT::datatable(d, rownames = FALSE, selection = "none", class = "compact nowrap",
                  options = list(dom = "tip", pageLength = 50L, scrollX = TRUE,
                                 scrollY = "420px"))
  })
  # the card's header: "Preview", with the dataset's name once one is chosen
  output$data_preview_head <- shiny::renderText({
    r <- input$hot_ard_datasets_select$select$r
    d <- ds_sub()
    nm <- if (length(r) == 1L && !is.na(r) && r >= 1L && r <= nrow(d)) d$dataset[r]
    .data_preview_title(nm, t)
  })
  output$data_dim <- shiny::renderUI({
    # nothing chosen yet: say how to see one (a blank card looked broken)
    if (length(input$hot_ard_datasets_select$select$r) != 1L) {
      return(shiny::p(class = "small text-muted",
                      t("Click a dataset in the list to see its first rows.")))
    }
    d <- data_head()
    shiny::req(d)
    full <- attr(d, "dim_full")
    shiny::p(class = "small text-muted",
             sprintf(t("%s rows x %s columns"),
                     format(full[1L], big.mark = ","), full[2L]))
  })

  # -- results -------------------------------------------------------------
  # Were the programs' states worked out with this install?  Looked at once
  # for a study opened, behind its list, or by the Runs tab when it is first.
  # When not, an R process of its own works them out; TRUE while it does
  runs_look <- new.env(parent = emptyenv())
  # `tab`: for the Runs tab's list, which does not wait when the programs saved
  # are the definition's
  runs_wait <- function(tab = FALSE) {
    dir <- shiny::isolate(rv$study$path)
    p <- shiny::isolate(rv$p)
    if (!identical(runs_look$dir, dir)) {
      runs_look$dir <- dir
      runs_look$cold <- !.runs_state_warm()
      runs_look$started <- FALSE
      runs_look$saved <- NULL
    }
    if (tab && runs_look$cold && is.null(runs_look$saved)) runs_look$saved <- .runs_state_saved(p, dir)
    # (from the start for a study with figures, whose setup file a save writes
    # with what their programs use, or with ARDs, whose programs the report
    # list's marks ask for; else when the list asks and the saved ones do not tell)
    if (runs_look$cold && !runs_look$started && (length(.fig_setup_ids(p)) || length(.ard_report_ids(p)) || isFALSE(runs_look$saved))) {
      runs_look$started <- TRUE
      .runs_state_bg_start(shiny::isolate(current_study()))
    }
    !(tab && isTRUE(runs_look$saved)) && .runs_state_bg_running(dir)
  }
  # (left while it waits -- the study closed, another opened --: the ring goes
  # with it; the list of the one open now says its own)
  shiny::observeEvent(rv$study$path, {
    if (isTRUE(runs_look$wait) && !identical(runs_look$dir, rv$study$path)) {
      session$sendCustomMessage("rp-runs-wait", FALSE)
      runs_look$wait <- FALSE
    }
  }, ignoreNULL = FALSE, ignoreInit = TRUE, priority = 10)
  status <- shiny::reactive({
    rv$status_ver
    runs_ver()
    input$status_refresh
    shiny::req(has_study())
    # (the programs' states being worked out in the background: this tab has
    # the ring and takes no click till they stand; the rest of the app does
    # not wait, 8-7-7)
    wait <- runs_wait(tab = TRUE)
    if (!identical(wait, runs_look$wait)) session$sendCustomMessage("rp-runs-wait", wait)
    runs_look$wait <- wait
    if (wait) {
      shiny::invalidateLater(500)
      shiny::validate(shiny::need(FALSE, t(
        "Working out the programs' states (the first open after an install), in the background...")))
    }
    study_status(current_study())
  })
  output$status_loading_txt <- shiny::renderText({
    shiny::req(has_study())
    sprintf(t("Reading the state of %d reports..."), nrow(rv$p$outputs))
  })
  output$status <- DT::renderDT({
    d <- status()
    word <- .run_state[d$status]
    word[is.na(word)] <- "not built"
    v <- data.frame(
      a = d$output_id, b = t(unname(.type_labels[d$type])),
      c = t(unname(.ard_state_labels[word])),
      d = .run_when(d, word, isTRUE(app_local()), t),
      e = .run_why(d, word, t),
      f = paste0(d$program, ifelse(d$program_state %in% "edited",
                                   paste0(" (", t("edited by hand"), ")"), "")),
      stringsAsFactors = FALSE)
    names(v) <- t(c("Report ID (output_id)", "Type", "State", "When", "Why", "Program"))
    v$.key <- .report_search_keys(.report_facts_kept(shiny::isolate(rv$p)), d$output_id)
    DT::formatStyle(
      .dt(v, selection = "multiple", escape = -(4:5),
          columnDefs = list(list(visible = FALSE, targets = ncol(v) - 1L)),
          search = list(search = .report_dt_search(shiny::isolate(input$status_q)))),
      names(v)[3L],
      color = DT::styleEqual(t(unname(.ard_state_labels)),
                             c("#15803d", "#b45309", "#6b7280", "#b91c1c", "#6b7280")))
  })
  # a report's Open: the RTF its latest good run made, in this computer's
  # program for it
  shiny::observeEvent(input$status_open, {
    if (!isTRUE(app_local())) return()
    id <- input$status_open
    if (!has_study() || !id %in% output_ids(rv$p)) return()
    f <- .run_rtf(current_study(), id)
    if (is.na(f) || !file.exists(f)) {
      return(notify(sprintf(t("The run's file of %s is no longer there: %s"), input$status_open,
                            if (is.na(f)) "-" else f), "warning"))
    }
    why <- .ai_open_file(normalizePath(f), getOption("tflplanner.open_folder", .external_browser))
    if (!is.null(why)) notify(sprintf(t("The RTF could not be opened (%s): it is %s"), why, f), "warning")
  })
  selected_status <- shiny::reactive({
    d <- status()
    i <- input$status_rows_selected
    # no row chosen: the report chosen in the sidebar
    if (!length(i) && !is.null(current())) i <- match(current(), d$output_id)
    d[stats::na.omit(i), , drop = FALSE]
  })
  # the log shows what was clicked last: a row chosen in one of the two
  # tables clears the other's choice (a choice cleared says nothing: no loop)
  log_from <- shiny::reactiveVal("batches")
  shiny::observeEvent(input$status_rows_selected, {
    log_from("status")
    DT::selectRows(DT::dataTableProxy("batches"), NULL)
  })
  # the run chosen in the list, by its name: a row's number is another run's
  # once a new one is there (`runs_drawn`: the runs as the table has them)
  runs_drawn <- NULL
  run_chosen <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$batches_rows_selected, {
    i <- input$batches_rows_selected
    run_chosen(if (length(i)) (runs_drawn %||% batches()$batch)[i[1L]])
  }, ignoreNULL = FALSE, ignoreInit = TRUE, priority = 1000)
  run_row <- function() {
    i <- match(run_chosen() %||% NA, batches()$batch)
    i[!is.na(i)]
  }
  shiny::observeEvent(input$batches_rows_selected, {
    log_from("batches")
    DT::selectRows(DT::dataTableProxy("status"), NULL)
  })
  # (whose log it is: the run folder's, or the report's)
  output$log_title <- shiny::renderText({
    bi <- run_row()
    of <- if (length(bi) && log_from() == "batches") batches()$batch[bi] else
      utils::tail(selected_status()$output_id, 1L)
    if (length(of)) sprintf(t("Log: %s"), of[1L]) else t("Log")
  })
  output$log <- shiny::renderText({
    bi <- run_row()
    if (length(bi) && log_from() == "batches") {
      b <- batches()[bi, , drop = FALSE]
      info <- file.path(b$path, "batch.txt")
      run <- file.path(b$path, "run.csv")
      r <- if (file.exists(run)) utils::read.csv(run, colClasses = "character")
      return(paste(c(
        if (file.exists(info)) readLines(info, warn = FALSE, encoding = "UTF-8"),
        "",
        if (!is.null(r)) utils::capture.output(print(
          r[c("part", "program", "status", "errors", "warnings", "seconds",
              "note")], right = FALSE, row.names = FALSE))),
        collapse = "\n"))
    }
    # (of several rows chosen, the one chosen last)
    d <- utils::tail(selected_status(), 1L)
    rv$status_ver
    if (!nrow(d)) {
      return(t("Choose a report to see what its last preview printed, or a run folder to see its run."))
    } else {
      f <- d$log[1L]
      if (is.na(f)) return(sprintf(t("%s has not been run yet."),
                                   d$output_id[1L]))
    }
    x <- readLines(f, warn = FALSE, encoding = "UTF-8")
    # (the cause is at the end of a long log: its error lines first)
    err <- .log_error_lines(x)
    paste(c(if (length(err)) c(t("Errors in this log:"), err, "", strrep("-", 40L)),
            utils::tail(x, 300L)), collapse = "\n")
  })
  start_batch <- function(parts, code, exclude = NULL, set = NULL, data = FALSE) {
    if (!is.null(rv$job)) return(notify(t("A run is going on"), "warning"))
    # (saved first, then run: now, or once the save's question is answered)
    if (dirty()) return(do_save(then = function() start_saved(parts, code, exclude, set, data)))
    start_saved(parts, code, exclude, set, data)
  }
  start_saved <- function(parts, code, exclude, set, data) {
    parts <- if (identical(parts, "all")) c("ard", "tfl") else parts
    before <- list_batches(rv$study)$batch
    # the programs written again before the run, or edited by hand (5-2-11,
    # 5-2-11-1): said now, and with the run's end
    said <- NULL
    px <- guarded(tryCatch(
      withCallingHandlers(
        try_study(run_batch(rv$study, parts, code = code, data = isTRUE(data),
                            exclude = exclude, batch = set, wait = FALSE)),
        tflplanner_programs = function(m) {
          said <<- .run_programs_text(m, t, ui = TRUE)
          invokeRestart("muffleMessage")
        }),
      tflplanner_programs_unknown = function(e) {
        notify(.run_programs_text(e, t, ui = TRUE), "error")
        NULL
      },
      tflplanner_programs_unwritten = function(e) {
        notify(sprintf(t(.run_programs_unwritten[["ui"]]), paste(e$files, collapse = ", "),
                       .error_view(e$why, t)), "error")
        NULL
      },
      # (the files changed since the study was opened: the save's dialog)
      tflplanner_spec_changed = function(e) {
        do_save()
        NULL
      },
      # (its files not read: what is wrong in them)
      tflplanner_spec_invalid = function(e) {
        spec_modal()
        NULL
      }))
    if (is.null(px)) return()
    # (what the combine dialog will ask of this run's SPEC, made behind meanwhile)
    if ("tfl" %in% parts) guarded(.spec_titles_ahead(rv$study$path))
    rv$job_programs <- said
    # the batch folder of this run: the one that was not there before (the
    # runs table says it is running, and the end says how it went)
    rv$job_batches_before <- before
    rv$job_path <- rv$study$path
    rv$job <- px
    rv$run_why <- NULL
    rv$job_out <- .run_out_file(rv$study$meta$study_id)
    rv$job_kind <- "official"
    rv$job_study <- rv$study$meta$study_id
    # (the parts that are there only: no blank where none is)
    what <- c(t("the official run:"),
              paste(t(c(ard = "ARD", tfl = "Reports")[parts]), collapse = ", "),
              if (length(set) && nzchar(set)) sprintf(t("(the report set %s)"), set),
              if (length(exclude)) sprintf(t("(%d left out)"), length(exclude)))
    rv$job_what <- paste(what[nzchar(what)], collapse = " ")
    # (the run's own row -- running, then how it ended -- in sight: at
    # 800 px it is below the run's options)
    session$sendCustomMessage("rp-into-view", "batches")
  }
  # the reports of the run: every report, ticked; a report unticked is left
  # out (its ARD program and its report program)
  batch_ids <- shiny::reactive({
    shiny::req(has_study())
    output_ids(rv$p)
  })
  # the report list's ticks, for the study open: `drawn` the reports listed,
  # `unticked` those left out (what is kept when the list is drawn again: a
  # report new to it is ticked), `heard` the page has sent its ticks (NULL
  # from then on: none ticked)
  batch_list <- new.env(parent = emptyenv())
  batch_list_reset <- function() {
    batch_list$drawn <- NULL
    batch_list$unticked <- character()
    batch_list$heard <- FALSE
  }
  batch_list_reset()
  shiny::observeEvent(input$batch_reports, {
    batch_list$heard <- TRUE
    batch_list$unticked <- setdiff(batch_list$drawn, input$batch_reports)
  }, ignoreNULL = FALSE, ignoreInit = TRUE, priority = 10)
  batch_ticks_now <- function() {
    ids <- batch_ids()
    v <- input$batch_reports
    if (is.null(v) && !batch_list$heard) ids else intersect(as.character(v), ids)
  }
  output$batch_reports_ui <- shiny::renderUI({
    ids <- batch_ids()
    if (!length(ids)) return(NULL)
    o <- rv$p$outputs
    lab <- ifelse(is.na(o$description) | !nzchar(o$description), ids,
                  paste0(ids, "  ", o$description))
    sets <- names(batch_sets(rv$p))
    now <- shiny::isolate(chosen_set())
    # (a list not drawn yet: the set chosen was another study's)
    if (!now %in% sets || is.null(batch_list$drawn)) now <- ""
    sel <- setdiff(ids, batch_list$unticked)
    # (a set chosen: a new report not of it stays out)
    if (nzchar(now)) {
      sel <- setdiff(sel, setdiff(setdiff(ids, batch_list$drawn), batch_sets(rv$p)[[now]]))
    }
    batch_list$drawn <- ids
    batch_list$unticked <- setdiff(ids, sel)
    shiny::div(
      class = "mb-2",
      # the report set: always at hand (choosing one ticks its reports and
      # the count below follows); the list of reports is folded
      shiny::div(
        class = "rp-inline my-1",
        shiny::span(class = "small", with_tip(
          t("Report set"),
          t("A report set is a group of reports an official run takes by name (Topline, Interim Analysis, Final): choosing one ticks its reports. Which sets a report is in shows in the report list's Report sets column; the full run is every report and has no name."))),
        # (the full run: a value of its own -- selectize hides an empty one)
        shiny::selectInput("batch_set", NULL,
          c(stats::setNames(".all", t("(every report)")), stats::setNames(sets, sets)),
          selected = if (nzchar(now)) now else ".all", width = "220px", selectize = FALSE),
        .btn("batch_save", t("Save the ticks as..."), class = "btn-sm btn-outline-primary"),
        .btn("batch_rename", t("Rename..."), class = "btn-sm btn-outline-secondary"),
        .btn("batch_delete", t("Delete..."), class = "btn-sm btn-outline-danger")),
      shiny::tags$details(
        open = if (length(sets) || length(sel) < length(ids)) NA,
        shiny::tags$summary(class = "small", shiny::textOutput("batch_reports_n", inline = TRUE)),
        shiny::div(
          class = "rp-inline my-1",
          .btn("batch_all", t("All"), class = "btn-sm btn-outline-secondary"),
          .btn("batch_none", t("None"), class = "btn-sm btn-outline-secondary"),
          shiny::tags$input(id = "batch_q", type = "search", class = "form-control form-control-sm",
                            style = "max-width: 16rem;",
                            placeholder = t("Filter the reports (ID, description)"),
                            oninput = "rpBatchFilter()"),
          shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary",
                             onclick = "rpBatchShown('add')", t("Tick the shown")),
          shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary",
                             onclick = "rpBatchShown('remove')", t("Untick the shown")),
          shiny::tags$script(shiny::HTML(.batch_filter_js))),
        shiny::div(
          class = "border rounded px-2 small", style = "max-height: 16rem; overflow-y: auto;",
          shiny::checkboxGroupInput("batch_reports", NULL,
                                    stats::setNames(ids, lab), selected = sel,
                                    width = "100%"))))
  })
  output$batch_reports_n <- shiny::renderText({
    ids <- batch_ids()
    ticks <- batch_ticks_now()
    n <- length(ticks)
    s <- chosen_set()
    paste0(
      if (n == length(ids)) sprintf(t("Reports in the run: all %d"), n) else
        sprintf(t("Reports in the run: %d of %d (%d left out)"), n, length(ids),
                length(ids) - n),
      # the ticks changed since the batch was chosen: the run has no name
      if (nzchar(s) && !setequal(ticks, batch_sets(rv$p)[[s]]))
        paste0(" ", sprintf(t("(not the report set %s any more: the run has no name)"), s)))
  })
  shiny::outputOptions(output, "batch_reports_n", suspendWhenHidden = FALSE)
  # the named batch chosen ("": none, the full run)
  chosen_set <- function() {
    s <- input$batch_set %||% ""
    if (s %in% c("", ".all")) "" else s
  }
  # a named batch chosen: its reports ticked (none: every report)
  shiny::observeEvent(input$batch_set, {
    s <- chosen_set()
    ids <- if (nzchar(s)) batch_sets(rv$p)[[s]] else batch_ids()
    shiny::updateCheckboxGroupInput(session, "batch_reports", selected = ids)
  }, ignoreInit = TRUE)
  batch_name_dialog <- function(title, id, value, note) {
    shiny::showModal(shiny::modalDialog(
      title = title, easyClose = TRUE,
      shiny::textInput(id, t("Name"), value, width = "100%"),
      shiny::p(class = "small text-muted", note),
      footer = shiny::tagList(
        shiny::modalButton(t("Cancel")),
        .btn(paste0(id, "_ok"), t("OK"), class = "btn-primary"))))
  }
  shiny::observeEvent(input$batch_save, {
    ticks <- intersect(input$batch_reports %||% character(), batch_ids())
    if (!length(ticks)) return(notify(t("Tick the reports of the report set first."), "warning"))
    batch_name_dialog(sprintf(t("Save the %d ticked reports as a report set"), length(ticks)),
                      "batch_save_name", chosen_set(),
                      t("A name the study has already is overwritten: it becomes these reports. Letters, digits, spaces, . _ -"))
  })
  shiny::observeEvent(input$batch_save_name_ok, {
    if (!dlg_require(c(batch_save_name = t("Name")))) return()
    name <- trimws(input$batch_save_name %||% "")
    ticks <- intersect(input$batch_reports %||% character(), batch_ids())
    p2 <- guarded(set_batch(rv$p, name, ticks))
    if (is.null(p2)) return()
    shiny::removeModal()
    rv$p <- p2
    bump()
    shiny::updateSelectInput(session, "batch_set", selected = name)
    notify(sprintf(t("The report set %s: %d reports (save the study to keep it)."), name, length(ticks)))
  })
  shiny::observeEvent(input$batch_rename, {
    s <- chosen_set()
    if (!nzchar(s)) return(notify(t("Choose a report set first."), "warning"))
    batch_name_dialog(sprintf(t("Rename the report set %s"), s), "batch_rename_name", s,
                      t("Its reports stay as they are."))
  })
  shiny::observeEvent(input$batch_rename_name_ok, {
    from <- chosen_set()
    to <- trimws(input$batch_rename_name %||% "")
    p2 <- guarded(rename_batch(rv$p, from, to))
    if (is.null(p2)) return()
    shiny::removeModal()
    rv$p <- p2
    bump()
    shiny::updateSelectInput(session, "batch_set", selected = to)
  })
  shiny::observeEvent(input$batch_delete, {
    s <- chosen_set()
    if (!nzchar(s)) return(notify(t("Choose a report set first."), "warning"))
    shiny::showModal(shiny::modalDialog(
      title = sprintf(t("Delete the report set %s?"), s), easyClose = TRUE,
      shiny::p(t("Only the name goes: its reports stay on the report list.")),
      footer = shiny::tagList(
        shiny::modalButton(t("Cancel")),
        .btn("batch_delete_ok", t("Delete"), class = "btn-danger"))))
  })
  shiny::observeEvent(input$batch_delete_ok, {
    s <- chosen_set()
    shiny::removeModal()
    p <- guarded(remove_batch(rv$p, s))
    if (is.null(p)) return()
    rv$p <- p
    bump()
    shiny::updateSelectInput(session, "batch_set", selected = ".all")
  })
  shiny::observeEvent(input$batch_all, shiny::updateCheckboxGroupInput(
    session, "batch_reports", selected = batch_ids()))
  shiny::observeEvent(input$batch_none, shiny::updateCheckboxGroupInput(
    session, "batch_reports", selected = character()))
  # the reports a filter shows, ticked or unticked together
  shiny::observeEvent(input$batch_shown, {
    s <- input$batch_shown
    ids <- intersect(as.character(unlist(s$ids)), batch_ids())
    now <- batch_ticks_now()
    shiny::updateCheckboxGroupInput(session, "batch_reports",
                                    selected = .batch_ticks(now, ids, s$mode))
  })
  # the run: a named batch when the ticks are its reports; else the ticks
  # (the reports unticked left out)
  batch_go <- function() {
    parts <- input$batch_parts %||% "all"
    ids <- batch_ids()
    ticks <- batch_ticks_now()
    s <- chosen_set()
    data <- isTRUE(input$batch_data)
    if (nzchar(s) && setequal(ticks, batch_sets(rv$p)[[s]])) {
      return(start_batch(parts, isTRUE(input$batch_code), set = s, data = data))
    }
    start_batch(parts, isTRUE(input$batch_code), setdiff(ids, ticks), data = data)
  }
  # the data the run would keep, ticked: how many files, how large (a
  # warning over tflplanner.batch_data_warn_mb, 500 MB), and those the
  # catalog names that are not there
  output$batch_data_size <- shiny::renderUI({
    if (!isTRUE(input$batch_data)) return(NULL)
    shiny::req(has_study())
    parts <- input$batch_parts %||% "all"
    parts <- if (identical(parts, "all")) c("ard", "tfl") else parts
    ids <- batch_ids()
    ticks <- batch_ticks_now()
    d <- tryCatch(batch_data_plan(list(path = rv$study$path, planner = rv$p), parts, ticks),
                  error = function(e) NULL)
    if (is.null(d)) return(NULL)
    if (!nrow(d)) {
      return(shiny::p(class = "small text-muted mb-1",
                      t("The run's programs read no data file of the data catalog.")))
    }
    mb <- sum(d$size, na.rm = TRUE) / 1024^2
    lim <- getOption("tflplanner.batch_data_warn_mb", 500)
    gone <- d$path[is.na(d$size)]
    shiny::tagList(
      shiny::p(class = "small text-muted mb-1", title = paste(d$path, collapse = "\n"),
               sprintf(t("Data kept: %d files, %s."), sum(!is.na(d$size)), .mb_text(mb))),
      if (mb > lim) shiny::p(class = "small text-warning mb-1", sprintf(
        t("Over %s: every run keeps its own copy, so the runs folder grows by this much each time."),
        .mb_text(lim))),
      if (length(gone)) shiny::p(class = "small text-warning mb-1", sprintf(
        t("Not found, not kept: %s."), paste(gone, collapse = ", "))))
  })
  shiny::observeEvent(input$batch_run, {
    parts <- input$batch_parts %||% "all"
    if (parts %in% c("ard", "all") && !is.null(ard_valid())) {
      return(notify(t("Correct the ARD definition first."), "warning"))
    }
    ids <- batch_ids()
    exclude <- setdiff(ids, batch_ticks_now())
    if (length(exclude) == length(ids)) {
      return(notify(t("Choose at least one report for the run."), "warning"))
    }
    # the ARD is made for the selected reports only (#790): a selected report
    # whose own ARD, or whose figure's table, is not selected: nothing starts,
    # the missing reports are named (and can be ticked).  Any other ARD a
    # program reads stops that program when it runs.
    if (!identical(parts, "ard")) {
      # (a read that cannot be worked out stops the run, for a selected
      # report only; a lookup that fails is that report's reason)
      reads <- tryCatch(.batch_report_reads(rv$p), error = function(e) {
        notify(sprintf(t("The ARD the reports read could not be checked: %s"),
                       .error_text(e, t)), "error")
        NULL
      })
      if (is.null(reads)) return(invisible())
      chosen <- setdiff(ids, exclude)
      unres <- .batch_reads_unresolved(reads)
      unres <- unres[names(unres) %in% chosen]
      if (length(unres)) {
        return(shiny::showModal(shiny::modalDialog(
          title = t("The run did not start"),
          shiny::p(t("The ARD a selected report reads cannot be worked out. Fix it, or leave the report out.")),
          shiny::tags$ul(lapply(names(unres), function(r) shiny::tags$li(
            sprintf("%s: %s", r, unres[[r]])))),
          footer = shiny::modalButton(t("Close")))))
      }
      miss <- .batch_missing_needs(.batch_reads_needs(reads), chosen)
      if (nrow(miss)) {
        return(shiny::showModal(shiny::modalDialog(
          title = t("The run did not start"),
          shiny::p(t("The ARD is made only for the reports you select. A selected report reads the ARD of a report you have not selected.")),
          shiny::tags$ul(lapply(unique(miss$report), function(r) shiny::tags$li(
            sprintf(t("%s reads the ARD of: %s"), r,
                    paste(miss$need[miss$report == r], collapse = ", "))))),
          footer = shiny::tagList(
            .btn("batch_needs_cancel", t("Cancel"), class = "btn-outline-secondary"),
            .btn("batch_needs_tick", t("Select the missing reports"), class = "btn-primary")))))
      }
    }
    batch_go_ai()
  })
  shiny::observeEvent(input$batch_needs_cancel, shiny::removeModal())
  # the missing reports ticked; the run is started again by the user
  shiny::observeEvent(input$batch_needs_tick, {
    shiny::removeModal()
    ids <- batch_ids()
    ticks <- batch_ticks_now()
    miss <- .batch_missing_needs(.batch_reads_needs(.batch_report_reads(rv$p)), ticks)
    shiny::updateCheckboxGroupInput(session, "batch_reports",
                                    selected = intersect(ids, c(ticks, miss$need)))
    notify(t("The missing reports are selected; start the run again."))
  })
  # the AI's reports in the run whose draft changed since they were
  # adopted, or with places the AI left to confirm: said before the run (it
  # makes them as the study has them)
  batch_go_ai <- function() {
    ids <- batch_ticks_now()
    w <- .ai_run_warnings(if (has_study()) rv$study$path, ids)
    if (!length(w$newer) && !length(w$confirm)) return(batch_go())
    shiny::showModal(shiny::modalDialog(
      title = t("The AI's reports in this run"),
      if (length(w$newer)) shiny::p(sprintf(
        t("Their draft changed after they were adopted (step 4 of the AI tab shows what changed): %s."),
        paste(w$newer, collapse = ", "))),
      if (length(w$confirm)) shiny::p(sprintf(
        t("They have places the AI left to confirm (step 3 of the AI tab lists them): %s."),
        paste(w$confirm, collapse = ", "))),
      shiny::p(class = "small text-muted", t("The run makes them as the study has them now.")),
      footer = shiny::tagList(
        .btn("batch_ai_cancel", t("Cancel"), class = "btn-outline-secondary"),
        .btn("batch_ai_go", t("Run anyway"), class = "btn-primary"))))
  }
  shiny::observeEvent(input$batch_ai_cancel, shiny::removeModal())
  shiny::observeEvent(input$batch_ai_go, {
    shiny::removeModal()
    batch_go()
  })
  batches <- shiny::reactive({
    rv$status_ver
    runs_ver()
    shiny::req(has_study())
    d <- list_batches(current_study())
    # the official run going on: its folder (one not there when it started)
    px <- rv$job
    # (its own study's: another open while it goes on has no run of its own)
    if (!is.null(px) && !is.null(rv$job_batches_before) &&
        identical(rv$job_study, rv$study$meta$study_id) && px$is_alive()) {
      new <- !d$batch %in% rv$job_batches_before & d$state == "incomplete"
      d$state[new] <- "running"
      # its folder as soon as it is made, and its time taken, kept up to
      # date while it goes on
      shiny::invalidateLater(5000)
    }
    d
  })
  output$batch_open_ui <- shiny::renderUI({
    if (isTRUE(app_local())) .btn("batch_open", t("Open the run folder"))
  })
  output$batches <- DT::renderDT({
    d <- batches()
    is_local <- isTRUE(app_local())
    esc <- function(x) htmltools::htmlEscape(ifelse(is.na(x), "", x))
    col <- c(running = "#1d4ed8", done = "#15803d", failed = "#b91c1c",
             incomplete = "#6b7280")[d$state]
    st <- sprintf('<span style="color:%s;white-space:nowrap">%s</span>', col,
                  esc(.batch_state_text(d, t = t)))
    v <- data.frame(a = paste0(esc(d$batch), if (is_local) sprintf(
                      paste0(' <a href="#" class="ms-1 text-decoration-none" title="%s" ',
                             'onmousedown="event.stopPropagation();" ',
                             'onclick="event.stopPropagation(); ',
                             "Shiny.setInputValue('batch_open_row', '%s', ",
                             '{priority: \'event\'}); return false;">\U0001F4C2</a>'),
                      esc(t("Open its folder")), esc(d$batch)) else character(nrow(d))),
                    b = d$started,
                    c = t(c(ard = "ARD", report = "Reports",
                            all = "ARD, then reports")[d$what]),
                    d = st,
                    f = ifelse(d$code, "\u2713", ""),
                    f2 = ifelse(d$data, "\u2713", ""),
                    # the programs left out (a report leaves out its ARD program and
                    # its report program: more of them than the reports of the
                    # count above), the first few when many, with what is counted
                    g = vapply(strsplit(d$excluded, ", ", fixed = TRUE), function(x) {
                      x <- basename(x)
                      if (length(x) > 4L) paste0(paste(x[1:3], collapse = ", "),
                                                 sprintf(t(", ... (%d programs)"), length(x)))
                      else paste(x, collapse = ", ")
                    }, ""),
                    h = esc(d$set),
                    z = .batch_zip_links(d$batch, t),
                    stringsAsFactors = FALSE)
    v$g <- esc(v$g)
    names(v) <- t(c("Run folder", "Started", "Runs", "State",
                    "Code", "Data", "Left out", "Report set", "Download (ZIP)"))
    # the row chosen stays chosen while a running one's time is drawn again
    sel <- shiny::isolate(run_row())
    runs_drawn <<- d$batch
    DT::datatable(v, rownames = FALSE, escape = FALSE,
                  selection = list(mode = "single", selected = if (length(sel)) sel),
                  options = list(dom = "t", paging = FALSE, ordering = FALSE,
                                 scrollX = TRUE,
                                 language = list(emptyTable = t("No official run yet."))))
  })
  # a row's folder icon: the folder opened (not the row chosen: DT chooses
  # on mousedown, which the icon keeps to itself), and said
  # -- a window a background R opens may come up behind the browser
  shiny::observeEvent(input$batch_open_row, {
    if (!isTRUE(app_local())) return()
    d <- batches()
    i <- match(input$batch_open_row, d$batch)
    if (is.na(i)) return()
    ok <- !is.null(guarded(.open_folder(d$path[i])))
    if (ok) notify(sprintf(t("Opened the folder %s (a window behind the browser? see the taskbar)."),
                           d$batch[i]))
  })
  # a row's ZIPs (#790, Q-C6): the output ZIP downloaded at once; the
  # all-files ZIP too at or under the limit (zip_download_limit_mb), over it
  # made in the background as runs/<folder>.zip and said when it is ready.
  # The link names the folder; the hidden download button gives its ZIP:
  # the file picked, its `name` and how it is made (`make(file)`).
  zip_pick <- shiny::reactiveVal(NULL)
  zip_give <- function(name, make) {
    zip_pick(list(name = name, make = make))
    session$sendCustomMessage("rp-batch-zip", "batch_zip_dl")
  }
  zip_mine <- shiny::reactiveVal(character())
  shiny::observeEvent(input$batch_zip_row, {
    x <- input$batch_zip_row
    d <- batches()
    i <- match(x$batch %||% "", d$batch)
    what <- x$what %||% ""
    if (is.na(i) || !what %in% c("output", "all")) return()
    if (identical(d$state[i], "running")) {
      return(notify(sprintf(t("%s is still running: download its ZIP when it has ended."),
                            d$batch[i]), "warning"))
    }
    if (identical(what, "all")) {
      mb <- .dir_size_mb(d$path[i])
      lim <- .zip_limit_mb()
      if (mb > lim) {
        if (.batch_zip_busy(d$path[i])) {
          return(notify(sprintf(t("The ZIP of %s is being made already."), d$batch[i]),
                        "warning"))
        }
        px <- guarded(.batch_zip_bg(d$path[i]))
        if (is.null(px)) return()
        zip_mine(union(zip_mine(), d$path[i]))
        return(notify(sprintf(
          t("%s is %s, over %s: its ZIP is being made in the background as %s. You will be told when it is ready."),
          d$batch[i], .mb_text(mb), .mb_text(lim),
          file.path(study_layout()[["runs"]], paste0(d$batch[i], ".zip")))))
      }
    }
    path <- d$path[i]
    zip_give(paste0(basename(path), if (identical(what, "output")) "_output", ".zip"), function(file) {
      if (!dir.exists(path)) stop("No run folder")
      zip_batch(rv$study, basename(path), file, what)
    })
  })
  # a report's Download (5-2-8-2): of its latest good run, the RTF alone or
  # a ZIP of its files there
  shiny::observeEvent(input$status_get, {
    id <- input$status_get$id %||% ""
    if (!has_study() || !id %in% output_ids(rv$p)) return()
    study <- current_study()
    f <- .run_rtf(study, id)
    if (is.na(f) || !file.exists(f)) {
      return(notify(sprintf(t("The run's file of %s is no longer there: %s"), id, if (is.na(f)) "-" else f), "warning"))
    }
    if (!identical(input$status_get$what, "zip")) {
      return(zip_give(basename(f), function(file) {
        if (!file.copy(f, file, overwrite = TRUE)) stop("The RTF could not be copied.", call. = FALSE)
      }))
    }
    dir <- .latest_ok(study, id)$path[1L]
    files <- guarded(.report_run_files(study, id, dir))
    if (is.null(files)) return()
    if (!any(startsWith(files, "programs/"))) {
      notify(sprintf(t("The run %s kept no programs: the ZIP has none."), basename(dir)), "warning")
    }
    zip_give(paste0(id, "_", basename(dir), ".zip"), function(file) {
      zip::zip(file, file.path(basename(dir), files), root = dirname(dir))
    })
  })
  output$batch_zip_dl <- shiny::downloadHandler(
    filename = function() {
      zip_pick()$name %||% "none.zip"
    },
    content = function(file) {
      z <- zip_pick()
      if (is.null(z)) stop("No run folder")
      z$make(file)
    })
  shiny::outputOptions(output, "batch_zip_dl", suspendWhenHidden = FALSE)
  # the ZIPs this session started: said when each is ready (or failed)
  shiny::observe({
    mine <- zip_mine()
    if (!length(mine)) return()
    left <- character()
    for (dir in mine) {
      px <- .zip_jobs[[normalizePath(dir, "/", mustWork = FALSE)]]
      if (!is.null(px) && px$is_alive()) {
        left <- c(left, dir)
        next
      }
      .batch_zip_bg_done(dir)
      out <- paste0(dir, ".zip")
      if (!is.null(px) && identical(px$get_exit_status(), 0L) && file.exists(out)) {
        # (long enough to be seen when the user comes back to the page)
        shiny::showNotification(sprintf(t("The ZIP of %s is ready: %s"), basename(dir),
                                        normalizePath(out, "/", mustWork = FALSE)),
                                type = "message", duration = .note_secs)
      } else {
        unlink(file.path(dirname(dir), paste0(".", basename(dir), ".zip.part")))
        err <- if (!is.null(px)) tryCatch(px$read_all_error(), error = function(e) "")
        notify(sprintf(t("The ZIP of %s could not be made: %s"), basename(dir),
                       trimws(paste(err, collapse = " "))), "error")
      }
    }
    shiny::isolate(zip_mine(left))
    if (length(left)) shiny::invalidateLater(1000)
  })
  # two official runs compared: the one chosen (else the newest) with the
  # run of the same kind before it, or any two; what changed only
  # a run as the list shows it: its folder, what it ran, how it ended
  cmp_labels <- function(d) {
    what <- t(c(ard = "ARD", report = "Reports", all = "ARD, then reports")[d$what])
    st <- t(c(done = "done", failed = "errors", incomplete = "stopped", running = "running")[d$state])
    stats::setNames(d$batch, paste0(d$batch, "  \u00b7 ", what, " \u00b7 ", st))
  }
  # an official run's reports combined into one RTF (5-7, #1205): the run
  # chosen in the list (else the newest that made reports).  Its reports in
  # two lists (.combine_panes()): at first all it made well chosen, in the
  # report number's order; the user takes some out, adds or moves them.  A
  # cover, the TOC and the book's page number if asked.  What the run's SPEC
  # says of its reports is kept since the run started (.spec_titles_ahead());
  # when it is not, it is worked out in an R process of its own, waited for in
  # the dialog.  The combining too is one (8-7-7), said when done, with a link
  # to open the file.
  combine_mine <- shiny::reactiveVal(character())
  combine_done <- shiny::reactiveVal(NULL)
  # the dialog's run (`batch`, its folder `dir`) and its list, `rows` (NULL while
  # the process `key` works out what the SPEC in the folder `from` says)
  cmb <- shiny::reactiveVal(NULL)
  cmb_look <- function(batch, dir) {
    s <- current_study()
    got <- .combine_titles(s, dir, get = .spec_titles_kept)
    x <- list(batch = batch, dir = dir, from = got$dir)
    if (!.spec_titles_known(got)) return(c(x, key = .spec_titles_ahead(got$dir)))
    if (is.null(got$rows)) stop(got$problem, call. = FALSE)
    c(x, list(rows = .combine_rows(s, dir, got)))
  }
  shiny::observeEvent(input$batch_combine, {
    d <- batches()
    ok <- d$what %in% c("report", "all") & d$kind %in% "run" & d$state %in% c("done", "failed")
    i <- run_row()
    b <- if (length(i)) d$batch[i[1L]] else d$batch[ok][1L]
    if (is.na(b)) return(notify(t("No official run that made reports yet: make one, then combine its reports."),
                                "warning"))
    k <- match(b, d$batch)
    if (!ok[k]) {
      return(notify(sprintf(t("%s cannot be combined: choose an official run that made reports and has ended."), b),
                    "warning"))
    }
    x <- guarded(cmb_look(b, d$path[k]))
    if (is.null(x)) return()
    if (!is.null(x$rows) && !any(x$rows$state == "ok")) {
      return(notify(sprintf(t("%s made no RTF that can be combined."), b), "warning"))
    }
    cmb(x)
    m <- shiny::modalDialog(
      title = with_tip(sprintf(t("Combine the reports of %s"), b),
                       t("The run's RTFs in one RTF, in the right list's order: runs/<run>/output/combined.rtf (written over if there), noted in the run's batch.txt. At first every report the run made well is on the right, in the order of the report numbers. A report the run did not make, or whose program failed, cannot be chosen.")),
      size = "xl", easyClose = TRUE,
      shiny::tags$style(.combine_css),
      # (the lists there: with the dialog, in one go)
      if (is.null(x$rows)) {
        shiny::tagList(
          shiny::tagAppendAttributes(shiny::uiOutput("batch_combine_list"), class = "rp-cmb-room"),
          shiny::tags$script(paste(
            "$('#shiny-modal').one('hide.bs.modal', function() {",
            "Shiny.setInputValue('batch_combine_closed', Date.now(), {priority: 'event'}); });")))
      } else shiny::div(class = "rp-cmb-room", cmb_lists(x$rows)),
      # (the options in one row, each field beside its tick with its own
      # label, shown only when ticked: in sight with the lists at 800 px; the
      # cover's four fields two rows of their own)
      shiny::div(
        class = "rp-cmb-opts d-flex flex-wrap align-items-center mt-2", style = "gap: .25rem 1rem;",
        shiny::div(class = "d-flex align-items-center gap-2",
          shiny::checkboxInput("batch_combine_toc", t("A table of contents"), TRUE),
          shiny::conditionalPanel("input.batch_combine_toc",
            .combine_field("batch_combine_toc_title", t("Its heading"), "Table of Contents", "12rem"))),
        shiny::div(class = "d-flex align-items-center gap-2",
          shiny::checkboxInput("batch_combine_book", with_tip(t("The book's page number"),
            t("Put into the reports' {BOOK_PAGE} places: the page of the combined file and its total.")), TRUE),
          shiny::conditionalPanel("input.batch_combine_book",
            .combine_field("batch_combine_book_page", t("Format"), "Page {AUTO_PAGE} of {AUTO_TOTAL_PAGES}",
                           "15rem"))),
        shiny::checkboxInput("batch_combine_cover", t("A cover page"), FALSE)),
      shiny::conditionalPanel("input.batch_combine_cover",
        shiny::div(
          class = "rp-cmb-opts rp-cmb-cover mt-1",
          .combine_field("batch_combine_cover_title", t("Cover's title"), "", "100%"),
          .combine_field("batch_combine_cover_subtitle", t("Cover's subtitle"), "", "100%"),
          .combine_field("batch_combine_cover_date", t("Cover's date"), format(Sys.Date()), "100%"),
          .combine_field("batch_combine_cover_version", t("Cover's version"), "", "100%"))),
      footer = shiny::tagList(
        shiny::modalButton(t("Cancel")),
        # (pressed only when the lists are there: output$batch_combine_list takes `disabled` off)
        shiny::tags$button(id = "batch_combine_ok", type = "button", class = "btn btn-primary",
                           disabled = if (is.null(x$rows)) NA,
                           onclick = "window.rpCmb && rpCmb.ok()", t("Combine"))))
    # (the options and the buttons stay in sight: the body scrolls, not the page)
    shiny::showModal(htmltools::tagQuery(m)$find(".modal-dialog")$addClass("modal-dialog-scrollable")$allTags())
  })
  # (closed before its lists came: what is worked out is kept for the next time)
  shiny::observeEvent(input$batch_combine_closed, cmb(NULL))
  # what the run's SPEC says, worked out in its own R process: taken when it ends
  shiny::observe({
    x <- cmb()
    if (is.null(x) || !is.null(x$rows)) return()
    if (.combine_bg_busy(x$key)) return(shiny::invalidateLater(200))
    now <- guarded({
      why <- .combine_bg_result(x$key)$error
      if (!is.null(why)) stop(why, call. = FALSE)
      y <- cmb_look(x$batch, x$dir)
      # (a second process only for another folder: the study's SPEC, the run's did not read)
      if (!is.null(y$key) && identical(y$from, x$from)) {
        stop("The titles of the reports were worked out, but not found in ", tflplanner_home(), call. = FALSE)
      }
      y
    })
    if (is.null(now$key) && !any(now$rows$state == "ok")) {
      shiny::removeModal()
      if (!is.null(now)) notify(sprintf(t("%s made no RTF that can be combined."), x$batch), "warning")
      now <- NULL
    }
    cmb(now)
  })
  cmb_lists <- function(rows) {
    shiny::tagList(
      if (identical(attr(rows, "spec"), "study")) shiny::div(
        class = "alert alert-warning py-1 px-2 small mb-2",
        t("This run has no copy of its SPEC that can be read: the titles and numbers are those of the study's SPEC as it is now.")),
      .combine_panes(rows, sets = batch_sets(rv$p), t = t))
  }
  output$batch_combine_list <- shiny::renderUI({
    x <- cmb()
    if (is.null(x)) return(NULL)
    if (is.null(x$rows)) {
      return(shiny::div(class = "d-flex flex-column align-items-center justify-content-center h-100",
                        shiny::div(class = "spinner-border text-secondary", role = "status"),
                        shiny::div(class = "small text-muted mt-2", t("Reading the run's reports..."))))
    }
    shiny::tagList(cmb_lists(x$rows),
                   shiny::tags$script("document.getElementById('batch_combine_ok').disabled = false;"))
  })
  shiny::observeEvent(input$batch_combine_ids, {
    x <- cmb()
    if (is.null(x) || is.null(x$rows)) return()
    ids <- as.character(unlist(input$batch_combine_ids$ids))
    if (!length(ids)) return(notify(t("Choose the reports to combine: the right list is empty."), "warning"))
    txt <- function(id) trimws(input[[id]] %||% "")
    cover <- if (isTRUE(input$batch_combine_cover)) {
      cv <- list(title = txt("batch_combine_cover_title"), subtitle = txt("batch_combine_cover_subtitle"),
                 date = txt("batch_combine_cover_date"), version = txt("batch_combine_cover_version"))
      cv[nzchar(unlist(cv))]
    }
    args <- list(output_ids = ids, toc = isTRUE(input$batch_combine_toc),
                 toc_title = if (isTRUE(input$batch_combine_toc)) txt("batch_combine_toc_title"),
                 cover = cover,
                 book_page = if (isTRUE(input$batch_combine_book) && nzchar(txt("batch_combine_book_page")))
                   txt("batch_combine_book_page"))
    shiny::removeModal()
    key <- guarded(.combine_bg_start(current_study(), x$batch, args))
    if (is.null(key)) return()
    combine_mine(union(combine_mine(), key))
    # (a notice for a while, not one that stays: the done notice says the
    # rest; taken away then if still up)
    shiny::showNotification(sprintf(t("Combining the reports of %s in the background: you will be told when it is done."), x$batch),
                            type = "message", duration = 10, id = paste0("batch_combining_", x$batch))
  })
  # the combinings this session started: said when each ends
  shiny::observe({
    mine <- combine_mine()
    if (!length(mine)) return()
    left <- character()
    for (key in mine) {
      res <- .combine_bg_result(key)
      if (is.null(res)) {
        left <- c(left, key)
        next
      }
      shiny::removeNotification(paste0("batch_combining_", res$batch))
      if (!is.null(res$error)) {
        notify(sprintf(t("The reports of %s could not be combined: %s"), res$batch, res$error), "error")
        next
      }
      combine_done(res)
      shiny::showNotification(shiny::tagList(
        paste(c(sprintf(t("The reports of %s are combined: %d reports in %s."), res$batch,
                        NROW(res$included), basename(res$file)), .left_out_text(res$not_run, t)), collapse = " "),
        if (isTRUE(app_local())) shiny::tags$div(shiny::actionLink("batch_combined_open", t("Open it")))),
        type = if (length(res$not_run)) "warning" else "message", duration = 20, id = "batch_combined")
    }
    shiny::isolate(combine_mine(left))
    if (length(left)) shiny::invalidateLater(1000)
  })
  shiny::observeEvent(input$batch_combined_open, {
    res <- combine_done()
    if (is.null(res) || !file.exists(res$file)) return(notify(t("No combined file to open."), "warning"))
    why <- .ai_open_file(normalizePath(res$file), getOption("tflplanner.open_folder", .external_browser))
    if (!is.null(why)) notify(sprintf(t("The RTF could not be opened (%s): it is %s"), why, res$file), "warning")
  })
  shiny::observeEvent(input$batch_compare, {
    d <- batches()
    if (nrow(d) < 2L) return(notify(t("Two official runs are needed to compare."), "warning"))
    i <- run_row()
    # the run chosen; else the newest that ended
    ended <- which(d$state %in% c("done", "failed"))
    b <- d$batch[if (length(i)) i[1L] else if (length(ended)) ended[1L] else 1L]
    a <- .batch_previous(d, b)
    if (is.na(a)) a <- setdiff(d$batch, b)[1L]
    ch <- cmp_labels(d)
    shiny::showModal(shiny::modalDialog(
      title = t("Compare official runs"), size = "l", easyClose = TRUE,
      shiny::div(
        class = "d-flex flex-wrap gap-3 align-items-end",
        shiny::selectInput("cmp_against", t("Earlier run"), ch, a, width = "22rem"),
        shiny::span(class = "pb-3", "\u2192"),
        shiny::selectInput("cmp_batch", t("Later run"), ch, b, width = "22rem")),
      shiny::uiOutput("cmp_summary"),
      shiny::checkboxInput("cmp_all", t("Show everything compared (not only what changed)"), FALSE),
      DT::DTOutput("cmp_table"),
      footer = shiny::tagList(
        shiny::downloadButton("cmp_csv", t("Download (CSV)"), class = "btn-sm"),
        shiny::modalButton(t("Close")))))
  })
  cmp_result <- shiny::reactive({
    shiny::req(input$cmp_batch, input$cmp_against)
    if (identical(input$cmp_batch, input$cmp_against)) return(NULL)
    tryCatch(compare_batches(current_study(), input$cmp_batch, input$cmp_against),
             error = function(e) e)
  })
  cmp_result_labels <- function(x) {
    lab <- c(identical = t("identical"), `same but the time` = t("same but the time"),
             `same object` = t("same object"), different = t("different"),
             `not made` = t("not made"), new = t("new"), added = t("added"),
             removed = t("removed"), changed = t("changed"), `not kept` = t("not kept"))
    ifelse(x %in% names(lab), lab[x], x)
  }
  output$cmp_summary <- shiny::renderUI({
    r <- cmp_result()
    if (is.null(r)) return(shiny::p(class = "small text-muted", t("Choose two different runs.")))
    if (inherits(r, "error")) return(shiny::p(class = "small text-danger", .error_text(r, t)))
    ch <- attr(r, "changed")
    nk <- unique(r$kind[r$result == "not kept"])
    kind_lab <- c(data = t("data"), code = t("code"))
    few <- function(v) {
      v <- basename(v)
      if (length(v) > 4L) paste0(paste(v[1:3], collapse = ", "), sprintf(t(", ... (%d)"), length(v)))
      else paste(v, collapse = ", ")
    }
    n_out <- sum(r$kind == "output")
    shiny::div(
      class = "small mb-2",
      shiny::div(shiny::strong(t("Inputs changed:")), " ",
                 if (length(ch$inputs)) few(ch$inputs) else t("none"),
                 if (length(nk)) shiny::span(class = "text-muted", sprintf(
                   t(" (%s not kept by both runs)"), paste(kind_lab[nk], collapse = ", ")))),
      shiny::div(shiny::strong(t("Results changed:")), " ",
                 if (length(ch$outputs)) sprintf(t("%d of %d: %s"), length(ch$outputs), n_out,
                                                 few(ch$outputs))
                 else sprintf(t("none of %d"), n_out)))
  })
  output$cmp_table <- DT::renderDT({
    r <- cmp_result()
    shiny::req(is.data.frame(r))
    # what changed only (an input not kept is said above the table)
    if (!isTRUE(input$cmp_all)) {
      r <- r[!r$result %in% c("identical", "same but the time", "same object", "not kept"), ,
             drop = FALSE]
    }
    shiny::validate(shiny::need(nrow(r) > 0L, ""))
    v <- data.frame(a = t(c(data = "data", code = "code", output = "output")[r$kind]),
                    b = r$file, c = cmp_result_labels(r$result), stringsAsFactors = FALSE)
    names(v) <- t(c("Kind", "File", "Compared"))
    .dt(v, selection = "none")
  })
  output$cmp_csv <- shiny::downloadHandler(
    filename = function() paste0("compare_", input$cmp_against, "_", input$cmp_batch, ".csv"),
    content = function(file) {
      r <- cmp_result()
      if (!is.data.frame(r)) r <- data.frame(kind = character(), file = character(),
                                             result = character())
      utils::write.csv(r, file, row.names = FALSE)
    })
  shiny::observeEvent(input$batch_open, {
    if (!isTRUE(app_local())) return()
    d <- batches()
    i <- run_row()
    if (!length(i)) {
      .open_folder(file.path(rv$study$path, study_layout()[["runs"]]))
    } else .open_folder(d$path[i])
  })
  # A run this session did not start, or lost (the app restarted, another
  # session, R): what it writes when it ends -- a batch's run.csv and
  # batch.txt -- is watched (the screens read the latest runs, not the
  # working output/), and only what changed follows it, without a reload and
  # without drawing the page again (#9184): the report list's marks in
  # place, the ARD's state (the builder reads a table's ARD then), the Runs
  # tab, when a batch ended
  runs_ver <- shiny::reactiveVal(0L)
  run_files <- shiny::reactivePoll(3000, session, checkFunc = function() {
    s <- shiny::isolate(rv$study)
    if (is.null(s)) return(NULL)
    .run_files_stamp(s$path)
  }, valueFunc = function() {
    s <- shiny::isolate(rv$study)
    if (is.null(s)) NULL else .run_files_stamp(s$path)
  })
  run_files_seen <- new.env()
  shiny::observe({
    stamp <- run_files()
    s <- shiny::isolate(rv$study)
    if (is.null(stamp) || is.null(s)) return()
    key <- s$path
    before <- run_files_seen[[key]]
    run_files_seen[[key]] <- stamp
    # the first look at a study is no change
    if (is.null(before) || identical(before, stamp)) return()
    shiny::isolate({
      # the ARD's state again, every report's, once when a run has ended
      ended <- !identical(before[["runs"]], stamp[["runs"]]) ||
        !identical(before[["done"]], stamp[["done"]])
      if (ended) {
        st <- tryCatch(ard_status(current_study()), error = function(e) NULL)
        now <- if (!is.null(st)) stats::setNames(paste(st$state, st$built), st$output_id)
        was <- run_files_seen[[paste0(key, "|ard")]]
        run_files_seen[[paste0(key, "|ard")]] <- now
        id <- current() %||% ""
        if (ended || !identical(now[id], was[id])) ard_state_ver(ard_state_ver() + 1L)
      }
      if (ended) runs_ver(runs_ver() + 1L)
      p <- rv$p
      if (!is.null(p)) {
        m <- tryCatch(.report_marks(p, current_study()), error = function(e) NULL)
        old <- run_marks()
        if (!is.null(m) && !identical(m, old$marks)) {
          mark_clock$n <- mark_clock$n + 1
          run_marks(list(seq = mark_clock$n, marks = m))
        }
      }
    })
  })
  # (for the tests: what a run in the background changes, and what it must not)
  session$userData$run_end <- list(marks = run_marks, rows = picker_rows,
                                   view = outputs_view, runs_ver = runs_ver,
                                   ard_state_ver = ard_state_ver)
  shiny::observe({
    px <- rv$job
    if (is.null(px)) return()
    if (px$is_alive()) {
      shiny::invalidateLater(1000)
      return()
    }
    rc <- px$get_exit_status()
    shiny::isolate({
      # an official run: how it went, from its batch folder -- the run's own
      # study's, whichever is open now (and named then)
      other <- !identical(rv$job_study, rv$study$meta$study_id)
      of <- if (other) list(path = rv$job_path) else rv$study
      said <- function(x) if (other && !is.null(rv$job_study)) paste0(rv$job_study, ": ", x) else x
      b <- if (!is.null(rv$job_batches_before) && !is.null(of$path)) {
        d <- tryCatch(list_batches(of), error = function(e) NULL)
        if (!is.null(d)) d[!d$batch %in% rv$job_batches_before, , drop = FALSE][1L, ]
      }
      if (!is.null(b) && !is.na(b$batch) && b$state %in% c("done", "failed")) {
        took <- .elapsed_text(difftime(as.POSIXct(b$finished, format = "%Y-%m-%d %H:%M:%S"),
                                       as.POSIXct(b$started, format = "%Y-%m-%d %H:%M:%S"),
                                       units = "secs"))
        # (in the list's words: its reports and their ARDs, not programs)
        n <- .run_counts(b$path)
        left_out <- .run_left_out(b$path)
        notify(said(paste(c(if (b$state == "done") {
          sprintf(t("The official run is done: %d reports and %d ARDs without error (%s, %s)."),
                  n$reports, n$ards, took, b$batch)
        } else {
          sprintf(t("The official run ended with errors: %d of %d programs failed (%s, %s)."),
                  b$errors, b$programs, took, b$batch)
        }, .left_out_text(left_out, t)), collapse = " ")),
        if (b$state == "done" && !length(left_out)) "message" else "warning")
        # (what the programs warned of: issues.csv, not only a count in batch.txt)
        w <- n$warnings
        if (nrow(w)) {
          notify(said(sprintf(t("%d warning(s) in the run (Runs: the run's issues): %s"), nrow(w),
                              paste(utils::head(paste0(w$output_id, ": ", w$text), 3L), collapse = " / "))),
                 "warning")
        }
      } else {
        # (an official run that ended before its run folder: its output says why, in a box
        # on this page until closed or the next run starts; the guard's sentence is in it)
        out <- rv$job_out
        lines <- if (!is.null(out) && file.exists(out)) tryCatch(readLines(out, warn = FALSE, encoding = "UTF-8"),
                                                                error = function(e) character())
        if (!identical(rc, 0L) && length(lines) && identical(rv$job_kind, "official")) {
          rv$run_why <- list(why = .run_ended_why(lines, t), study = rv$job_study)
          shiny::removeNotification("tflplanner-child-guard")
        } else {
          # (an official run that made no run folder and said nothing was not started)
          not_started <- identical(rv$job_kind, "official") && is.numeric(rc) && !is.na(rc) && rc != 0L
          notify(sprintf(if (identical(rc, 0L)) t("Finished: %s") else if (not_started)
                           t("The run was not started (no run folder was made): %s") else
                           t("Finished with errors: %s"), rv$job_what),
                 if (identical(rc, 0L)) "message" else "warning")
        }
      }
      if (length(rv$job_programs)) notify(said(paste(rv$job_programs, collapse = " ")), "warning")
      rv$job_programs <- NULL
      rv$job_batches_before <- NULL
      rv$job_out <- NULL
      rv$job <- NULL
      rv$job_kind <- NULL
      rv$job_study <- NULL
      rv$job_path <- NULL
      rv$status_ver <- rv$status_ver + 1L
      rv$ard_ver <- rv$ard_ver + 1L
    })
  })
  shiny::observeEvent(input$run_why_close, rv$run_why <- NULL)
  output$job <- shiny::renderUI({
    if (is.null(rv$job)) return(if (!is.null(rv$run_why) && identical(rv$run_why$study, rv$study$meta$study_id)) .run_ended_why_ui(rv$run_why$why, "run_why_close"))
    shiny::div(class = "alert alert-info py-2 small my-2",
               shiny::span(class = "spinner-border spinner-border-sm me-2"),
               sprintf(t("Running %s ..."), rv$job_what),
               lapply(rv$job_programs, shiny::div))
  })
  # a study opened with its official run going on (started before this
  # app, or by another): the app follows it as one it started
  # (looked for at each save too: one that draws nothing does not give
  # rv$study anew, R/app_values.R)
  shiny::observeEvent(list(rv$study, rv$save_ver), {
    if (!is.null(rv$job) || is.null(rv$study)) return()
    rec <- tryCatch(.live_run(rv$study$meta$study_id), error = function(e) NULL)
    if (is.null(rec)) return()
    rv$job_batches_before <- strsplit(rec$before %||% "", "|", fixed = TRUE)[[1L]]
    rv$job <- .attach_run(rec)
    rv$job_out <- if (!is.null(rec$out) && !is.na(rec$out) && nzchar(rec$out)) rec$out
    rv$job_kind <- "official"
    rv$job_study <- rec$study_id
    rv$job_path <- rec$path
    rv$job_what <- sprintf(t("the official run (started %s)"), substr(rec$started, 12L, 16L))
  }, ignoreNULL = TRUE)
  # a preview stops with the session; an official run goes on by itself
  session$onSessionEnded(function() {
    px <- shiny::isolate(rv$job)
    if (!is.null(px) && !identical(shiny::isolate(rv$job_kind), "official") &&
        px$is_alive()) px$kill()
  })
  .srv_keep(environment())
}

# the Data tab's preview header: "Preview", or "Preview: ADSL" with the name (`t` the translator)
.data_preview_title <- function(name = NULL, t = tr) {
  name <- trimws(as.character(name))
  if (length(name) != 1L || is.na(name) || !nzchar(name)) return(t("Preview"))
  sprintf(t("Preview: %s"), name)
}

# The Run tab's Why: what makes a report no finished one; of a failed run its
# first error line, cut to the column, whole on hover (nothing when it said
# none: the state says it failed).  HTML
.run_why <- function(d, word, t) {
  esc <- function(x) htmltools::htmlEscape(x, attribute = TRUE)
  # (a listing has no analyses to miss)
  label <- .status_labels[d$status]
  label[d$status %in% "todo" & rep_len(d$type %||% "", nrow(d)) %in% "listing"] <- "Not defined yet"
  say <- esc(paste0(t(unname(label)), .why_text(d$why %||% rep("", nrow(d)), t)))
  line <- trimws(sub("\n.*", "", ifelse(is.na(d$error), "", d$error)))
  cut <- sprintf('<span class="d-inline-block text-truncate align-bottom" style="max-width: 22em;" title="%s">%s</span>',
                 esc(ifelse(is.na(d$error), "", d$error)), esc(line))
  ifelse(word == "built", "", ifelse(d$status %in% "error", ifelse(nzchar(line), cut, ""), say))
}

# The Run tab's When: the time of the run a report was made by, an outdated
# one's too, on this computer (`local`) a link that opens its RTF, and its
# download.  A report whose last run failed has none.  HTML
.run_when <- function(d, word, local, t) {
  has <- word %in% c("built", "outdated") & !is.na(d$rtf)
  there <- has & !is.na(d$rtf_path) & file.exists(ifelse(is.na(d$rtf_path), "", d$rtf_path))
  esc <- function(x) htmltools::htmlEscape(x, attribute = TRUE)
  # (DT chooses a row on mousedown: the link keeps it to itself)
  link <- sprintf(paste0('<a href="#" class="ms-2 rp-run-open" title="%s" onmousedown="event.stopPropagation();" ',
                         'onclick="event.stopPropagation(); Shiny.setInputValue(\'status_open\', this.dataset.id, ',
                         '{priority: \'event\'}); return false;" data-id="%s">%s</a>'),
                  esc(t("Open the RTF of this run")), esc(d$output_id), esc(t("Open")))
  # (the menu placed by the window: the list scrolls in its card, and would cut it)
  item <- function(what, label) {
    sprintf(paste0('<li><a href="#" class="dropdown-item" onclick="event.preventDefault(); ',
                   "Shiny.setInputValue('status_get', {id: this.closest('[data-id]').dataset.id, what: '%s'}, ",
                   '{priority: \'event\'});">%s</a></li>'), what, esc(label))
  }
  get <- sprintf(paste0('<span class="dropdown ms-2 rp-run-get" data-id="%s" onmousedown="event.stopPropagation();">',
                        '<button type="button" class="btn btn-sm btn-outline-primary py-0 dropdown-toggle" ',
                        'data-bs-toggle="dropdown" data-bs-popper-config=\'{"strategy":"fixed"}\' title="%s" ',
                        'aria-expanded="false" aria-label="%s"><i class="fas fa-download"></i></button>',
                        '<ul class="dropdown-menu">%s</ul></span>'),
                 esc(d$output_id), esc(t("Download")), esc(t("Download")),
                 paste0(item("rtf", "RTF"), item("zip", t("ZIP (RTF, R, ARD, log)"))))
  paste0(ifelse(has, sprintf('<span class="text-nowrap">%s</span>', d$rtf), ""),
         ifelse(local & there, link, ""), ifelse(there, get, ""))
}
