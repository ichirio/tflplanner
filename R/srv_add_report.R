# app_server(): add report -- moved from R/app.R as it was.  Run in
# app_server()'s environment (.srv_part()); what it makes is copied back
# there for the parts after it (.srv_keep()).
# A report's analysis set as its file says it (A2-T, canon 11-15: the
# `population:` of its data -- a data map's key, a template's set argument,
# the set its subjects rows carry -- tflspec::tfl_report_set(); `study` the
# study's spec, whose copies of the templates it reads); NA none
.o_population <- function(o, study = NULL) {
  if (!is.list(o)) return(NA_character_)
  # (a report the screens draw half made: no set rather than an error)
  v <- tryCatch(as.character(tflspec::tfl_report_set(o, study))[1L], error = function(e) NA_character_)
  if (is.na(v) || !nzchar(v)) NA_character_ else v
}
# A report's analysis set set (NA: taken out) where tfl_report_set() reads
# it, never in `common:` (tflspec::tfl_set_report_set(); `study` the
# study's spec, for a template that fills its set from no argument)
.o_set_population <- function(o, population, study = NULL) {
  has <- length(population) && !is.na(population[1L]) && nzchar(population[1L])
  # (a report with no data row yet: its set on the subjects row made for it,
  # the same for every kind)
  if (has && !length(o$data) && !length(o$ard$analysis_data) && is.null(o$template)) {
    o$data <- list(list(id = "adsl_sub", from = "adsl", population = population[1L]))
  }
  o <- tflspec::tfl_set_report_set(o, if (has) population[1L] else NA_character_, study)
  # (the `data:` and the `common:` left empty taken out)
  if (is.list(o$data) && !length(o$data)) o$data <- NULL
  if (is.list(o$common) && !length(o$common)) o$common <- NULL
  o
}
.srv_add_report <- function() {
  # (the new report opened in the editor, said: the page changes tab after
  # OK, #1203 G8)
  added_note <- function(id) notify(sprintf(t("Added %s: it is open in Make a report."), id))
  shiny::observeEvent(input$add_ok, {
    # (refused: the page's "Loading ..." its click put up taken away again,
    # the dialog left open -- it stood behind the dialog, #1203 G8)
    refused <- add_refused
    # (OK is never greyed out: an empty ID says so and marks the field, 3-2-10)
    # (the description is the report's title, `label:`: every report has one)
    if (!dlg_require(c(modal_id = t("Report ID (output_id)"), modal_desc = t("Description")),
                     extra = tpl_missing_ids())) return(refused())
    # (the ID as typed, the spaces around cut)
    id <- trimws(input$modal_id)
    # (pressed twice: only the "Loading ..." the second click put up to go)
    if (identical(dlg_made$id, id)) return(session$sendCustomMessage("rp-report-ready", TRUE))
    # (an ID the list has: refused here, naming it, 2-3-1)
    taken <- tryCatch(.check_id_free(rv$p, id), error = function(e) e)
    if (inherits(taken, "error")) {
      refused()
      return(notify(.error_text(taken, t), "error"))
    }
    d <- trimws(input$modal_desc)
    desc <- if (nzchar(d)) d else NA
    # (templates that cannot go together: tflspec's error, nothing made, 2-4-7-2)
    pk <- tpl_pick_now()
    if (!is.null(pk$error)) {
      refused()
      return(notify(.tpl_pick_error_text(pk$error, t), "error"))
    }
    style_only <- tpl_style_only()
    if (!style_only && !tpl_check_args()) return(refused())
    # (a new report until the study is saved: the usual cards, empty -- #440)
    bnew$ids <- unique(c(bnew$ids, id))
    if (!style_only) return(add_template_report(id, desc))
    # styles only: the report's own cards over them, a report as code
    # (2-4-7-3), written into the spec with their names
    add_style_report(id, desc, pk$name)
  })
  # OK refused: the "Loading ..." its click put up taken away, and the steps
  # of the report shown as they were (the click had set a template's)
  add_refused <- function() {
    session$sendCustomMessage("rp-report-ready", TRUE)
    tpl_mode_send(!is.null(.tpl_of(rv$p, current() %||% "")), loading = FALSE)
  }
  # -- template reports (R/template_report.R, #440) ---------------------------
  tpl_data <- function() .tpl_data_cols(rv$study$path, rv$p)
  tpl_all_cols <- function() unique(unlist(lapply(tpl_data(), names)))
  # an argument's heading: "meaning (name)", its doc in the (i)
  # (.tpl_arg_heading(): its short meaning; the doc itself when it has none)
  # `lab`: another label in place of the argument's own (a data row's field,
  # which the argument is the value of), the argument's name marked after it
  tpl_label <- function(prm, key = NULL, lab = NULL) {
    short <- .tpl_arg_short(prm, t)
    # (as a card's field labels itself: its meaning, then its (name) small, builder_label())
    lab <- if (is.null(lab)) builder_label(.tpl_arg_heading(prm, t), prm$name, "arg", lang) else {
      shiny::tagList(lab, " ", shiny::tags$code(
        class = "rp-dc-arg", title = t("The template's argument this value is written to"),
        paste0("{", prm$name, "}")))
    }
    # (the help: tflspec's Japanese when it gives one, .tpl_doc_shown())
    help <- .tpl_doc_shown(prm, t, lang)
    # (a pick of the study's populations: ADSL's Y/N flags no population
    # says, told in its (i) -- not offered, #868)
    flags <- if (.field_tpl_offers(prm, "populations")) tpl_flags_text()
    shiny::span(lab, if (isTRUE(prm$required)) shiny::span(class = "rp-req", title = t("Required"), "*"),
                if (!is.null(key)) help_tip(c(.tpl_info_text(help, key, t), flags)) else
                  if ((!is.na(short) && nzchar(help)) || length(flags)) {
                    help_tip(c(if (!is.na(short) && nzchar(help)) help, flags))
                  })
  }
  # the suggestion for a template's argument, from the dialog's data (none: character());
  # `args`: the report's (its dataset pick's value, .tpl_source_dataset()),
  # `dataset` the one its own data steps read
  tpl_suggestion <- function(tpl, arg, params = list(), args = list(), dataset = NULL) {
    .tpl_suggest_for(tpl, arg, tpl_data(), args, if (length(params)) params else .tpl_params(tpl),
                     study = rv$p$spec$study, dataset = dataset)
  }
  # (a report's description, NA for none: the purpose a set is proposed from)
  add_row_desc <- function(id) {
    o <- rv$p$outputs
    if (is.null(id) || is.null(o$description)) return(NA_character_)
    as.character(o$description[match(id, o$output_id)])
  }
  # the input of an argument, by its type (.tpl_type(): the type its
  # definition declares, guessed only when it declares none).  `params`,
  # `args`: the template's parameters and the report's arguments (a levels
  # parameter's variable is another's value).  `say_first`: the dialog's, whose
  # columns field tells the server its rows from the start.  `tpl`: the
  # template's name, for the suggestion of a field that has no value and no
  # default (its placeholder and the top of its choices; never filled in)
  # (the field itself is field_ui()'s template surface, R/field_ui_template.R:
  # this reads what the server knows -- the study's data and populations, the
  # suggestion of a field with no value, a table's series value -- into its
  # field_ctx(), plain values)
  tpl_widget <- function(input_id, prm, value, dataset = NULL, params = list(), args = list(),
                         label = tpl_label(prm), say_first = FALSE, tpl = NULL,
                         none = FALSE, rows = NULL, name = tpl,
                         series = .tpl_series_values(rv$p$spec$study, name)) {
    data <- tpl_data()
    type <- .tpl_type(prm, tpl_all_cols())
    s <- .field_tpl_shown(value, prm)
    fc <- field_ctx("template", lang = lang, label = label, prm = prm, data = data,
                    dataset = dataset, populations = if (type %in% c("pick", "picks")) pop_choices(),
                    params = params, args = args, rows = rows, say_first = say_first, none = none)
    # (the suggestion of a field with no value, grey: columns and levels
    # from the dialog's data; a required pick of the study's populations
    # from the report's purpose; a required pick of a variable's values
    # (its choices word levels(...): a parameter's PARAMCD) from those
    # values -- the only one is its value)
    blank <- !is.null(tpl) && .tpl_blank(s$shown)
    fc$suggest <- switch(type,
      vars = , var = , chips = , levels = if (blank) {
        tpl_suggestion(tpl, prm$name, params, args, dataset)
      } else character(),
      pick = if (isTRUE(prm$required) && blank && .field_tpl_offers(prm, "populations")) {
        .tpl_suggest_population(rv$p, tpl, add_row_desc(shiny::isolate(current())))
      } else if (isTRUE(prm$required) && .field_tpl_offers(prm, "levels") && !length(as.character(s$shown))) {
        u <- unique(as.character(unlist(.field_tpl_pick_choices(prm, fc))))
        u <- u[!is.na(u) & nzchar(u)]
        fc$choices <- c("", u)
        structure(u, use = TRUE)
      } else character(),
      character())
    # (a !series default: the series' value shown light, as candidates --
    # only an entry typed over is the report's, canon 1.39)
    if (identical(type, "table") && !s$unset && !is.null(name)) {
      fc$candidates <- .tpl_series_value(rv$p$spec$study, name, prm, series)
    }
    field_ui(input_id, prm$name, prm, value, fc)
  }
  # The new report's dialog: the templates of each kind, a searchable list
  # with a line on each; the required arguments of each template, below it
  # -- all drawn with the dialog (shown by the choice in the page itself:
  # nothing is waited for from the server)
  tpl_input <- function(kind) paste0("modal_tpl_", kind)
  # (a series template's name has a "/": an id of letters, digits and _)
  tpl_arg_id <- function(nm, a) paste0("mtpl_", .tpl_id_part(nm), "__", .tpl_id_part(a))
  # (the templates picked, in their order, 2-4-7)
  tpl_picks <- function() {
    v <- input[[tpl_input(input$modal_type %||% "table")]]
    v <- as.character(v %||% character())
    v[!is.na(v) & nzchar(v)]
  }
  # (... as one name and whether they go together, .tpl_pick())
  tpl_pick_now <- function() .tpl_pick(tpl_picks(), rv$study$path)
  # (... styles only: the report's own cards over them, 2-4-7-3)
  tpl_style_only <- function() {
    v <- tpl_picks()
    length(v) > 0L && all(vapply(v, .tpl_names_style, NA, study_dir = rv$study$path))
  }
  # The template whose arguments the dialog asks: the one picked with
  # processing (the styles picked with it have none to ask); NULL for none
  tpl_chosen <- function() {
    v <- tpl_picks()
    v <- v[!vapply(v, .tpl_names_style, NA, study_dir = rv$study$path)]
    if (length(v)) v[[1L]]
  }
  # (whether the dialog's population is asked: a report of styles only)
  output$modal_style_only <- shiny::reactive(tpl_style_only())
  shiny::outputOptions(output, "modal_style_only", suspendWhenHidden = FALSE)
  # (templates that cannot go together: said under the list as they are
  # picked, 2-4-7-2)
  output$modal_tpl_error <- shiny::renderUI({
    err <- tpl_pick_now()$error
    if (!is.null(err)) shiny::div(
      class = "alert alert-danger py-1 small", role = "alert",
      .tpl_pick_error_text(err, t),
      # (tflspec's own words, for the one who asks)
      shiny::tags$details(class = "mt-1", shiny::tags$summary(t("tflspec's message")),
                          shiny::tags$code(class = "small", err)))
  })
  # (what is the same for every study, read while the study list is on the
  # screen: R/warm_shared.R; a study opened ends it)
  shared_warm_on <- function() {
    if (session$isClosed() || shiny::isolate(has_study())) return(invisible(NULL))
    if (!.warm_shared_one()) later::later(shared_warm_on, 0.05)
    invisible(NULL)
  }
  if (!identical(Sys.getenv("TESTTHAT"), "true")) {
    session$onFlushed(function() later::later(shared_warm_on, 0.3), once = TRUE)
  }
  # What the other tabs show, made behind the first screen of a study opened:
  # one queue, in the order the tabs are likely to be opened, a piece at a
  # time, the page answering between.  A tab opened before its turn makes its
  # own part itself.  A step gives TRUE when it has no piece left; one that
  # stops is dropped, the next ones go on.
  marks_due <- shiny::reactiveVal(FALSE)
  behind_steps <- function(dir) {
    # (`all`: what there is to do, asked when its turn comes; `one`: does one of it)
    each <- function(all, one) {
      left <- NULL
      function() {
        left <<- if (is.null(left)) as.list(all()) else .for_a_while(left, one)
        !length(left)
      }
    }
    list(
      # the programs' states (Runs) and the ARD programs' checksums: a process
      # started when they are not known
      states = function() {
        runs_wait()
        runs_asked(dir)
        TRUE
      },
      # Make a report's list: the ARD definitions' hashes, then the marks -- when
      # that process has ended while it works: they are told by its checksums
      hashes = each(function() .ard_hash_parts(current_study()), .ard_hash_part),
      marks = function() {
        marks_due(runs_wait())
        marks_due() || marks_ahead()
      },
      # the packages and the functions' definitions, when the study was opened
      # before they were read; the table cards' definitions
      shared = function() .warm_shared_one(study = TRUE),
      cards = each(function() grep("^(table_plan|plan_)", names(tflspec::tfl_schema()), value = TRUE), .schema_of),
      # the study's templates (#1086: the dialog's first opening then reads
      # none of them, .tpl_warm())
      templates = each(function() .tpl_warm_names(dir), function(nm) .tpl_warm_one(dir, nm)))
    # (not here: what checks the study's whole ARD definition -- the ARD step's
    # check, the setup files of a data step's result.  One call of over a
    # second: made when that tab is opened)
  }
  behind_run <- function(dir, steps) {
    if (session$isClosed() || !length(steps) || !identical(shiny::isolate(rv$study$path), dir)) {
      return(invisible(NULL))
    }
    if (isTRUE(.behind_one(names(steps)[1L], shiny::isolate(steps[[1L]]()), stopped = TRUE))) steps <- steps[-1L]
    if (length(steps)) later::later(function() behind_run(dir, steps), 0.05)
    invisible(NULL)
  }
  # (the record the process that works out the programs' states wrote is taken
  # in when it ends: asked every second while it runs)
  runs_asked <- shiny::reactiveVal(NULL)
  shiny::observe({
    shiny::req(runs_asked(), identical(runs_asked(), rv$study$path))
    due <- marks_due()
    if (runs_wait()) return(shiny::invalidateLater(1000))
    if (due) behind_run(runs_asked(), list(marks = marks_ahead))
    marks_due(FALSE)
  })
  shiny::observeEvent(rv$study$path, {
    dir <- rv$study$path
    marks_due(FALSE)
    session$onFlushed(function() later::later(function() behind_run(dir, behind_steps(dir)), 0.3), once = TRUE)
  })
  tpl_modal_ui <- function() {
    # (the list as a tree: the kind's templates by what each extends, then
    # page and look, spec 2-4-7-1)
    rows <- .tpl_tree_rows(shiny::isolate(rv$study$path))
    ser <- .tpl_series_templates()
    trees <- stats::setNames(lapply(report_types(), .tpl_tree, rows = rows), report_types())
    desc <- function(n) {
      d <- .tpl_desc_of(n, ser)
      if (!nzchar(d)) d <- rows$label[match(n, rows$name)] %||% ""
      if (is.na(d) || !nzchar(d)) "" else t(d)
    }
    # (the dialog asks no argument: they are put in the builder after the
    # report is added, spec 2-4-1 -- 2026-12-22)
    lines <- lapply(trees, function(tr) tr$name[tr$selectable])
    # (the list's heading once, its order's switch under it, then the list
    # of the kind shown)
    shiny::tagList(
      shiny::tags$label(class = "control-label mb-0", t("Template (template)")),
      .tpl_tree_order_input(t), lapply(report_types(), function(kind) {
      shiny::conditionalPanel(
        sprintf("input.modal_type == '%s'", kind),
        if (!length(lines[[kind]])) {
          shiny::div(class = "alert alert-secondary py-1 small",
                     t("No template of this kind."))
        } else .tpl_tree_input(tpl_input(kind), NULL, trees[[kind]], kind, t, desc = desc))
    }),
    shiny::uiOutput("modal_tpl_error"))
  }
  # ADSL's Y/N flags no study population says, told in the (?) of a report's
  # set control (the Create dialog's, the data step's), not as lines under
  # it: not offered -- a flag that is an analysis set is registered in the
  # study first (#868, codex review 9).  NULL when there are none.
  tpl_flags_text <- function() {
    fl <- .tpl_flags_undefined(tpl_data()[[tflspec::.subject_data()]], .study_rows(rv$p, "populations"))
    if (!length(fl)) return(NULL)
    sprintf(t("ADSL's Y/N flags %s are not study populations: a flag that is a real analysis set is registered as a study population (spec/data.yml populations) first, then chosen here."),
            paste(fl, collapse = ", "))
  }
  # Create: a template not chosen is named and marked when it is pressed
  # (it is never greyed out, 3-2-10); the template's arguments are the
  # builder's (2-4-1)
  tpl_missing_ids <- function() tpl_input(input$modal_type %||% "table")
  # TRUE when a template is chosen; else its list is named and marked, and
  # nothing is made
  tpl_check_args <- function() {
    if (!is.null(tpl_chosen())) return(TRUE)
    f <- stats::setNames(t("Template"), tpl_input(input$modal_type %||% "table"))
    dlg_require(f, extra = tpl_missing_ids())
  }
  # (a required argument named in the head: its step shown, the page then
  # scrolls to its field)
  shiny::observeEvent(input$tpl_goto_missing, {
    to <- input$tpl_goto_missing
    bslib::nav_select("step", to$step)
    # (its step may still be to be drawn: looked for until it is there)
    session$sendCustomMessage("rp-into-view", to$field)
  })
  # the report head's mark of the template: "Template: tflspec_v1/f_km", or
  # "Report template: <name> (layout: <name>)"
  tpl_head_link <- function(id) {
    tp <- .tpl_of(rv$p, id)
    if (is.null(tp)) return(NULL)
    # (one made on a layout names it, 2-4-5)
    layout <- .tpl_layout_of(tp$name, .tpl_tree_rows(rv$study$path, of = tp$name))
    shiny::tags$a(
      href = "#", class = "small",
      onclick = "Shiny.setInputValue('tpl_goto_card', Math.random(), {priority: 'event'}); return false;",
      if (is.null(layout)) paste0(t("Template"), ": ", tp$name) else
        sprintf(t("Report template: %s (layout: %s)"), tp$name, layout))
  }
  # a template report made a code one: the template's items, with the
  # study's defaults and the report's own over them, written into the
  # report (tflspec::tfl_template_to_spec()); one way, asked first
  shiny::observeEvent(input$tpl_to_code, {
    id <- current()
    shiny::req(id, !is.null(.tpl_of(rv$p, id)))
    shiny::showModal(shiny::modalDialog(
      title = sprintf(t("Write the processing of %s into the report?"), id),
      shiny::p(t("The template's items are written into the report, with the study's defaults and this report's settings, and edited on the usual cards from then on.")),
      shiny::div(class = "alert alert-warning py-2 small mb-0",
                 t("This cannot be undone: later changes of the template no longer reach this report.")),
      footer = shiny::tagList(shiny::modalButton(t("Cancel")),
                              .btn("tpl_to_code_ok", t("Convert"), class = "btn-primary")),
      easyClose = TRUE))
  })
  shiny::observeEvent(input$tpl_to_code_ok, {
    shiny::removeModal()
    id <- current()
    shiny::req(id)
    p2 <- guarded(.tpl_to_code(rv$p, id))
    if (is.null(p2)) return()
    rv$p <- p2
    bump()
    tpl_mode_send(FALSE, report_kind(), id = id)
    # (its cards drawn at once: a table's preview makes the ARD they read)
    if (identical(report_kind(), "table")) preview_by_itself(id)
    notify(sprintf(t("The processing of %s is written in the report now: its items are on the usual cards (save to keep it)."), id))
  })
  shiny::observeEvent(input$tpl_goto_card, {
    go(switch(report_kind(), listing = "lf", figure = "content", "tables"))
    session$onFlushed(function() session$sendCustomMessage("rp-tpl-card-show", TRUE), once = TRUE)
  })
  # the page told at once that a report is being opened, and whether it is
  # a template report (.tpl_js): its steps hidden until drawn
  # (`ready`: "Loading ..." taken away after this flush; a report being
  # added waits for its own -- tpl_pending)
  tpl_pending <- new.env()
  tpl_mode_send <- function(tpl, kind = "", loading = TRUE, ready = loading, id = NULL) {
    session$sendCustomMessage("rp-tpl-mode", list(tpl = isTRUE(tpl), loading = loading, id = id))
    if (ready) tpl_ready_send()
  }
  # "Loading ..." taken away once the flush now running is done; a
  # template report's when its card is drawn (tpl_ready$id)
  tpl_ready <- new.env()
  # a new template report: its preview (ARD and table) made once its card
  # is on the page -- never before it
  tpl_autoprev <- new.env()
  tpl_autoprev_go <- shiny::reactiveVal(NULL)
  shiny::observeEvent(tpl_autoprev_go(), {
    id <- tpl_autoprev_go()
    tp <- .tpl_of(rv$p, id %||% "")
    if (identical(id, current()) && !is.null(tp) && !length(.tpl_missing_report(rv$p, id))) {
      preview_by_itself(id)
    }
  })
  tpl_ready_send <- function() {
    session$onFlushed(function() {
      if (session$isClosed()) return()
      session$sendCustomMessage("rp-report-ready", TRUE)
      card_out(shiny::isolate(current()))
      # (the next flush at once, not at the next thing that wakes the app)
      later::later(function() NULL)
    }, once = TRUE)
  }
  # The report whose card is on its way to the page.  What nobody looks at
  # yet (the data step's code and its run, the closed analysis step's form)
  # waits for it: made before, it held the card back 0.6 s
  card_out <- shiny::reactiveVal(NULL)
  shiny::observeEvent(current(), {
    id <- current()
    # (a report being added: the page waits for it, whatever comes first)
    if (!is.null(tpl_pending$id)) {
      if (!identical(id, tpl_pending$id)) return()
      tpl_pending$id <- NULL
      .tpl_trace("the report chosen")
      session$onFlushed(function() .tpl_trace("drawn (flush done)"), once = TRUE)
    }
    p <- shiny::isolate(rv$p)
    tpl <- !is.null(id) && !is.null(.tpl_of(p, id))
    kind <- if (is.null(id)) "" else report_info(p, id)$type
    tpl_ready$id <- if (tpl) id
    tpl_parts_open(id, tpl)
    # (chosen in the list of reports: nothing is drawn, nothing waited for)
    load <- !is.null(id) && (!tpl || !isTRUE(tpl_late()) || shiny::isolate(on_make()))
    tpl_mode_send(tpl, kind, loading = load, ready = load && !tpl, id = id)
  }, ignoreNULL = FALSE, priority = 99)
  add_template_report <- function(id, desc) {
    .tpl_trace("OK", start = TRUE)
    # (not made: the page's "Loading ..." taken away again)
    fail <- function(msg, type) {
      add_refused()
      if (!is.null(msg)) notify(msg, type)
    }
    nm <- tpl_chosen()
    if (is.null(nm)) return(fail(t("Choose a template"), "warning"))
    # (the study reads only its own copy of a template, made with the
    # study: nothing is copied here, canon 11-24)
    for (n in tpl_picks()) if (!.tpl_is_copied(rv$study$path, n)) {
      return(fail(sprintf(t("The study has no copy of the template %s: copy it into the study first (tfl_copy_templates())."), n), "error"))
    }
    # (the name written: the template with the styles picked with it, 2-4-7)
    full <- tpl_pick_now()$name %||% nm
    kind <- input$modal_type
    sec <- trimws(input$modal_section %||% "")
    # (the page shows the new report's steps from its first draw)
    tpl_mode_send(TRUE, kind, ready = FALSE, id = id)
    tpl_pending$id <- id
    if (identical(kind, "table")) tpl_autoprev$want <- id
    # (no argument from the dialog: the builder asks them, its head saying
    # the required ones still empty, 2-4-1.  Reports written in full get the
    # template's sample values now, shown in the builder's fields, 2-4-1-7)
    p2 <- guarded({
      o <- .new_template_output(id, kind, list(name = full), rv$p$spec$study,
                                label = if (is.na(desc)) NA_character_ else desc, sample = TRUE)
      .spec_add_template(rv$p, o, label = desc, section = if (nzchar(sec)) sec else NA_character_)
    })
    .tpl_trace("written into the spec")
    if (is.null(p2)) {
      tpl_pending$id <- NULL
      return(tpl_mode_send(!is.null(.tpl_of(rv$p, current() %||% "")), report_kind()))
    }
    after_id_change(p2, id)
    if (!is.null(p2)) {
      go(switch(kind, table = "tables", listing = "lf", figure = "content", "outputs"))
      # (opened on the step of its first required value still empty, its
      # field brought into view: where it is put in, 2-4-1)
      first <- tpl_missing_items(id, p2)
      if (length(first)) {
        bslib::nav_select("step", first[[1L]]$step)
        session$sendCustomMessage("rp-into-view", first[[1L]]$field)
      }
      added_note(id)
    }
  }
  # A report of styles only (2-4-7-3): no template's processing, its own
  # cards over the styles picked -- a report as code, the usual cards empty
  # (#440), its analysis set the dialog's.  `name`: the styles as one name
  # (.tpl_pick()).
  add_style_report <- function(id, desc, name) {
    for (n in tpl_picks()) if (!.tpl_is_copied(rv$study$path, n)) {
      return(notify(sprintf(t("The study has no copy of the template %s: copy it into the study first (tfl_copy_templates())."), n), "error"))
    }
    kind <- input$modal_type
    sec <- trimws(input$modal_section %||% "")
    pop <- input$modal_pop %||% ""
    p2 <- guarded(.spec_add_template(
      rv$p, tflspec::tfl_output(id, kind, template = list(name = name)),
      label = desc, section = if (nzchar(sec)) sec else NA_character_))
    # (a report as code: its set is its data rows', as the code report's
    # below -- styles have no set of their own)
    if (!is.null(p2) && nzchar(pop)) {
      p2 <- guarded(set_report_population(p2, id, pop))
      if (!is.null(p2)) attr(p2, "made") <- attr(p2, "left") <- attr(p2, "left_of") <- NULL
    }
    after_id_change(p2, id)
    if (!is.null(p2)) {
      go(switch(kind, table = "tables", listing = "lf", figure = "content", "outputs"))
      added_note(id)
    }
  }
  # The template's cards: the required arguments and those the report gives
  # above, the others (their defaults, greyed) folded below; each with
  # where its value comes from.  An argument is drawn once, in the step its
  # `step:` names (.tpl_arg_section): data (tpl_card_data), analysis
  # (tpl_card_ard), content (tpl_card, tpl_card_lf, tpl_card_fig) and page
  # (tpl_card_page).  The template itself -- its name, another one, Convert
  # to code -- is the report's, not a step's: one card above the steps
  # (tpl_head), seen from every step.
  tpl_ver <- shiny::reactiveVal(0L)
  # counted when a report's card is drawn anew: what sits in a card (the column
  # header's) is drawn then, not when the card stays on the page (#1529).  Not
  # when the card drawn before it was another report's: what sits in it is
  # then drawn for what it reads of this one
  tpl_new_card <- shiny::reactiveVal(0L)
  # (the report of the card last drawn, by step)
  tpl_carded <- new.env()
  # (a write the page shows already, tpl_write(redraw = FALSE): the card is
  # left as it is while this flush is drawn -- it stands for "drawn as it was",
  # which the page keeps, .tpl_js)
  tpl_held <- FALSE
  # A card is made when its step is open and Make a report is shown, with the
  # template's own card, and kept while its report has not changed; no other
  # is made (8-7-7-1, #1203).  `tpl_part_for`: the report each step may be drawn
  # for; another's step says "Loading ..." until it is opened.
  # `tpl_part_drawn`: the report each step was last drawn for.  Off (option
  # tflplanner.steps_late; in the tests unless asked): all at once
  tpl_part_for <- shiny::reactiveValues()
  tpl_part_drawn <- new.env()
  tpl_parts <- c("data", "ard", "content", "page")
  tpl_late <- function() getOption("tflplanner.steps_late", !identical(Sys.getenv("TESTTHAT"), "true"))
  tpl_step_open <- function() shiny::isolate(if (on_make()) to_make() %||% input$step %||% "data")
  # An edit, a save, a discard draw the open step's card only: a step not
  # shown keeps the card the page has and is due (`tpl_part_due`), drawn when
  # it is opened (`tpl_part_go`) -- the cards nobody sees were a fifth of the
  # wait after an edit (#1203).  `tpl_on_page`: the report, and its template,
  # whose card of the step the page has been sent
  tpl_part_due <- new.env()
  tpl_part_go <- shiny::reactiveValues()
  tpl_on_page <- new.env()
  tpl_page_key <- function(id) {
    tp <- .tpl_of(shiny::isolate(rv$p), id)
    if (!is.null(tp)) paste(c(id, unlist(tp$name)), collapse = "\r")
  }
  tpl_parts_open <- function(id, tpl = TRUE) {
    if (is.null(id)) return(invisible())
    now <- if (tpl && isTRUE(tpl_late())) tpl_step_open() else tpl_parts
    # (the template's own card goes with the step; one drawn for this report
    # before another one was open is not there any more)
    for (s in c("head", tpl_parts)) tpl_part_for[[s]] <- if (s %in% now || (s == "head" && length(now))) id
    invisible()
  }
  # a step opened, or the tab with it: drawn now, if it is not there or has a
  # change to show.  TRUE: nothing of this report was there yet
  tpl_step_show <- function() {
    s <- tpl_step_open()
    id <- shiny::isolate(current())
    if (is.null(id) || !isTRUE(s %in% tpl_parts)) return(FALSE)
    first <- !identical(shiny::isolate(tpl_part_for$head), id)
    for (k in c("head", s)) tpl_part_for[[k]] <- id
    if (isTRUE(tpl_part_due[[s]])) tpl_part_go[[s]] <- (shiny::isolate(tpl_part_go[[s]]) %||% 0L) + 1L
    first
  }
  # (shown now and not before: the page's own word for a tab the server opened
  # comes a round trip later, maybe before the step's)
  make_was <- FALSE
  shiny::observeEvent(on_make(), {
    id <- current()
    was <- make_was
    make_was <<- on_make()
    if (was || !make_was || is.null(id)) return()
    # (its cards are drawn in this flush, the ring goes after it: the content
    # step's own, not open, need not be drawn again)
    if (tpl_step_show()) tpl_mode_send(TRUE, id = id)
  }, priority = 98)
  shiny::observeEvent(input$step, tpl_step_show(), priority = 98)
  tpl_part_wait <- function(id, part) {
    if (identical(tpl_part_for[[part]], id)) return(NULL)
    tpl_part_drawn[[part]] <- NULL
    tpl_on_page[[part]] <- NULL
    tpl_part_due[[part]] <- FALSE
    shiny::p(class = "text-muted my-3 rp-part-wait", t("Loading ..."))
  }
  tpl_obs <- new.env()
  # (a table field's edit that changes what the card shows around it: the
  # report whose card is drawn again once the focus leaves the table)
  tpl_tbl_due <- NULL
  shiny::observeEvent(input$tpl_tbl_left, {
    due <- tpl_tbl_due
    tpl_tbl_due <<- NULL
    if (!is.null(due) && identical(due, current())) tpl_ver(tpl_ver() + 1L)
  })
  # (per report, template and argument: the number of the last card drawn when
  # it was written -- what that card or an older one says as it is bound is the
  # value from before, .tpl_late_say())
  tpl_wrote <- new.env()
  # (and the report of each card drawn, by its number: two reports of one
  # template have the same fields)
  tpl_card_of <- new.env()
  # The cards as last drawn, by step: the report, tpl_ver(), the number of
  # the draw and what was drawn.  A card is drawn again only when something
  # changed in it beside the value of the field just edited (#1203): the page
  # shows that value already, and a card left alone keeps the focus and what
  # is being typed in it.  Asked for by tpl_ver() with no edit (a value
  # refused, Revert ...), it is drawn whatever it holds: the page shows
  # something else then
  tpl_drawn <- new.env()
  tpl_draws <- 0L
  # (the edits being drawn: their report, arguments -- one a tpl_ver(), two
  # fields may come in one flush -- and the last tpl_ver(); NULL: another
  # write, every card is drawn)
  tpl_edited <- NULL
  # (the page may show something else than what was drawn -- a write that
  # draws nothing, one that failed: the next draw is compared with nothing)
  tpl_undrawn <- function() rm(list = ls(tpl_drawn), envir = tpl_drawn)
  # (another report open, or none: the page's cards went with it)
  shiny::observeEvent(current(), {
    tpl_undrawn()
    rm(list = ls(tpl_on_page), envir = tpl_on_page)
    rm(list = ls(tpl_part_due), envir = tpl_part_due)
  }, ignoreNULL = FALSE, priority = 100)
  tpl_hold <- function() {
    tpl_held <<- TRUE
    tpl_undrawn()
    session$onFlushed(function() tpl_held <<- FALSE, once = TRUE)
  }
  # the number of each card last sent to the page
  tpl_sent <- new.env()
  tpl_iid <- function(name, a) paste0("tpl_", .tpl_id_part(name), "__", .tpl_id_part(a))
  # (`population`: the report's analysis set written too, after the arguments --
  # on its subjects row, .o_set_population(); NULL leaves it.  The toc
  # line always follows the report's set as written, also when an argument
  # write moved it, so the list and the designer read the same set)
  # A report written in full stays so: an argument taken back is written at
  # its default, another template's are all written.
  # (`edited`: the argument it is an edit of)
  tpl_write <- function(id, args, name = NULL, redraw = TRUE, population = NULL, edited = NULL) {
    fit <- .header_args_fitted(rv$p, id, args, name %||% .tpl_of(rv$p, id)$name)
    args <- fit$args
    fitted <- NULL
    p2 <- guarded({
      full <- .report_is_full(rv$p, id)
      o <- .tpl_output(rv$p, id, args, name = name)
      if (full) o <- tflspec::tfl_report_params(o, rv$p$spec$study, params = "full")
      if (!is.null(name) && identical(o$kind, "figure")) {
        fitted <- .fig_refit(o, rv$p$spec$study, .fig_base(rv$p$spec$outputs[[id]], rv$p$spec$study)$plot)
        o <- fitted$o
      }
      .write_report_population(rv$p, id, population, output = o)
    })
    if (is.null(p2)) return(invisible(FALSE))
    was <- .tpl_of(rv$p, id)
    now <- .tpl_of(p2, id)
    for (a in union(names(was$args), names(now$args))) {
      if (!identical(was$args[[a]], now$args[[a]])) assign(paste(id, now$name, a), tpl_draws, envir = tpl_wrote)
    }
    if (length(fitted$gone)) {
      notify(sprintf(t("The cards of %s have no place in this template's figure and are taken out."),
                     paste(fitted$gone, collapse = ", ")), "warning")
    }
    if (length(fit$added)) notify(sprintf(t("The column header has a line for %s now."), paste(fit$added, collapse = ", ")))
    if (length(fit$removed)) {
      notify(sprintf(t("The column header's line of %s is taken out."), paste(fit$removed, collapse = ", ")))
    }
    rv$p <- p2
    rv$bver <- rv$bver + 1L
    .status_edited(rv)
    if (redraw) {
      tpl_ver(tpl_ver() + 1L)
      if (!is.null(edited)) {
        tpl_edited <<- list(id = id, a = c(if (identical(tpl_edited$id, id)) tpl_edited$a, edited),
                            ver = shiny::isolate(tpl_ver()))
        session$onFlushed(function() tpl_edited <<- NULL, once = TRUE)
      }
    } else tpl_hold()
    bump()
    tpl_autoprev_try(id)
    invisible(TRUE)
  }
  # (`card`: the number of the card that said `v` as it was bound; NULL, a person's edit)
  tpl_edit <- function(name, a, v, card = NULL) {
    id <- current()
    tp <- .tpl_of(rv$p, id %||% "")
    if (is.null(tp) || !identical(tp$name, name)) return()
    prm <- .tpl_series_default(.tpl_params(name)[[a]], rv$p$spec$study, name)
    type <- .tpl_type(prm, tpl_all_cols())
    # (the field as it is on the page)
    said <- v
    # ("Add all suggested" picked: the suggested names, as the field
    # offered them -- the suggestion moved here with the arguments from the
    # add dialog, 2-4-1)
    if (.tpl_suggest_all %in% v) {
      v <- .tpl_suggest_expand(v, tpl_suggestion(name, a, .tpl_shown(.tpl_params(name)), tp$args))
    }
    # (what the card drew: an echo of it is no edit -- #751 item 2)
    shown <- .tpl_drawn_value(rv$p, id, tp$args, prm)
    # (a switch with no default -- a series template's, from the series -- is drawn
    # off: its first FALSE is what it showed, no edit)
    if (is.null(shown) && identical(type, "flag")) shown <- FALSE
    if (identical(type, "columns") && is.null(.tpl_list_text(shown, prm))) return()
    # (a list the rows cannot show: its YAML text, the text it was drawn with
    # no edit; not YAML, said and the value stays)
    yaml_box <- identical(type, "list") && is.null(.tpl_list_text(shown, prm))
    if (yaml_box && identical(.tpl_yaml_edit(v, shown)$kind, "same")) return()
    if (identical(type, "text") && is.character(v) && length(v) == 1L) {
      # (the text as it was shown: no edit; YAML that does not parse: said, and the value stays)
      sh <- .tpl_drawn_value(rv$p, id, tp$args, prm)
      # (what the card drew, as it came back -- blanks at the edges and all -- is no edit,
      # whatever the field or its default; one typed past a blank at an edge is the
      # same text to the field, as it always was)
      if (!is.null(sh) && (identical(v, .tpl_show(sh)) || identical(trimws(v), .tpl_show(sh)))) return()
      bad <- tryCatch({ .tpl_text_parse(trimws(v)); NULL }, error = function(e) conditionMessage(e))
      if (!is.null(bad)) {
        notify(sprintf(t("%s is not valid YAML, so it is not changed: %s"), a, bad), "error")
        tpl_ver(tpl_ver() + 1L)
        return()
      }
    }
    # (read as the dialog reads it: an empty field is the default, "(none)" !unset)
    val <- tryCatch(.tpl_field_arg(v, type, prm, shown, echo = FALSE), error = function(e) e)
    if (inherits(val, "error")) {
      notify(sprintf(t("%s is not valid YAML, so it is not changed: %s"), a, .error_text(val, t)), "error")
      tpl_ver(tpl_ver() + 1L)
      return()
    }
    # (a field drawn again says its value back: what it shows already --
    # the report's, the study's or the default -- is no edit)
    # (a switch drawn off for its "(none)" says FALSE when drawn: not an edit
    # unless the switch was moved by hand, .tpl_flag_off_drawn(): not as its
    # card is bound, however it was moved before)
    if (.tpl_flag_off_drawn(type, val, shown, if (is.null(card)) input[[paste0(tpl_iid(name, a), "__none")]])) return()
    if (.tpl_table_none_drawn(type, val, shown)) return()
    list_key <- function(z) .tpl_list_text(z, prm) %||% .tpl_yaml_block(z)
    is_cond <- identical(type, "r") && identical(prm$def$input, "condition")
    # (a report's own empty list, `[]`, is drawn as an empty field too)
    empty <- function(z) is.null(z) || (!length(z) && !.is_unset(z))
    same <- if (!is.na(su <- .same_unset(val, shown))) su else if (empty(val) && empty(shown)) {
      TRUE
    } else if (identical(type, "table")) {
      identical(.tpl_table_key(val, prm), .tpl_table_key(shown, prm))
    } else if (type %in% c("list", "columns")) {
      identical(list_key(val), list_key(shown))
    } else if (is.null(val) || is.null(shown)) {
      # (an argument written `~` is drawn empty, and an empty field says so back)
      is.null(val) && is.null(shown)
    } else if (is_cond) {
      # (a condition by the records it keeps, a map by its names too: R/where_map.R)
      .cond_same(val, shown)
    } else identical(as.character(unlist(val)), as.character(unlist(shown)))
    # (a required argument the report does not give yet: the value the field
    # proposes -- the study's, the data's only PARAMCD -- is written when it
    # is chosen; the add dialog asks none, 2-4-1)
    if (same && !is.null(val) && a %in% .tpl_missing(name, tp$args, rv$p$spec$study)) same <- FALSE
    if (same) return()
    # (a card drawn before the field's last write says, as it is bound, the
    # value from before: not an edit -- drawn again, it shows the report's)
    # (nor is what the card of the report shown before says)
    if (.tpl_late_say(card, tpl_wrote[[paste(id, name, a)]]) ||
        (!is.null(card) && !identical(tpl_card_of[[card]] %||% id, id))) {
      tpl_ver(tpl_ver() + 1L)
      return()
    }
    as_key <- function(z) if (.is_unset(z)) .none_word else if (identical(type, "table")) .tpl_table_key(z, prm) else
      if (type %in% c("list", "columns")) list_key(z) else if (is_cond) .cond_key(z) else
      paste(as.character(unlist(z)), collapse = "\n")
    args <- .tpl_set_arg(tp$args, prm, val)
    # (a field emptied that shows its default: nothing to write, and the
    # next draw puts the default back in it)
    if (identical(args, tp$args)) {
      tpl_undrawn()
      return()
    }
    # (the columns field shows its edit already, and a redraw takes the focus
    # from its table: the card is drawn again only when what it shows around
    # the field changes -- the field given or not, its value the template's
    # or the report's own (its badge), the required ones missing.
    # A table field's is put off until the focus leaves the table
    # (tpl_tbl_left): the first value typed into it is never cut off)
    around <- is.null(tp$args[[a]]) != is.null(args[[a]]) ||
      !identical(.tpl_missing(name, tp$args, rv$p$spec$study), .tpl_missing(name, args, rv$p$spec$study)) ||
      (type %in% c("columns", "table") &&
         (a %in% tpl_changed(tp)) != (a %in% tpl_changed(list(name = name, args = args))))
    redraw <- !type %in% c("columns", "table") || (around && !identical(type, "table"))
    # (the "(none)" button is outside the table: drawn again at once)
    if (identical(type, "table") && .is_unset(val)) redraw <- TRUE
    if (around && !redraw) tpl_tbl_due <<- id
    if (isTRUE(tpl_write(id, args, redraw = redraw, edited = a))) {
      # (written otherwise than the field says it -- the analysis set taken
      # out is put back: the card is drawn.  A table says its state, not its
      # value: drawn when it is to be)
      # (a value left at the default is not written and shows as typed; a
      # field emptied is drawn again, to show the default.  A text kept
      # otherwise than typed -- blanks at its edges, YAML put in order -- is
      # put in its field, which stays where it is with the focus)
      kept <- .tpl_of(rv$p, id)$args[[a]]
      empty_now <- is.null(kept) && !any(nzchar(as.character(unlist(said))))
      held <- kept %||% val
      text <- if (!empty_now && !is.null(held) && is.character(said) && length(said) == 1L) {
        .tpl_field_text(held, type, prm)
      }
      if (empty_now || identical(type, "table")) {
        tpl_edited <<- NULL
      } else if (!is.null(text)) {
        if (!identical(text, said)) {
          # (a box of several lines where one line was: drawn)
          if (grepl("\n", text, fixed = TRUE) && !grepl("\n", said, fixed = TRUE)) tpl_edited <<- NULL else
            # (while it still holds what was sent: a text typed since stays)
            .text_unless_typed(session, tpl_iid(name, a), text)
        }
      } else if (!identical(as_key(held), as_key(said))) tpl_edited <<- NULL
    } else tpl_undrawn()
  }
  tpl_observe <- function(name, prm) {
    for (a in names(prm)) {
      key <- paste(name, a)
      if (!is.null(tpl_obs[[key]])) next
      tpl_obs[[key]] <- TRUE
      local({
        a <- a
        iid <- tpl_iid(name, a)
        shiny::observeEvent(input[[iid]], tpl_edit(name, a, input[[iid]], input[[paste0(iid, "__card")]]),
                            ignoreInit = TRUE, ignoreNULL = FALSE)
        # (a switch's "(none)" button: its own input; the switch itself says no more than off)
        shiny::observeEvent(input[[paste0(iid, "__none")]],
                            if (isTRUE(input[[paste0(iid, "__none")]])) tpl_edit(name, a, .none_word),
                            ignoreInit = TRUE)
      })
    }
  }
  shiny::observeEvent(input$tpl_revert, {
    id <- current()
    tp <- .tpl_of(rv$p, id %||% "")
    a <- input$tpl_revert
    if (is.null(tp) || is.null(tp$args[[a]])) return()
    args <- tp$args
    args[[a]] <- NULL
    tpl_write(id, args)
  })
  # another template: the arguments of the same name kept, the others
  # dropped -- said by name before; the report's own items stay.  The
  # report's set is no argument kept or dropped: it stays the report's,
  # written by the one setter where the new template reads it (its data,
  # `common:`, and its `population` argument where it takes one --
  # .write_report_population(); review M12)
  shiny::observeEvent(input$tpl_switch, {
    id <- current()
    tp <- .tpl_from(rv$p, id %||% "")
    to <- input$tpl_switch
    if (is.null(tp) || !length(to) || !nzchar(to) || identical(to, tp$name)) return()
    # (none yet, nothing of its own beside it, its kind's usual styles:
    # nothing to say first)
    styles <- if (is.null(tp$name)) .styles_picked(rv$p$spec$outputs[[id]])
    if (!length(styles) && isTRUE(guarded(.report_empty(rv$p, id)))) return(tpl_choose(id, to))
    to_prm <- .tpl_params(to)
    keep <- tpl_switch_keep(tp, to_prm)
    set <- tpl_switch_set(tp, id)
    drop <- setdiff(tpl_changed(tp), c(keep, tpl_set_args(tp, to_prm)))
    shiny::showModal(shiny::modalDialog(
      title = sprintf(t("Change the template to %s"), to),
      shiny::p(t("Arguments kept:"), " ",
               if (length(keep)) shiny::code(paste(keep, collapse = ", ")) else t("(none)")),
      if (!is.na(set)) shiny::p(sprintf(
        t("Analysis set %s: the report's, kept: the new template takes it where it reads the set."),
        set)),
      shiny::p(t("Arguments dropped:"), " ",
               if (length(drop)) shiny::code(paste(drop, collapse = ", ")) else t("(none)")),
      if (length(styles)) shiny::p(t("The new template's page and look replace:"), " ",
                                   shiny::code(paste(.tpl_name_shown(styles), collapse = ", "))),
      shiny::p(class = "small text-muted", t("The report's own cards are kept.")),
      footer = shiny::tagList(
        shiny::tags$button(type = "button", class = "btn btn-default", `data-bs-dismiss` = "modal",
                           onclick = "Shiny.setInputValue('tpl_switch_cancel', Date.now())",
                           t("Cancel")),
        .btn("tpl_switch_ok", "OK", class = "btn-primary")),
      easyClose = FALSE))
  })
  # (the arguments of the same name the new template shows, but the set:
  # the report's, not an argument to carry.  A default of the old template
  # written out is not carried either, the new one has its own -- but where
  # the new one asks for a value: its source dataset, say)
  tpl_switch_keep <- function(tp, to_prm) {
    asks <- names(to_prm)[vapply(to_prm, function(x) isTRUE(x$required) && is.null(x$default), NA)]
    given <- names(tp$args)[!vapply(tp$args, is.null, NA)]
    carry <- names(tp$args)[names(tp$args) %in% c(tpl_changed(tp), intersect(given, asks))]
    setdiff(intersect(carry, names(.tpl_shown(to_prm))), tpl_set_args(tp, to_prm))
  }
  # (the two templates' arguments of role population: the set, the report's)
  tpl_set_args <- function(tp, to_prm) {
    c(tryCatch(.tpl_role_arg(.tpl_params(tp$name)), error = function(e) NULL), .tpl_role_arg(to_prm))
  }
  tpl_changed <- function(tp) {
    if (is.null(tp$name)) return(character())
    tflspec::.tpl_changed_args(.tpl_write_args(list(name = tp$name), tp$args), rv$p$spec$study)
  }
  # (the report's set, kept over the switch, whatever the two templates say
  # of it: as its file says it, .o_population() -- else, an older file's,
  # the old template's argument of role population (.o_arg_population());
  # NA none.  The setter writes it for the new template: on a figure's data
  # (no join step, canon 11-15), and as its argument of role population
  # where it has one)
  tpl_switch_set <- function(tp, id) {
    o <- rv$p$spec$outputs[[id]]
    pid <- .o_population(o)
    if (is.na(pid)) pid <- .o_arg_population(o)
    if (is.na(pid) || !nzchar(pid)) NA_character_ else pid
  }
  shiny::observeEvent(input$tpl_switch_cancel, tpl_ver(tpl_ver() + 1L))
  # the report SPEC written in full, or with what differs only (3-3-9)
  shiny::observeEvent(input$tpl_params, {
    id <- current()
    form <- input$tpl_params
    if (is.null(id) || is.null(.tpl_of(rv$p, id)) || !form %in% .report_params_forms) return()
    p2 <- guarded(set_report_params(rv$p, id, form))
    if (is.null(p2)) return()
    n <- length(.tpl_of(p2, id)$args)
    if (!identical(p2$spec$outputs[[id]], rv$p$spec$outputs[[id]])) {
      rv$p <- p2
      rv$bver <- rv$bver + 1L
      .status_edited(rv)
      tpl_ver(tpl_ver() + 1L)
      bump()
    }
    notify(sprintf(t("The SPEC writes %d arguments of the template. The output stays the same."), n))
  })
  # may the study's reports use the template `name`?  If not, it is said
  tpl_usable <- function(name) {
    if (.tpl_is_copied(rv$study$path, name)) return(TRUE)
    notify(sprintf(t("The study has no copy of the template %s: copy it into the study first (tfl_copy_templates())."), name), "error")
    tpl_ver(tpl_ver() + 1L)
    FALSE
  }
  # the template of a report that had none (2-4-8-2): from here on as a new
  # report of it -- its cards, and its first preview once nothing is missing
  tpl_choose <- function(id, to) {
    if (!tpl_usable(to)) return(invisible())
    p2 <- guarded(.spec_choose_template(rv$p, id, to))
    if (is.null(p2)) return(tpl_ver(tpl_ver() + 1L))
    # (the set the report had, or the text the TOC gave for one the study does
    # not have: not taken for the template's)
    was <- rv$p$spec$outputs[[id]]
    set <- .o_population(p2$spec$outputs[[id]], p2$spec$study)
    said <- .o_population(was, rv$p$spec$study)
    if (is.na(said) && !is.na(set)) said <- was$tokens$OUTPUT_POPULATION %||% NA_character_
    if (!.is_blank(said) && !identical(said, set)) {
      notify(sprintf(t("The report's analysis set is \"%s\", the template uses %s: check it in the data step."),
                     said, if (is.na(set)) t("(none)") else set), "warning")
    }
    kind <- report_kind()
    tpl_ready$id <- id
    tpl_mode_send(TRUE, kind, ready = FALSE, id = id)
    tpl_parts_open(id)
    if (identical(kind, "table")) tpl_autoprev$want <- id
    rv$p <- p2
    rv$bver <- rv$bver + 1L
    .status_edited(rv)
    tpl_ver(tpl_ver() + 1L)
    bump()
    first <- tpl_missing_items(id, p2)
    if (length(first)) {
      bslib::nav_select("step", first[[1L]]$step)
      session$sendCustomMessage("rp-into-view", first[[1L]]$field)
    }
  }
  shiny::observeEvent(input$tpl_switch_ok, {
    shiny::removeModal()
    id <- current()
    tp <- .tpl_from(rv$p, id %||% "")
    to <- input$tpl_switch
    if (is.null(tp) || is.null(to)) return()
    if (is.null(tp$name)) return(tpl_choose(id, to))
    if (!tpl_usable(to)) return()
    to_prm <- .tpl_params(to)
    args <- tp$args[tpl_switch_keep(tp, to_prm)]
    # (the report's set: the setter's, tpl_write(population =))
    set <- tpl_switch_set(tp, id)
    tpl_write(id, args, name = to, population = if (!is.na(set)) set)
  })
  # the card drawn: "Loading ..." taken away when it is the report opened,
  # and a new template report's preview started after it
  tpl_card_drawn <- function(id, preview = TRUE) {
    .tpl_trace("argument card drawn")
    if (!identical(tpl_ready$id, id)) return(invisible())
    tpl_ready$id <- NULL
    tpl_ready_send()
    if (preview) tpl_autoprev_try(id)
    invisible()
  }
  # (a new table's first preview: once its required arguments are all there
  # -- at once, or when the last one is put in the builder, 2-4-1)
  tpl_autoprev_try <- function(id) {
    if (!identical(tpl_autoprev$want, id) || length(.tpl_missing_report(rv$p, id))) return(invisible())
    tpl_autoprev$want <- NULL
    session$onFlushed(function() if (!session$isClosed()) tpl_autoprev_go(id), once = TRUE)
  }
  tpl_card_ui <- function() {
    id <- current()
    shiny::req(id)
    # (one that cannot be drawn says so in its place: nothing more to wait for.
    # One that only waits for a value, a req(), is still to come)
    card <- withCallingHandlers(tpl_card_draw(id, "content"), error = function(e) {
      if (!inherits(e, "shiny.silent.error")) tpl_card_drawn(id, preview = FALSE)
    })
    tpl_card_drawn(id)
    card
  }
  # The data step's rows of a template report (R/data_card.R): the
  # template's data: rows and the rows the report adds, a card each, drawn
  # from the data row's definitions; a field writes its key alone into the
  # report's data:.  NULL for a report whose data: is no rows (a data
  # map, the steps), or a template with no rows and a report with none.
  tpl_dc_state <- function(id) {
    p <- shiny::isolate(rv$p)
    tp <- .tpl_of(p, id %||% "")
    if (is.null(tp)) return(NULL)
    o <- p$spec$outputs[[id]]
    own <- .dcard_own(o)
    if (is.null(own)) return(NULL)
    # (the template's rows as it gives them to this report: tflspec's
    # resolution, its extends: folded, its params filled)
    rows <- .dcard_rows(.dcard_tpl(o, p$spec$study, .tpl_data_def_rows(tp$name),
                                   params = names(.tpl_params(tp$name))), own)
    if (!length(rows) && !length(attr(rows, "kept"))) return(NULL)
    list(tp = tp, own = own, rows = rows)
  }
  # `here`: the step's arguments, `param_ui`, `ask`: .dcard_card()'s.  The
  # result's attribute "placed": the arguments put in the rows' fields
  tpl_dc_ui <- function(id, args, prm, here = character(), param_ui = NULL, ask = character()) {
    st <- tpl_dc_state(id)
    defs <- .dcard_defs()
    if (is.null(st) || is.null(defs)) return(NULL)
    d <- tpl_data()
    ds <- sort(unique(c(names(d), toupper(stats::na.omit(.study_rows(rv$p, "datasets")$dataset)))))
    pops <- as.character(.study_set_rows(rv$p)$population_id)
    tpl_dc_observe(vapply(st$rows, function(r) r$cid, ""), defs$name)
    tpl_dc_observe_add(.dcard_kinds(defs))
    places <- .dcard_places(st$rows, defs, here)
    structure(.dcard_ui(st$rows, defs, function(i) {
      .dcard_sources(st$rows, i, ds, pops, cols = function(x) names(d[[toupper(x)]]),
                     fill = function(x) .tpl_fill_one(x, args, prm))
    }, lang, st$tp$name,
    # (the arguments the template's cards draw: a row's field that is one
    # of them is said so, not drawn twice)
    drawn = names(.tpl_shown(prm)),
    kind_of = function(i) {
      .dcard_kind(st$rows, i, defs, fresh = tpl_dc_fresh[[paste0(id, "\r", st$rows[[i]]$id)]])
    }, places = places, param_ui = param_ui, ask = ask,
    written = c(.written_in(rv$p$spec$study, st$tp$name), id = id)), placed = unlist(places, use.names = FALSE))
  }
  # (the report with its own data: or analyses, `make(o)`, written; `redraw`
  # FALSE: the cards stay as they are, a field typed in keeps its focus)
  tpl_own_write <- function(id, make, redraw = TRUE) {
    p2 <- guarded(.write_report_population(rv$p, id, output = make(rv$p$spec$outputs[[id]])))
    if (is.null(p2)) return(invisible(FALSE))
    rv$p <- p2
    rv$bver <- rv$bver + 1L
    .status_edited(rv)
    if (redraw) tpl_ver(tpl_ver() + 1L) else tpl_hold()
    bump()
    invisible(TRUE)
  }
  tpl_dc_write <- function(id, data, redraw = TRUE) tpl_own_write(id, function(o) .dcard_put(o, data), redraw)
  tpl_dc_row <- function(st, cid) Find(function(r) identical(r$cid, cid), st$rows)
  # one field of a card: its key written (an echo of what was drawn is no
  # change, .dcard_set())
  tpl_dc_edit <- function(cid, key) {
    id <- current()
    st <- tpl_dc_state(id)
    defs <- .dcard_defs()
    r <- if (!is.null(st)) tpl_dc_row(st, cid)
    if (is.null(r) || is.null(defs)) return()
    v <- builder_card_read(input, cid, .dcard_schema(defs), args = key)[[key]]
    if (identical(key, "id")) {
      v <- if (is.character(v)) trimws(v)
      if (identical(v, .dcard_name(r))) return()
      # (a template's row: emptied, the template's name again)
      if (!is.null(r$tpl) && !any(nzchar(v %||% ""))) v <- r$id
      others <- Filter(function(x) !identical(x$cid, r$cid), st$rows)
      others <- unlist(lapply(others, function(x) c(x$id, .dcard_name(x))))
      # (a new name for a template's row is an R name, as tflspec asks)
      bad <- if (!.dcard_id_ok(v, others)) {
        "An object name is one that no other data row has."
      } else if (!is.null(r$tpl) && (!grepl("^[a-z][a-z0-9_.]*$", v) || make.names(v) != v)) {
        "An object name starts with a lower-case letter, then lower-case letters, digits, _ or . (no space)."
      }
      if (!is.null(bad)) {
        notify(t(bad), "warning")
        tpl_ver(tpl_ver() + 1L)
        return()
      }
    }
    new <- .dcard_set(st$own, r, key, v)
    if (is.null(new)) return()
    tpl_dc_write(id, new, redraw = key %in% c("id", .dcard_drives(defs)))
  }
  # a card's Remove (a row the report added) and Revert (a template row:
  # the report's values over it taken out)
  tpl_dc_drop <- function(cid, revert) {
    id <- current()
    st <- tpl_dc_state(id)
    r <- if (!is.null(st)) tpl_dc_row(st, cid)
    if (is.null(r) || revert != !is.null(r$tpl)) return()
    new <- .dcard_drop(st$own, r$id)
    if (!is.null(new)) tpl_dc_write(id, new)
  }
  # "+ Add a data row" (`kind`: the kind of row its button adds, kept for
  # this session only -- nothing is saved for it; the row's fields say it
  # once they are set, .dcard_kind())
  tpl_dc_fresh <- new.env()
  tpl_dc_add_row <- function(kind = NULL) {
    id <- current()
    st <- tpl_dc_state(id)
    new <- if (!is.null(st)) .dcard_add(st$own, st$rows)
    if (is.null(new)) return()
    if (!is.null(kind)) assign(paste0(id, "\r", .dcard_id(new[[length(new)]])), kind, envir = tpl_dc_fresh)
    tpl_dc_write(id, new)
  }
  shiny::observeEvent(input$tpl_dc_add, tpl_dc_add_row())
  tpl_dc_observe_add <- function(kinds) {
    for (k in kinds) {
      b <- paste0("tpl_dc_add__", k)
      if (exists(b, envir = tpl_dc_obs, inherits = FALSE)) next
      assign(b, TRUE, envir = tpl_dc_obs)
      local({
        k <- k
        shiny::observeEvent(input[[paste0("tpl_dc_add__", k)]], tpl_dc_add_row(k), ignoreInit = TRUE)
      })
    }
  }
  # the cards' inputs observed once a card id (a card is a row's by its
  # place: the observers stay, and read the row there when they fire)
  tpl_dc_obs <- new.env()
  tpl_dc_observe <- function(cids, keys) {
    for (cid in cids) {
      if (exists(cid, envir = tpl_dc_obs, inherits = FALSE)) next
      assign(cid, TRUE, envir = tpl_dc_obs)
      local({
        cid <- cid
        for (k in keys) local({
          k <- k
          f <- paste0(cid, "__", k)
          shiny::observeEvent(list(input[[f]], input[[paste0(f, "__none")]], input[[paste0(f, "__isr")]],
                                   input[[paste0(f, "__r")]]),
                              tpl_dc_edit(cid, k), ignoreInit = TRUE, ignoreNULL = FALSE)
        })
        shiny::observeEvent(input[[paste0(cid, "__remove")]], tpl_dc_drop(cid, FALSE), ignoreInit = TRUE)
        shiny::observeEvent(input[[paste0(cid, "__revert")]], tpl_dc_drop(cid, TRUE), ignoreInit = TRUE)
      })
    }
  }
  # The required values of a template report still empty (2-4-1): each
  # with the step it is put in and its field's id
  tpl_missing_items <- function(id, p = rv$p) {
    tp <- if (!is.null(id)) .tpl_of(p, id)
    if (is.null(tp)) return(list())
    tpl_field_items(tp$name, unique(.tpl_missing(tp$name, tp$args, p$spec$study)))
  }
  # arguments of the template `name`, each with its step and its field's id
  tpl_field_items <- function(name, args, prm = .tpl_params(name)) lapply(args, function(a) {
    sec <- .tpl_arg_section(name, a, prm)
    if (!sec %in% names(.step_labels)) sec <- "content"
    list(arg = a, step = sec, field = tpl_iid(name, a))
  })
  # what they are, said once the same way in the builder's head and in the
  # result panes: each a link to its step and field
  tpl_missing_alert <- function(items) {
    if (!length(items)) return(NULL)
    shiny::div(
      class = "alert alert-warning py-1 small mb-0 w-100 rp-tpl-missing-say", role = "alert",
      shiny::span(class = "badge text-bg-warning me-1", t("to check")),
      t("Required arguments are empty (the preview waits for them):"), " ",
      .tpl_field_links(items, t))
  }
  tpl_card_draw <- function(id, part = c("content", "data", "ard", "page", "head")) {
    part <- match.arg(part)
    ver <- tpl_ver()
    rv$ver
    as_was <- shiny::HTML("<!--rp-keep-->")
    if (!identical(part, "head")) {
      tpl_part_go[[part]]
      open <- identical(part, tpl_step_open())
      # (a step not shown: its card stays on the page until it is opened)
      if (!open && isTRUE(tpl_late()) && !is.null(tpl_on_page[[part]]) &&
          identical(tpl_on_page[[part]], tpl_page_key(id)) &&
          identical(shiny::isolate(tpl_part_for[[part]]), id)) {
        tpl_part_due[[part]] <- TRUE
        # (not shown, nor typed in, before it is drawn: rp-due)
        return(shiny::HTML("<!--rp-keep--><!--rp-due-->"))
      }
      # (opened with a change to show: drawn, whatever it is compared with)
      if (open && isTRUE(tpl_part_due[[part]])) {
        tpl_part_drawn[[part]] <- NULL
        tpl_drawn[[part]] <- NULL
      }
      tpl_part_due[[part]] <- FALSE
    }
    # (a step not drawn for this report yet has nothing to keep)
    if (tpl_held && identical(tpl_part_drawn[[part]], id)) return(as_was)
    was <- tpl_drawn[[part]]
    tpl_drawn[[part]] <- NULL
    wait <- tpl_part_wait(id, part)
    if (!is.null(wait)) return(wait)
    tpl_part_drawn[[part]] <- id
    # (drawn after one edit and nothing else since the card was, or for
    # another change of the study, a save: the card on the page is compared)
    e <- tpl_edited
    e <- if (!is.null(e) && identical(e$id, id) && identical(e$ver, ver)) e$a
    # (never for a card drawn in this same flush: only the last value of a
    # flush is sent, so the page does not have it)
    stays <- !is.null(was) && isTRUE(tpl_sent[[part]] == was$n) &&
      identical(was$id, id) && identical(was$ver, ver - length(e))
    # (a card that may stay keeps its arguments where they are: one typed in
    # does not leave "More settings" under the person's hands)
    made <- list2env(list(top = if (stays) was$top, marks = list(),
                          typed = if (stays) e, was = if (stays) was$facts))
    ui <- if (identical(part, "head")) tpl_head_make(id) else tpl_card_make(id, part, made)
    # (a value typed that changes nothing of the card's form: no card is
    # made, its badge alone is sent)
    if (isTRUE(made$kept)) {
      now <- was
      now$ver <- ver
      now$facts <- made$facts
      now$typed <- union(was$typed, e)
      now$marks[names(made$marks)] <- made$marks
      return(tpl_card_stays(id, part, was, now, made$marks))
    }
    if (is.null(ui)) {
      tpl_on_page[[part]] <- NULL
      tpl_carded[[part]] <- id
      return(NULL)
    }
    now <- list(id = id, ver = ver, ui = ui, top = made$top, marks = made$marks, facts = made$facts)
    # (fields typed in since the card compared with was made: it says their
    # old values, so one that now has another than the page's is drawn)
    typed <- setdiff(was$typed, e)
    if (stays && all(vapply(typed, function(a) identical(made$facts$args[[a]], was$facts$args[[a]]), NA))) {
      # (as tags first: no HTML is made of a card that stays on the page)
      e <- c(e, typed)
      same <- .tpl_card_same(ui, was$ui, e)
      if (!same) {
        now$html <- as.character(shiny::tagList(ui))
        old <- was$html %||% as.character(shiny::tagList(was$ui))
        same <- identical(.tpl_card_but(now$html, e), .tpl_card_but(old, e))
      }
      if (same) return(tpl_card_stays(id, part, was, now, now$marks))
    }
    tpl_draws <<- tpl_draws + 1L
    now$n <- as.character(tpl_draws)
    tpl_card_of[[now$n]] <- id
    tpl_drawn[[part]] <- now
    session$onFlushed(function() {
      tpl_sent[[part]] <- now$n
      if (identical(tpl_part_drawn[[part]], id)) tpl_on_page[[part]] <- tpl_page_key(id)
    }, once = TRUE)
    if (identical(part, "head")) return(ui)
    if (identical(tpl_carded[[part]], id)) tpl_new_card(shiny::isolate(tpl_new_card()) + 1L)
    tpl_carded[[part]] <- id
    shiny::tagList(ui, shiny::tags$input(
      id = paste0("tpl_bound_", part), type = "text", value = now$n,
      class = "d-none", tabindex = "-1", `aria-hidden` = "true"))
  }
  # the card on the page stays: `now` kept for it, the marks of `marks` that
  # differ from its own sent
  tpl_card_stays <- function(id, part, was, now, marks) {
    now$n <- was$n
    tpl_drawn[[part]] <- now
    marks <- Filter(function(m) !identical(m, was$marks[[m$key]]), marks)
    if (length(marks)) {
      session$sendCustomMessage("rp-tpl-marks", list(id = id, marks = unname(marks)))
    }
    shiny::HTML("<!--rp-keep-->")
  }
  # a step's card itself (NULL: none).  `made`: in, the arguments kept on top
  # (`top`, NULL: by the card's own rule), and the argument typed (`typed`)
  # with what the card on the page was made from (`was`); out, those, the
  # card's marks, what it is made from (`facts`) and whether it stays without
  # being made (`kept`: NULL is returned)
  tpl_card_make <- function(id, part, made) {
    mark <- function(key, x, empty = NULL) {
      made$marks[[key]] <- list(key = key, html = if (is.null(x)) "" else as.character(x), miss = empty)
      .tpl_mark(key, x)
    }
    p <- shiny::isolate(rv$p)
    tp <- .tpl_of(p, id)
    if (is.null(tp)) return(NULL)
    prm_all <- .tpl_params(tp$name)
    prm <- .tpl_shown(prm_all)
    # (what is asked of each argument is read once, here, and handed down)
    sec_of <- vapply(names(prm), function(a) .tpl_arg_section(tp$name, a, prm_all), "")
    tpl_observe(tp$name, prm[sec_of %in% part])
    args <- tp$args
    # (the template's data rows and the report's own: their ids the report's
    # data, their datasets the columns a vars(<id>) offers)
    drows <- .tpl_data_rows(tp$name, args, prm_all, own = .dcard_own(p$spec$outputs[[id]]))
    # (the required arguments empty, said in the step they are drawn in)
    miss <- .tpl_missing(tp$name, args, p$spec$study)
    # (what a save refuses by a rule of the template: said here before it,
    # in the head and at the arguments the rule names)
    refused <- .tpl_refused(p, id)
    ref_items <- if (!is.null(refused)) {
      tpl_field_items(tp$name, intersect(refused$args, names(prm)), prm_all)
    }
    ref_here <- Filter(function(x) identical(x$step, part), ref_items)
    ref_first <- if (length(ref_here)) ref_here[[1L]]$arg
    kind <- report_info(p, id)$type
    study <- p$spec$study
    # where a value comes from: this report / the study standard / the
    # function's default (and the report's over the study's, said)
    filled <- .tpl_filled(p, id)
    # (no account of each value's layer from tflspec for a series template:
    # the origin is said from the study and the report, .tpl_arg_origin())
    rows <- NULL
    # (what the report changes: the rest of what it writes is the template's
    # defaults written out, drawn as defaults are)
    chg <- tflspec::.tpl_changed_args(p$spec$outputs[[id]]$template, study)
    written <- .written_in(study, tp$name)
    # (the file the value of argument `a`, marked as `b`, is written in)
    file_of <- function(a, b) {
      switch(b,
             own = , same = written$report(id),
             study = written$study("defaults.yml"),
             report = written$study("toc.yml"),
             fallback = written$arg(a, "params"),
             written$arg(a) %||% if (!is.null(prm[[a]]$default)) written$arg(a, "params"))
    }
    in_file <- function(tag, a, b) {
      say <- .written_say(file_of(a, b), lang)
      if (is.null(say)) return(tag)
      tag$attribs$title <- paste(c(tag$attribs$title, say), collapse = " \u2014 ")
      tag
    }
    # where an argument's value is from: one short badge on its label's
    # line, its whole words in the badge's title (.tpl_from_badge())
    from_of <- function(a) {
      b <- .tpl_badge_of(a, args, rows, chg)
      # (a required argument with no value and no default: nothing to say the origin of)
      if (is.null(args[[a]]) && .tpl_required_empty(prm[[a]]) &&
          (is.null(b) || b$kind %in% c("default", "none", "same"))) return(NULL)
      og <- .tpl_arg_origin(study, prm[[a]], args, filled)
      sv <- og$study
      sk <- NULL
      if (!is.null(b) && !is.null(b$study)) {
        # (a row names the study's key and value, also for keys the
        # old lookup misses: plan_cells.default ...)
        sv <- b$study
        sk <- b$key
      }
      # (the report's value over the study's: said in the title, not a second badge)
      over <- if (!is.null(sv)) {
        if (is.null(sk)) sprintf(t("over the study standard (%s)"), .tpl_show(sv)) else
          sprintf(t("over the study standard (%s: %s)"), sk, .tpl_show(sv))
      }
      if (!is.null(b)) {
        tag <- .tpl_badge_tag(b, t, kind)
        if (is.null(tag)) return(NULL)
        if (identical(b$kind, "own") && !is.null(over)) {
          tag <- htmltools::tagAppendAttributes(tag, title = paste(tag$children[[1L]], "\u2014", over))
        }
        return(in_file(tag, a, b$kind))
      }
      own_word <- .report_own_word(kind, t)
      # (tflspec cannot say: the text it was)
      if (identical(og$from, "own")) {
        return(in_file(.tpl_from_badge(own_word, "own", if (!is.null(over)) paste(own_word, "\u2014", over)),
                       a, "own"))
      }
      if (identical(og$from, "study")) {
        std <- if (!is.na(og$source)) sprintf(t("Study standard (%s)"), og$source) else t("Study standard")
        return(in_file(.tpl_from_badge(t("Study standard"), "study", paste0(std, ": ", .tpl_show(sv))),
                       a, "study"))
      }
      in_file(.tpl_from_badge(t("Default"), "default", t("The function's default")), a, "default")
    }
    top <- made$top <- union(made$top %||% chg, refused$args)
    # (the series' values, read once and only for a `!series` default)
    series_read <- NULL
    series_values <- function() {
      if (is.null(series_read)) series_read <<- list(.tpl_series_values(study, tp$name))
      series_read[[1L]]
    }
    mark_key <- function(a) sub("^tpl_", "rpm_", tpl_iid(tp$name, a))
    # (the report's own value: a press on its badge takes it out, 3-3-5)
    badge <- function(a, x) {
      from <- from_of(a)
      if (!is.null(from) && !isTRUE(x$required) && a %in% chg) {
        from <- .badge_press(from, t, onclick = sprintf(
          "event.preventDefault(); Shiny.setInputValue('tpl_revert', '%s', {priority: 'event'})", a))
      }
      from
    }
    # What the card is drawn from, but for how it is put together.  A value
    # typed (a text, a number) that leaves the rest as it was changes no
    # form: the card stays, and only the badge of that value is made (#1529)
    made$facts <- list(
      name = tp$name, args = args, chg = chg, study = study, kind = kind, drows = drows,
      report = { o <- p$spec$outputs[[id]]; o$template <- NULL; o }, miss = miss,
      refused = refused, filled = filled, when = .tpl_conditions(p, id, part),
      data = tpl_data(), sets = .study_set_rows(p),
      # safe: the study's datasets only read, to tell whether they are others
      datasets = .study_rows(p, "datasets"))
    # (the arguments typed since the card was: several, when edits came in one flush)
    typed <- unique(made$typed)
    if (length(typed) && part != "data" && all(typed %in% names(prm))) {
      defs <- lapply(prm[typed], .tpl_series_default, study = study, name = tp$name)
      cols <- tpl_all_cols()
      if (all(vapply(defs, .tpl_type, "", cols) %in% c("text", "number")) &&
          .tpl_form_same(made$was, made$facts, typed)) {
        for (a in typed[sec_of[typed] == part]) {
          mark(mark_key(a), badge(a, defs[[a]]), a %in% c(miss, refused$args))
        }
        made$kept <- TRUE
        return(NULL)
      }
    }
    # (`lab`: a data row's field it is the value of, R/data_card.R)
    row <- function(a, upper, lab = NULL) {
      x <- .tpl_series_default(prm[[a]], study, tp$name, series_values())
      og <- .tpl_arg_origin(study, x, args, filled)
      sv <- if (identical(og$from, "study")) og$study
      nk <- .tpl_none_key(a, args, rows, chg)
      # (a field as a card's: the one rule of .builder_cards_css, #1234)
      # (`tpl`: an empty one with no default offers the template's suggestion,
      # never filled in -- the add dialog's, moved here, 2-4-1)
      # (the report's own value: a press on its badge takes it out, 3-3-5)
      from <- badge(a, x)
      empty <- a %in% c(miss, refused$args)
      w <- tpl_widget(tpl_iid(tp$name, a), x,
                      args[[a]] %||% sv %||% if (is.null(x$default)) .tpl_series_shown(study, tp$name, x, series_values()),
                      params = prm,
                      args = args, rows = drows, name = tp$name, tpl = tp$name, series = series_values(),
                      none = !is.null(nk),
                      # (its marks on the right of the label's line, as a field's switches)
                      label = shiny::span(class = "rp-tpl-arg-head", tpl_label(x, nk, lab),
                                          shiny::span(class = "rp-tpl-arg-marks",
                                                      mark(mark_key(a), from, empty))))
      # (a required one still empty: its field marked, as the head says, 2-4-1)
      shiny::div(class = paste("rp-tpl-arg-row", if (empty) "rp-tpl-missing"),
                 .tpl_arg_marked(
                   shiny::div(style = "min-width: 0", .tpl_arg_marks_line(w)), a,
                   .tpl_type(x, tpl_all_cols()),
                   list(is.null(nk), .is_unset(args[[a]]), if (identical(a, ref_first)) refused$text)),
                 if (identical(a, ref_first)) shiny::div(
                   class = "rp-field-hint rp-tpl-refused", .error_view(refused$text, t)))
    }
    # a section's arguments: those required, given or key, then the others folded
    block <- function(secs, head = NULL, skip = NULL) {
      nm <- setdiff(names(prm)[sec_of %in% secs], skip)
      if (!length(nm)) return(NULL)
      # (one a rule refuses is on top too: never folded away)
      g <- .tpl_card_groups(prm[nm], args, top)
      up <- g$up
      low <- g$low
      # (a table's and a listing's analyses and content: a frame for each
      # thing made, 3-1-2-4)
      groups <- if (all(secs %in% c("ard", "content")) && kind %in% c("table", "listing")) {
        .tpl_groups_of(tp$name, study$dir, nm, lang)
      }
      if (length(groups)) {
        return(shiny::tagList(.tpl_groups_ui(
          groups, up, row, open = function(k) shiny::isolate(input[[k]]), lang = lang)))
      }
      key <- paste0("tpl_open_", secs[1L])
      shiny::tagList(
        if (!is.null(head)) shiny::h6(class = "mt-2 mb-1", head),
        lapply(up, row, upper = TRUE),
        if (length(low)) shiny::tags$details(
          class = "mt-1", open = if (isTRUE(shiny::isolate(input[[key]]))) NA,
          ontoggle = sprintf("Shiny.setInputValue('%s', this.open)", key),
          shiny::tags$summary(class = "small", sprintf("%s (%d)", t("More settings"), length(low))),
          shiny::div(class = "mt-2", lapply(low, row, upper = FALSE))))
    }
    # the data step's rows, a card each (R/data_card.R)
    dcard <- if (part == "data") shiny::isolate(tpl_dc_ui(
      id, args, prm_all, here = names(prm)[sec_of %in% part], ask = miss,
      param_ui = function(a, label) {
        # (one under a longer text: its own meaning, its name the mark after it)
        # (a meaning that ends with the name: without it, as builder_label() does)
        say <- sub(sprintf("\\s*[(\uff08]%s[)\uff09]$", gsub(".", "[.]", a, fixed = TRUE)), "",
                   .label_text(.tpl_arg_heading(prm[[a]], t), lang))
        row(a, upper = TRUE, lab = label %||%
              shiny::span(class = "rp-label rp-label-arg", shiny::span(class = "rp-meaning", say)))
      }))
    # (this step's ones, said as the head says them)
    missing_alert <- tpl_missing_alert(Filter(function(x) identical(x$step, part),
                                              tpl_field_items(tp$name, miss, prm_all)))
    miss_mark <- function(x) mark(paste0("tpl_miss_", part), x)
    none <- !any(sec_of %in% part) && is.null(dcard)
    # (the analysis step: the report's own analyses after the arguments,
    # R/srv_analysis_card.R)
    added <- if (part == "ard") shiny::isolate(acard_ui(id, kind))
    # (a template with no page arguments: no card, the step is the page's)
    if (none && part == "page") return(NULL)
    # (a step the template puts nothing in: no card, the step starts
    # empty and the report's function cards define it -- unless a
    # template item of the step was left out by its `when:`: the card
    # stays, to say which and why, plan 18.2)
    if (none && .tpl_step_card_gone(.tpl_step_has_items(p$spec$outputs[[id]], study, part),
                                    .tpl_conditions(p, id, part))) {
      return(added)
    }
    # (the data step: a frame a data row, the step's arguments in their
    # fields -- no frame round them, no list of arguments (spec 3-6-6-1);
    # an argument no row reads in a frame of its own after them)
    cond <- .tpl_conditions_ui(.tpl_conditions(p, id, part), t, tp$name, part, lang)
    if (!is.null(dcard)) {
      rest <- block(part, skip = attr(dcard, "placed"))
      gap <- function(x) if (!is.null(x)) shiny::div(class = "mb-2", x)
      return(shiny::tagList(miss_mark(gap(missing_alert)), dcard, if (length(rest)) bslib::card(
        class = "mb-2", bslib::card_body(gap = ".5rem", rest)), cond))
    }
    card <- bslib::card(
      class = "mb-2 border-primary",
      bslib::card_header(shiny::strong(sprintf(t("Template arguments: %s"), .tpl_step_word[[part]]))),
      # (its argument rows as far apart as a card's fields: .5rem)
      bslib::card_body(
        gap = ".5rem",
        miss_mark(missing_alert),
        # (the analysis set is the template's argument of role population,
        # drawn by its definition among the step's arguments; no line of
        # its own above them)
        block(part),
        # (the template's items placed only when a param says so, and why
        # one is left out: plan 18.2)
        cond,
        if (none) shiny::p(class = "small text-muted mb-0", t("This template has no arguments in this step."))))
    if (is.null(added)) card else shiny::tagList(card, added)
  }
  # the choice of the report's template, `now` the one it has (NULL: none
  # yet, 2-4-8-2): a new one is confirmed in a dialog where it drops something
  tpl_select <- function(kind, now) {
    others <- .tpl_list(kind, rv$study$path)$name
    # (a template outside the study's series -- an old study's, which this
    # tflspec still reads -- shown as the one chosen, greyed: not offered)
    outside <- if (!is.null(now) && !now %in% others) now
    shiny::tags$select(
      class = "form-select form-select-sm ms-auto", style = "width: auto",
      title = if (is.null(now)) t("Choose a template") else t("Change the template"),
      onchange = "Shiny.setInputValue('tpl_switch', this.value, {priority: 'event'})",
      if (is.null(now)) shiny::tags$option(value = "", selected = NA, t("Choose a template")),
      lapply(c(outside, others), function(n) shiny::tags$option(
        value = n, selected = if (identical(n, now)) NA,
        disabled = if (identical(n, outside)) NA,
        # (several templates: "a + b", 2-4-7-4)
        if (grepl("+", n, fixed = TRUE)) .tpl_name_shown(n) else n)))
  }
  tpl_head_title <- function(id, name) shiny::tagList(
    with_tip(shiny::strong(t("Template")),
             sprintf(t("Saved in spec/outputs/%s.yml as template: name and its args only."), id)),
    shiny::code(.tpl_call_name(name)))
  # ... and the template's own card, above the steps (NULL: none)
  tpl_head_make <- function(id) {
    p <- shiny::isolate(rv$p)
    tp <- .tpl_from(p, id)
    if (is.null(tp)) return(NULL)
    if (is.null(tp$name)) return(bslib::card(class = "mb-2 border-primary", bslib::card_header(shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-center",
      tpl_head_title(id, NULL), tpl_select(report_info(p, id)$type, NULL)))))
    prm_all <- .tpl_params(tp$name)
    args <- tp$args
    kind <- report_info(p, id)$type
    refused <- .tpl_refused(p, id)
    desc <- .tpl_desc_of(tp$name)
    # ("to check", the required arguments empty in any step, each a
    # link to its field in its step -- they are put in here, not in the add
    # dialog, 2-4-1)
    head_missing <- if (!is.null(refused)) {
      .tpl_refused_alert(refused, tpl_field_items(
        tp$name, intersect(refused$args, names(.tpl_shown(prm_all))), prm_all), t)
    } else tpl_missing_alert(tpl_missing_items(id, p))
    # (what the report's template: holds that is no argument of the
    # template: kept as written and shown, tflspec stops on it -- #751)
    extra <- setdiff(names(args), names(prm_all))
    head_extra <- if (length(extra)) shiny::div(
      class = "alert alert-warning py-1 small mb-0 w-100",
      sprintf(t("Not arguments of this template, kept as written (the run stops on them): %s"),
              paste(extra, collapse = ", ")),
      shiny::tags$pre(class = "small mb-0", yaml::as.yaml(args[extra])))
    bslib::card(
      class = "mb-2 border-primary",
      bslib::card_header(shiny::div(
        class = "d-flex flex-wrap gap-2 align-items-center",
        # (the name once, in the choice of template: #751 item 7)
        tpl_head_title(id, tp$name),
        tpl_select(kind, tp$name),
        # (one way: the template's items written into the report as code;
        # a plain button, not an input)
        shiny::tags$button(
          type = "button", class = "btn btn-sm btn-outline-primary",
          onclick = "Shiny.setInputValue('tpl_to_code', Math.random(), {priority: 'event'})",
          title = t("Writes the template's processing into the report, to change it there (tfl_template_to_spec())."),
          t("Write the processing")),
        shiny::div(
          class = "dropdown",
          shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary dropdown-toggle",
                             `data-bs-toggle` = "dropdown", `aria-expanded` = "false",
                             # (over the card, not cut off at its edge)
                             `data-bs-popper-config` = '{"strategy":"fixed"}', "\u22ef"),
          shiny::tags$ul(
            class = "dropdown-menu dropdown-menu-end",
            # (the report SPEC's form, 3-3-9: the output stays the same)
            if (.tpl_has_forms(tp$name)) lapply(.report_params_forms, function(f) shiny::tags$li(shiny::tags$button(
              type = "button", class = "dropdown-item",
              onclick = sprintf("Shiny.setInputValue('tpl_params', '%s', {priority: 'event'})", f),
              if (identical(f, "full")) t("Write every argument in the SPEC (params: full)") else
                t("Write only the arguments that differ from the defaults (params: minimal)")))),
            # (for later: greyed)
            shiny::tags$li(shiny::tags$a(class = "dropdown-item disabled", href = "#",
                                         t("Save as a template ..."))))),
        if (nzchar(desc)) shiny::div(class = "small text-muted w-100", t(desc)),
        head_missing, head_extra)))
  }
  # a template figure: drawn here from the template's items
  # (tflspec::tfl_content_run(), the figure as its program makes it), the
  # PNG in the Result tab
  tpl_fig <- shiny::reactiveVal(NULL)
  # what the figure's own ARD of the preview was made from (a table's is kept
  # by its Trial run; ard_preview_state())
  tpl_fig_ard <- shiny::reactiveVal(NULL)
  # (the ARD the last preview read: read again while it stands, .preview_ard())
  tpl_fig_made <- shiny::reactiveVal(NULL)
  tpl_fig_draw <- function() {
    id <- current()
    p <- rv$p
    if (is.null(id) || is.null(.tpl_of(p, id))) return()
    miss <- .tpl_missing(.tpl_of(p, id)$name, .tpl_of(p, id)$args, p$spec$study)
    if (length(miss)) {
      tpl_fig(list(id = id, key = tpl_def_key(id), error = sprintf(
        t("Required arguments are empty: %s. The preview waits for them."), paste(miss, collapse = ", "))))
      return()
    }
    res <- shiny::withProgress(message = sprintf(t("Preview of %s"), id), tryCatch({
      r <- tflspec::tfl_resolve_output(p$spec$outputs[[id]], p$spec$study)
      d <- tpl_data()
      names(d) <- tolower(names(d))
      # a figure that reads an ARD (forest_hr): the ARD of its analyses made
      # for the preview, as a table template's preview makes its own (not
      # the report's own ARD file, which may not be made); tfl_content_run() adds
      # the helpers (ard_stats ...) when it has `ard`
      src <- .fig_ard_source(p, id)
      if (src$kind %in% c("own", "table")) {
        a <- .preview_ard(current_study(), src$id, tpl_fig_made(), making = function() {
          shiny::setProgress(0.1, detail = sprintf(t("making its ARD (%d analyses, in its own R process)"),
                                                    NROW(ard_rows(p, "analyses", src$id))))
        })
        if (is.null(a$ard)) stop(paste(t("The preview's ARD could not be made:"), a$error), call. = FALSE)
        tpl_fig_made(a)
        d$ard <- a$ard
        if (identical(src$kind, "own")) {
          # (the ARD result tab shows it; what it was made from says when it is outdated)
          ard_res(list(ard = a$ard, objects = a$objects, scope = id, seconds = a$seconds))
          tpl_fig_ard(list(id = id, print = a$print))
          rv$ard_ver <- rv$ard_ver + 1L
        }
      }
      # (the study: the figure draws its report's set's subjects only, as
      # its program does -- canon 11-15; a set tflspec cannot make them
      # for stops with its message, said below as any error of the preview)
      .local_study_rounding(p$spec$study)
      g <- tflspec::tfl_content_run(r, d, study = .content_study(r, p$spec$study))
      save <- getExportedValue("ggplot2", "ggsave")
      # (a figure of several pages: a list of plots, each its own page)
      f <- vapply(.fig_page_list(g), function(x) {
        f <- tempfile("tplfig", fileext = ".png")
        save(f, x, width = 7.3, height = 4.2, dpi = 110)
        f
      }, "")
      list(id = id, png = unname(f))
    }, error = function(e) list(id = id, error = .error_text(e, t))))
    res$key <- tpl_def_key(id)
    tpl_fig(res)
  }
  # what a preview was made from; the pane says when it has changed since
  tpl_def_key <- function(id) tryCatch(.preview_print(current_study(), id), error = function(e) NULL)
  output$tpl_fig_out <- shiny::renderUI({
    if (!identical(report_kind(), "figure")) return(NULL)
    id <- current()
    if (is.null(id) || is.null(.tpl_of(shiny::isolate(rv$p), id))) return(NULL)
    r <- tpl_fig()
    old <- !is.null(r$key) && !identical(r$key, tpl_def_key(id))
    miss <- tpl_missing_items(id)
    body <- if (length(miss)) tpl_missing_alert(miss) else if (is.null(r) || !identical(r$id, id)) {
      run_made_note(id) %||% shiny::p(class = "small text-muted", t("Trial run draws the figure."))
    } else if (!is.null(r$error)) {
      shiny::div(class = "alert alert-danger py-2 small",
                 shiny::strong(t("The figure could not be drawn: ")), r$error)
    } else {
      n <- length(r$png)
      shiny::tagList(
        if (old) shiny::p(class = "small text-warning mb-1", t("Changed since this preview")),
        lapply(seq_len(n), function(i) shiny::tagList(
          if (n > 1L) shiny::p(class = "small text-muted mb-1", sprintf(t("Page %d of %d"), i, n)),
          shiny::tags$img(
            src = paste0("data:image/png;base64,",
                         jsonlite::base64_enc(readBin(r$png[[i]], "raw", file.size(r$png[[i]])))),
            class = "d-block mb-2",
            style = "max-width: min(100%, 760px); border: 1px solid #dee2e6"))))
    }
    # (not a card: it sits in the Result tab; the expanded code is in
    # R code)
    body
  })
  output$tpl_card <- shiny::renderUI({
    if (!identical(report_kind(), "table")) return(NULL)
    tpl_card_ui()
  })
  output$tpl_card_lf <- shiny::renderUI({
    if (!identical(report_kind(), "listing")) return(NULL)
    tpl_card_ui()
  })
  output$tpl_card_fig <- shiny::renderUI({
    if (!identical(report_kind(), "figure")) return(NULL)
    tpl_card_ui()
  })
  # the other steps' arguments (any kind of template report), and the
  # template's own card above the steps
  for (part in c("data", "ard", "page", "head")) {
    local({
      part <- part
      output[[paste0("tpl_card_", part)]] <- shiny::renderUI({
        id <- current()
        shiny::req(id)
        tpl_card_draw(id, part)
      })
    })
  }
  # (drawn on any step: its draw ends "Loading ...")
  for (o in c("tpl_card", "tpl_card_lf", "tpl_card_fig", "tpl_card_data", "tpl_card_ard", "tpl_card_page",
              "tpl_card_head")) {
    shiny::outputOptions(output, o, suspendWhenHidden = FALSE)
  }
  # The right of a template table: the ARD its template makes is made in
  # steps of its own, ARD code => ARD result, before the
  # report's SPEC => Code => Result -- tabs of every template report, greyed
  # out when it makes no ARD
  tpl_now <- shiny::reactive({
    id <- current()
    if (is.null(id)) return(NULL)
    tp <- .tpl_of(rv$p, id)
    if (is.null(tp)) NULL else id
  })
  shiny::observe({
    id <- tpl_now()
    on <- !is.null(id) && .report_uses_ard(rv$p, id)
    session$sendCustomMessage("rp-ard-tabs", list(on = on))
  })
  # ARD code: the code that makes the ARD, as R code shows its program
  tpl_ard_program <- shiny::reactive({
    id <- tpl_now()
    shiny::req(id)
    a <- .with_figures(structure(rv$p$ard, class = "tfl_ard_spec"), rv$p)
    code <- if (any(a$analyses$output_id %in% id)) tryCatch(
      ard_program_code(a, id, dir = rv$study$path, codelists = .study_codelists(rv$p, id)),
      error = function(e) paste(t("The code cannot be written yet:"), .error_text(e, t)))
    shiny::req(!is.null(code))
    paste(code, collapse = "\n")
  })
  # the report's ARD as the ARD result tab shows it: the preview's, else the
  # one made before (NULL: none yet)
  tpl_ard_of <- function(id) {
    r <- ard_res()
    if (!is.null(r) && identical(r$scope, id)) r$ard else
      tryCatch(ard_raw(current_study(), id, rows = TRUE), error = function(e) NULL)
  }
  # its ARD made from a definition that has changed since (a table's: the
  # badge's idea, preview_state(); a figure's own: what its preview was made from)
  tpl_ard_outdated <- function(id) {
    if (identical(report_kind(), "table")) return(identical(preview_state(id), "outdated"))
    k <- tpl_fig_ard()
    !is.null(k) && identical(k$id, id) &&
      !tryCatch(.ard_print_current(current_study(), id, k$print), error = function(e) FALSE)
  }
  # The Data tab (#1234): the code that makes the report's data rows, where
  # its programs have it (the report's, its ARD's: .data_rows_code()), and
  # the datasets it makes -- made again after an edit (not during it: 0.8 s
  # after the last), only while the tab is shown, or on Make them again.  A
  # program with no section that makes them: its data part, as written.
  tpl_data_code <- shiny::reactive({
    id <- tpl_now()
    shiny::req(id)
    tryCatch({
      sp <- .code_spec(rv$p)
      o <- sp$outputs[[id]]
      # (the rows as tflspec resolves them -- the template's and the report's own)
      ro <- .tpl_resolve_kept(o, sp$study)
      rows <- Filter(.dcard_is_row, c(.dcard_own(ro), .dcard_own(o)))
      ids <- vapply(rows, function(r) .dcard_id(r) %||% NA_character_, "")
      prog <- .with_study_code(.report_program(rv$p, id, todo = FALSE))
      ard <- if (.report_uses_ard(rv$p, id)) {
        a <- .with_figures(structure(rv$p$ard, class = "tfl_ard_spec"), rv$p)
        if (any(a$analyses$output_id %in% id)) {
          tryCatch(ard_program_code(a, id, dir = rv$study$path, codelists = .study_codelists(rv$p, id)),
                   error = function(e) e)
        }
      }
      # (the ARD's program, the one with the rows, cannot be written, or has
      # none of them: the report's own data part reads an ARD that may not be
      # there -- `ard`: a failure is said by the check's error, below)
      why <- if (inherits(ard, "error")) .error_text(ard, t)
      if (!is.null(why)) ard <- NULL
      files <- c(report_info(rv$p, id)$program,
                 file.path(study_layout()[["programs_ard"]], .ard_prog_name(id)))
      dc <- .data_rows_code(list(prog, ard), ids)
      if (is.null(dc) && !is.null(why)) return(list(error = why, ard = TRUE))
      if (is.null(dc)) {
        l <- .with_study_code(.report_program(rv$p, id, part = "data", todo = FALSE))
        dc <- list(lines = l, run = l, program = 1L, setup = TRUE, ard = .report_uses_ard(rv$p, id))
      }
      dc$file <- files[[dc$program]]
      dc$targets <- .code_targets(dc$lines)
      dc
    }, error = function(e) list(error = .error_text(e, t)))
  })
  tpl_data_res <- shiny::reactiveVal(NULL)
  # (the R making them, not waited for: list(want, job); NULL for none)
  tpl_data_job <- shiny::reactiveVal(NULL)
  tpl_data_stop <- function() {
    j <- shiny::isolate(tpl_data_job())
    if (is.null(j)) return(invisible(NULL))
    tpl_data_job(NULL)
    # (no "making" left behind with nothing that makes it)
    tpl_data_res(NULL)
    .report_data_glance_end(j$job)
    invisible(NULL)
  }
  # (the same report ID in another study is another report)
  shiny::observeEvent(study_open(), {
    tpl_data_stop()
    tpl_data_res(NULL)
  }, ignoreInit = TRUE)
  session$onSessionEnded(function() {
    j <- shiny::isolate(tpl_data_job())
    if (!is.null(j)) .report_data_glance_drop(j$job)
  })
  # (the study's setup files, written again only when the study changed)
  tpl_setup_kept <- new.env(parent = emptyenv())
  # An edit of the report shown waits a moment for the next one; the step
  # opened, or another report, is made at once (nothing is being typed).
  # NULL: the step is not open, nothing is asked for
  tpl_data_ask <- shiny::reactive({
    id <- tpl_now()
    tabs <- switch(report_kind(), table = "table_right", listing = "lf_right", figure = "fig_right", NULL)
    if (is.null(tabs) || !shiny::isTruthy(id) || !identical(input[[tabs]], "result") || !identical(input$step, "data")) {
      return(NULL)
    }
    # (the card first)
    if (!identical(card_out(), id)) return(NULL)
    again <- sum(unlist(lapply(c("", "_lf", "_fig"), function(x) input[[paste0("tpl_data_again", x)]])),
                 rv$press_ver)
    code <- tpl_data_code()
    # (an ARD made anew makes them again only where they read it: a new
    # report's preview is still being made behind when they are asked for)
    list(id = id, code = code, again = list(again, if (isTRUE(code$ard)) rv$ard_ver, study_open()))
  })
  tpl_data_late <- shiny::debounce(tpl_data_ask, 300)
  tpl_data_want <- shiny::reactive({
    now <- shiny::req(tpl_data_ask())
    late <- tpl_data_late()
    if (identical(late$id, now$id) && identical(late$again, now$again)) late else now
  })
  shiny::observeEvent(tpl_data_want(), {
    w <- tpl_data_want()
    old <- tpl_data_res()
    if (!is.null(old) && identical(old[c("id", "code", "again")], w)) return()
    dc <- w$code
    tpl_data_stop()
    # (a required value still empty: said as the head says it, not tflspec's
    # words -- it is put in the builder, 2-4-1)
    miss <- .tpl_missing_report(rv$p, w$id)
    r <- if (length(miss)) list(objects = list(), error = .tpl_missing_say(miss, t)) else
      if (!is.null(dc$error)) list(objects = list(), error = dc$error) else
      tryCatch({
        # (a data part alone: after the study's setup, as its program runs it)
        run <- if (isTRUE(dc$setup)) c(.source_study_setup_line("globalenv()"), dc$run) else dc$run
        at <- if (isTRUE(dc$setup)) 2L else dc$start %||% 1L
        # (the study's datasets as the previews read them, those the code names)
        d <- tpl_data()
        names(d) <- make.names(tolower(names(d)))
        d <- d[vapply(names(d), function(n) .code_names(dc$lines, n), NA)]
        job <- .report_data_glance_start(current_study(), w$id, run, dc$targets, data = d, at = at,
                                         setup = .report_setup_files(rv$p, rv$study$meta, w$id, run, tpl_setup_kept))
        if (is.null(job)) .report_data_glance_end(NULL) else {
          tpl_data_job(list(want = w, job = job))
          # (this report's made before stay while it runs)
          list(objects = if (identical(old$id, w$id)) old$objects, making = TRUE)
        }
      }, error = function(e) list(objects = list(), error = .error_text(e, t)))
    tpl_data_res(c(w, r))
  })
  # (looked at until it ends; the screen is free meanwhile, 8-7-7-1)
  shiny::observe({
    j <- tpl_data_job()
    shiny::req(j)
    if (.rscript_going(j$job$w)) return(shiny::invalidateLater(200))
    tpl_data_job(NULL)
    r <- tryCatch(.report_data_glance_end(j$job),
                  error = function(e) list(objects = list(), error = .error_text(e, t)))
    tpl_data_res(c(j$want, r))
  })
  # The analysis step's objects (#1290, 4-1-2-5): those the analysis
  # program made at the last Trial run -- the ARD or any other --
  # one shown at a time; a pick shows another one kept, nothing is run
  # (8-7-7)
  tpl_objs <- shiny::reactive({
    id <- tpl_now()
    shiny::req(id)
    rv$ard_ver
    r <- ard_res()
    if (!is.null(r) && identical(r$scope, id) && !is.null(r$objects)) r$objects else
      .ard_objects_kept(current_study(), id)
  })
  # The step's part of the report's SPEC (#1290, 4-1-2-3): as written (the
  # template's arguments of the step, the report's own items of it) and
  # expanded with its template; read only -- the edits are the cards'
  tpl_spec_of <- shiny::reactive({
    id <- tpl_now()
    shiny::req(id)
    sp <- tryCatch(.code_spec(rv$p), error = function(e) NULL)
    o <- sp$outputs[[id]]
    shiny::req(!is.null(o))
    list(id = id, o = o, where = sp$where[[id]] %||% paste0(id, ".yml"),
         expanded = tryCatch(tflspec::tfl_template_to_spec(o, sp$study), error = function(e) NULL))
  })
  # (the whole SPEC, both, in a dialog: a link under the step's, 4-1-2-4)
  shiny::observeEvent(input$tpl_spec_show, {
    x <- tpl_spec_of()
    shiny::showModal(shiny::modalDialog(
      title = sprintf(t("SPEC of %s (read only)"), x$id),
      .tpl_spec_view(x$where, .yaml_of_output(x$o),
                     if (!is.null(x$expanded)) .yaml_of_output(x$expanded), t, key = "_all"),
      size = "l", easyClose = TRUE, footer = shiny::modalButton(t("Close"))))
  })
  # (a pane for each kind of template report: an output id is in the page once)
  for (sfx in c("", "_lf", "_fig")) local({
    sfx <- sfx
    output[[paste0("tpl_data_head", sfx)]] <- shiny::renderUI({
      dc <- tpl_data_code()
      shiny::req(!is.null(dc$file))
      shiny::p(class = "small text-muted mb-1",
               sprintf(t("The data part of %s: the lines that make the report's data."), dc$file))
    })
    output[[paste0("tpl_data_code", sfx)]] <- shiny::renderText({
      dc <- tpl_data_code()
      if (!is.null(dc$error)) return(paste(t("The code cannot be written yet:"), dc$error))
      if (!length(dc$lines)) return(paste("#", t("This report's program has no data part.")))
      paste(dc$lines, collapse = "\n")
    })
    output[[paste0("tpl_data_sets", sfx)]] <- shiny::renderUI({
      id <- tpl_now()
      shiny::req(id)
      # (a required value empty: said as the head says it, 2-4-1)
      miss <- tpl_missing_items(id)
      if (length(miss)) return(tpl_missing_alert(miss))
      r <- tpl_data_res()
      # (an analysis that stops the ARD's program: in the check's words)
      if (identical(r$id, id) && isTRUE(r$code$ard) && !is.null(r$error)) {
        said <- .review_ard_errors(report_review(id), id, t)
        if (length(said)) r$error <- said
      }
      .tpl_data_sets_ui(if (!is.null(r) && identical(r$id, id)) r, t, key = paste0("data", sfx))
    })
    output[[paste0("tpl_ard_pane", sfx)]] <- shiny::renderUI({
      id <- tpl_now()
      shiny::req(id)
      rv$ard_ver
      out <- "output/ard/ard.rds"
      run <- shiny::p(class = "small text-muted mb-1",
                      sprintf(t("A run saves it in the study's ARD (%s)."), out))
      # no ARD made yet: Trial run makes it
      if (.report_uses_ard(rv$p, id) && is.null(tpl_ard_of(id))) {
        return(shiny::tagList(
          shiny::p(class = "small text-muted mb-1", t("Trial run shows the ARD this report's analyses make.")), run))
      }
      old <- if (tpl_ard_outdated(id)) {
        shiny::p(class = "small text-warning mb-1", t("Changed since: the ARD is outdated (Trial run makes it again)"))
      }
      # (the ARD's line, a code report's above its tabs: here, #1290)
      line <- tryCatch({
        .ard_card_ui(ard_card_summary(meta_of(id), page_by = .page_by_of(rv$p, id), tr = t), t, all = FALSE)
      }, error = function(e) NULL)
      objs <- tpl_objs()
      bodies <- c(list(ard = shiny::tagList(
        run, shiny::div(class = "rp-resize", DT::DTOutput(paste0("tpl_ard_table", sfx), height = "auto", fill = FALSE)))),
        Map(function(nm, x) .tpl_obj_body(nm, x, t), setdiff(names(objs), "ard"), objs[setdiff(names(objs), "ard")]))
      note <- if (length(bodies) == 1L) {
        # (its rows taken from the study's ARD: no program ran -- fetch_ard())
        if (identical(tryCatch(ard_info(current_study(), id)$made, error = function(e) NULL), "study")) {
          t("Its ARD is the study's (an official run's): the analysis program did not run here, so only the ARD is listed.")
        } else t("Trial run lists the other objects the program makes.")
      }
      shiny::tagList(old, line, .tpl_objs_ui(paste0("ard", sfx), bodies, t, note = note))
    })
    output[[paste0("tpl_ard_table", sfx)]] <- DT::renderDT({
      id <- tpl_now()
      shiny::req(id)
      rv$ard_ver
      shiny::validate(shiny::need(.report_uses_ard(rv$p, id), t("This report uses no ARD.")))
      a <- tpl_ard_of(id)
      # (no ARD yet: the badge and the ARD line above say it)
      shiny::req(!is.null(a))
      DT::datatable(ard_view(a), rownames = FALSE, filter = "top",
                    selection = "none", class = "compact stripe nowrap", fillContainer = FALSE,
                    options = list(pageLength = 50, scrollX = TRUE, scrollY = "55vh",
                                   scrollCollapse = TRUE, dom = "tip"))
    })
    # (R code: the analysis program, whole -- 4-1-2-3)
    output[[paste0("tpl_ard_code", sfx)]] <- shiny::renderText(tpl_ard_program())
    output[[paste0("tpl_ard_code_head", sfx)]] <- shiny::renderUI({
      id <- tpl_now()
      shiny::req(id)
      shiny::p(class = "small text-muted mb-1",
               shiny::code(file.path(study_layout()[["programs_ard"]], .ard_prog_name(id))))
    })
    # SPEC: the step's part of the report's SPEC (the page step's is the
    # page's own pane, page_spec_view); a report that makes no ARD, its
    # content's in the analysis step (as its other tabs)
    output[[paste0("tpl_step_spec", sfx)]] <- shiny::renderUI({
      x <- tpl_spec_of()
      st <- input$step %||% "data"
      if (identical(st, "ard") && !.report_uses_ard(rv$p, x$id)) st <- "content"
      shiny::req(st %in% c("data", "ard", "content"))
      part <- .tpl_step_spec(x$o, x$expanded, st)
      shiny::tagList(
        .tpl_spec_view(x$where, .yaml_of_output(part$written),
                       if (!is.null(part$expanded)) .yaml_of_output(part$expanded), t, key = sfx),
        shiny::tags$button(
          type = "button", class = "btn btn-sm btn-link p-0 small",
          onclick = "Shiny.setInputValue('tpl_spec_show', Math.random(), {priority: 'event'})",
          t("The SPEC as written, and expanded with its template (read only)")))
    })
    # SPEC: the report's YAML file as written, and expanded (the template's
    # items with the report's over them), read only
    output[[paste0("tpl_code_expanded", sfx)]] <- shiny::renderUI({
      id <- tpl_now()
      shiny::req(id)
      sp <- tryCatch(.code_spec(rv$p), error = function(e) NULL)
      o <- sp$outputs[[id]]
      shiny::req(!is.null(o))
      code <- tryCatch({
        b <- tflspec::tfl_template_to_spec(o, sp$study)
        # (with the study: a figure's code makes its set's subjects first,
        # or says in a stop() line why it cannot)
        r <- tflspec::tfl_resolve_output(b, sp$study)
        paste(tflspec::tfl_content_code(r, pipe = "|>", study = .content_study(r, sp$study)),
              collapse = "\n")
      }, error = function(e) .error_text(e, t))
      shiny::tags$details(
        class = "mt-2",
        shiny::tags$summary(class = "small", t("The content's code expanded")),
        shiny::div(class = "rp-code", shiny::tags$pre(class = "small rp-flow", code)))
    })
  })
  .srv_keep(environment())
}
