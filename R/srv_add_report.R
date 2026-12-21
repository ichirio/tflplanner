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
  # (a figure with no data yet: its set on a data map made for it, canon 11-15)
  if (has && identical(o$kind, "figure") && !length(o$data)) o$data <- list(population = population[1L])
  o <- tflspec::tfl_set_report_set(o, if (has) population[1L] else NA_character_, study)
  # (a data map's set first in it, as the YAML reads it; a map left empty and
  # the `common:` left empty taken out)
  d <- o$data
  if (is.list(d) && !is.null(names(d)) && "population" %in% names(d)) {
    o$data <- d[c("population", setdiff(names(d), "population"))]
  }
  if (is.list(o$data) && !length(o$data)) o$data <- NULL
  if (is.list(o$common) && !length(o$common)) o$common <- NULL
  o
}
.srv_add_report <- function() {
  shiny::observeEvent(input$add_ok, {
    # (OK is never greyed out: an empty ID says so and marks the field, 3-2-10)
    if (!dlg_require(c(modal_id = t("Report ID (output_id)")), extra = tpl_missing_ids())) return()
    id <- .id_with_prefix(input$modal_id, input$modal_type)
    d <- trimws(input$modal_desc)
    desc <- if (nzchar(d)) d else NA
    # (templates that cannot go together: tflspec's error, nothing made, 2-4-7-2)
    pk <- tpl_pick_now()
    if (!is.null(pk$error)) return(notify(.tpl_pick_error_text(pk$error, t), "error"))
    style_only <- tpl_style_only()
    if (!style_only && !tpl_check_args()) return()
    # (a new report until the study is saved: the usual cards, empty -- #440)
    bnew$ids <- unique(c(bnew$ids, id))
    if (!style_only) return(add_template_report(id, desc))
    # styles only: the report's own cards over them, a report as code
    # (2-4-7-3); written into the spec with their names (a study with no
    # YAML spec yet: the sheets, its kind's usual styles)
    if (!is.null(rv$p$spec)) return(add_style_report(id, desc, pk$name))
    sec <- trimws(input$modal_section %||% "")
    p2 <- guarded(add_output(rv$p, id, description = desc,
                             type = input$modal_type,
                             section = if (nzchar(sec)) sec else NA_character_))
    pop <- input$modal_pop %||% ""
    if (!is.null(p2) && nzchar(pop)) {
      p2 <- guarded(set_report_population(p2, id, pop))
      if (!is.null(p2)) attr(p2, "made") <- attr(p2, "left") <- NULL
    }
    after_id_change(p2, id)
    # the new report's own tab
    if (!is.null(p2)) go(switch(input$modal_type,
      table = "tables", listing = "lf", figure = "content", "outputs"))
  })
  # -- template reports (R/template_report.R, #440) ---------------------------
  tpl_data <- function() .tpl_data_cols(rv$study$path, rv$p)
  tpl_all_cols <- function() unique(unlist(lapply(tpl_data(), names)))
  # an argument's heading: "meaning (name)", its doc in the (i)
  # (.tpl_arg_heading(): its short meaning; the doc itself when it has none)
  tpl_label <- function(prm, key = NULL) {
    if (identical(prm$name, "population") && isTRUE(prm$hidden)) {
      prm$doc <- "the analysis set's id (SAF)"
      prm$doc_ja <- NULL
    }
    short <- .tpl_arg_short(prm, t)
    # (as a card's field labels itself: its meaning, then its (name) small, builder_label())
    lab <- builder_label(.tpl_arg_heading(prm, t), prm$name, "arg", lang)
    # (the help: tflspec's Japanese when it gives one, .tpl_doc_shown())
    help <- .tpl_doc_shown(prm, t, lang)
    shiny::span(lab, if (isTRUE(prm$required)) shiny::span(class = "rp-req", title = t("Required"), "*"),
                if (!is.null(key)) help_tip(.tpl_info_text(help, key, t)) else
                  if (!is.na(short) && nzchar(help)) help_tip(help))
  }
  # the input of an argument, by its type (.tpl_type(): the type its
  # definition declares, guessed only when it declares none).  `params`,
  # `args`: the template's parameters and the report's arguments (a levels
  # parameter's variable is another's value).  `say_first`: the dialog's, whose
  # columns field tells the server its rows from the start.  `tpl`: the
  # template's name, for the suggestion of a field that has no value and no
  # default (its placeholder and the top of its choices; never filled in)
  # the suggestion for a template's argument, from the dialog's data (none: character());
  # `args$data`: the dataset it reads, when not the template's default
  tpl_suggestion <- function(tpl, arg, params = list(), args = list()) {
    .tpl_suggest_for(tpl, arg, tpl_data(), args, if (length(params)) params else .tpl_params(tpl),
                     study = rv$p$spec$study)
  }
  # the dataset chosen in the dialog's `data` field (NULL: the template's default)
  tpl_cur_data <- function(nm) {
    v <- input[[tpl_arg_id(nm, "data")]]
    if (is.character(v) && length(v) == 1L && nzchar(v)) v
  }
  tpl_widget <- function(input_id, prm, value, dataset = NULL, params = list(), args = list(),
                         label = tpl_label(prm), say_first = FALSE, tpl = NULL,
                         none = FALSE, rows = NULL, name = tpl) {
    data <- tpl_data()
    type <- .tpl_type(prm, tpl_all_cols())
    cols <- .tpl_columns(data, dataset %||% .tpl_vars_dataset(prm, data))
    shown <- if (is.null(value)) prm$default else value
    # (`!unset`: the "(none)" switch on; `none`, a study reference with no
    # value, or the unset: the placeholder says "(none)")
    unset <- .is_unset(shown)
    if (unset) shown <- NULL
    none <- isTRUE(none) || unset
    lab <- label
    # (a study reference with no value: its light placeholder says "(none)")
    ph <- function(x) if (none) t("(none)") else t(x)
    # (a value taken away with x: the list closed again)
    shut <- I("function() { this.close(); this.blur(); }")
    rm_btn <- list(plugins = list("remove_button"), onItemRemove = shut)
    sugg <- if (!is.null(tpl) && type %in% c("vars", "var", "chips", "levels") && .tpl_blank(shown)) {
      tpl_suggestion(tpl, prm$name, params,
                     if (is.null(args$data) && !is.null(dataset)) c(args, list(data = dataset)) else args)
    } else character()
    w <- switch(type,
      population = {
        # (a required set with no value: the report's purpose proposes one,
        # grey, never filled in; when the purpose is not clear, a note)
        ps <- if (isTRUE(prm$required) && !is.null(tpl) && .tpl_blank(shown)) {
          .tpl_suggest_population(rv$p, tpl, shiny::isolate(input$modal_desc))
        } else character()
        if (length(ps)) .tpl_suggest_select(input_id, lab, pop_choices(), ps, FALSE, list(), t) else
          shiny::tagList(
            shiny::selectInput(input_id, lab, pop_choices(),
                               selected = as.character(shown %||% ""), width = "100%"),
            if (!is.null(attr(ps, "note"))) shiny::div(class = "form-text text-muted", t(attr(ps, "note"))))
      },
      data = shiny::selectInput(
        input_id, lab,
        c(if (is.null(shown)) stats::setNames("", ph("(default)")),
          union(as.character(shown %||% character()), names(data))),
        selected = as.character(shown %||% "")[1L], width = "100%"),
      levels = {
        vr <- .tpl_levels_of(prm, params, args)
        lv <- .tpl_levels(data, vr, dataset)
        several <- isTRUE(prm$multiple)
        if (length(sugg)) .tpl_suggest_select(
          input_id, lab, c(if (!several) stats::setNames("", ph("(not chosen)")), lv), sugg, several,
          c(if (several) rm_btn, list(create = TRUE)), t) else
        shiny::selectizeInput(
          input_id, lab,
          c(if (!several) stats::setNames("", ph("(not chosen)")),
            union(as.character(shown %||% character()), lv)),
          selected = as.character(shown %||% if (several) character() else ""),
          multiple = several, width = "100%",
          options = c(if (several) rm_btn, list(create = TRUE)))
      },
      flag = bslib::input_switch(input_id, lab, value = isTRUE(shown), width = "100%"),
      number = shiny::numericInput(input_id, lab, value = .num_or_null(shown), width = "100%", updateOn = "blur"),
      vars = if (length(sugg)) .tpl_suggest_select(
        input_id, lab, cols, sugg, TRUE,
        list(plugins = list("remove_button", "drag_drop"), onItemRemove = shut), t) else
        shiny::selectizeInput(input_id, lab, union(as.character(shown), cols),
                                   selected = as.character(shown), multiple = TRUE,
                                   width = "100%",
                                   options = list(plugins = list("remove_button", "drag_drop"),
                                                  onItemRemove = shut)),
      var = if (length(sugg)) .tpl_suggest_select(input_id, lab, c("", cols), sugg, FALSE, list(), t) else
        shiny::selectizeInput(input_id, lab, c("", union(as.character(shown %||% character()), cols)),
                                  selected = as.character(shown %||% ""), width = "100%"),
      chips = if (length(sugg)) .tpl_suggest_select(
        input_id, lab, character(), sugg, TRUE, c(rm_btn, list(create = TRUE)), t) else
        shiny::selectizeInput(
        input_id, lab, as.character(shown), selected = as.character(shown), multiple = TRUE,
        width = "100%", options = c(rm_btn, list(create = TRUE))),
      choice = shiny::selectInput(
        input_id, lab, c(if (is.null(shown)) stats::setNames("", ph("(default)")),
                         union(as.character(shown %||% character()), as.character(prm$choices))),
        selected = as.character(shown %||% "")[1L], width = "100%"),
      choices = shiny::selectizeInput(
        input_id, lab, union(as.character(shown), as.character(prm$choices)),
        selected = as.character(shown), multiple = TRUE, width = "100%", options = rm_btn),
      # (a pick from the def's source words: objects(data), study_data, ...;
      # a value it does not offer kept, and one typed where the def allows)
      pick = ,
      picks = {
        several <- identical(type, "picks")
        ctx <- .tpl_table_ctx(data, dataset, args, params, populations = pop_choices(), rows = rows)
        ch <- tryCatch(.choice_values(prm$sources, ctx, tflplanner_language(), values = prm$choices),
                       error = function(e) character())
        cur <- as.character(shown %||% character())
        # (a required `param` with no value: the data's PARAMCD values are the
        # proposals; the only one is used)
        pv <- if (!several && identical(prm$name, "param") && isTRUE(prm$required) && !length(cur)) {
          u <- unique(as.character(unlist(ch)))
          u <- u[!is.na(u) & nzchar(u)]
          if (length(u)) u else .tpl_suggest_param(data, .tpl_source_dataset(args, params))
        } else character()
        if (length(pv) == 1L) cur <- pv
        miss <- setdiff(cur, unlist(ch))
        if (length(miss)) ch <- if (is.list(ch)) c(as.list(stats::setNames(miss, miss)), ch) else c(miss, ch)
        if (length(pv) > 1L) .tpl_suggest_select(input_id, lab, c("", pv), pv, FALSE, list(), t) else
        shiny::selectizeInput(
          input_id, lab,
          if (several) ch else c(stats::setNames("", ph(if (is.null(prm$default)) "(not chosen)" else "(default)")),
                                 ch),
          selected = if (several) cur else if (length(cur)) cur[1L] else "",
          multiple = several, width = "100%",
          options = c(if (several) rm_btn, list(create = !isFALSE(prm$free))))
      },
      # (a listing's columns: the data's, in order, each its heading and
      # width -- the template's `data` field beside it, by its id)
      columns = .tpl_columns_widget(input_id, lab, shown, data,
                                    data_id = sub("__columns$", "__data", input_id),
                                    dataset = args$data %||% params$data$default %||% dataset, t = t,
                                    say_first = say_first),
      text = {
        txt <- if (is.null(shown)) "" else .tpl_show(shown)
        # (a text of several lines -- a heading "{col}\nN={n}": a box that
        # keeps its line breaks; a one-line field would drop them)
        if (grepl("\n", txt, fixed = TRUE)) {
          shiny::textAreaInput(input_id, lab, value = txt, width = "100%", updateOn = "blur",
                               rows = min(6L, length(strsplit(txt, "\n", fixed = TRUE)[[1L]]) + 1L))
        } else {
          shiny::textInput(input_id, lab, value = txt, width = "100%", updateOn = "blur",
                           placeholder = if (none) t("(none)") else if (is.null(prm$default)) t("(default)"))
        }
      },
      # (an R condition: the builder's R field, the dataset's columns as it is typed)
      r = .tpl_r_field(input_id, lab, shown, cols,
                       placeholder = if (is.null(prm$default)) t("(default)")),
      # (a def's table, a map or rows: the table field -- a row a line, the
      # template's own rows read only on top; its value the report's rows)
      table = {
        ctx <- .tpl_table_ctx(data, dataset, args, params, rows = rows)
        spec <- .tpl_table_spec(prm, ctx, shown, tflplanner_language())
        # (a !series default: the series' value shown light, as candidates --
        # only an entry typed over is the report's, canon 1.39)
        cand <- if (!unset && !is.null(name)) .tpl_series_value(rv$p$spec$study, name, prm)
        shiny::div(class = "form-group shiny-input-container w-100",
                   shiny::tags$label(class = "control-label", `for` = input_id, lab),
                   .field_table(input_id, spec, shown, fixed_rows = prm$fixed_rows, lang = tflplanner_language(),
                                candidates = cand))
      },
      list = {
        txt <- .tpl_list_text(shown, prm)
        if (is.null(txt)) {
          # (a value the rows cannot show -- a map of per-row formats, `!r` guards:
          # its YAML, edited in the box)
          ytxt <- .tpl_yaml_block(shown)
          ta <- shiny::textAreaInput(
            input_id, with_tip(lab, t("YAML: a `name: value` line each; `!r code` is raw R")),
            value = ytxt, width = "100%", updateOn = "blur",
            rows = max(3L, min(15L, length(strsplit(ytxt, "\n")[[1L]]) + 1L)))
          htmltools::tagQuery(ta)$find("textarea")$addClass("font-monospace")$allTags()
        } else {
          shiny::div(
            shiny::textAreaInput(
              input_id, with_tip(lab, sprintf(t("A line a row: %s"), paste(.tpl_list_fields(prm), collapse = " | "))),
              value = txt, width = "100%", updateOn = "blur",
              rows = max(2L, min(8L, length(strsplit(txt, "\n")[[1L]]) + 1L)),
              placeholder = if (none) t("(none)") else paste(.tpl_list_fields(prm), collapse = " | ")))
        }
      },
      # (a sequence of plain values -- a heading's lines, sort keys, breaks:
      # a value a line, read by .tpl_lines_parse())
      lines = {
        txt <- .tpl_lines_text(shown)
        shiny::textAreaInput(
          input_id, lab, value = txt, width = "100%", updateOn = "blur",
          rows = max(2L, min(8L, length(strsplit(txt, "\n", fixed = TRUE)[[1L]]) + 1L)),
          placeholder = if (none) t("(none)") else t("(default)"))
      })
    .tpl_none_wrap(w, input_id, type, prm, unset, t)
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
  # (the study's templates read ahead once its screen is drawn, #1086: the
  # dialog's first opening then reads none of them, .tpl_warm(); one a
  # tick, the page answering between)
  tpl_warm_on <- function(dir, nm = NULL) {
    if (session$isClosed() || !identical(shiny::isolate(rv$study$path), dir)) return(invisible(NULL))
    if (is.null(nm)) {
      nm <- .tpl_warm_names(dir)
    } else {
      .tpl_warm_one(dir, nm[[1L]])
      nm <- nm[-1L]
    }
    if (length(nm)) later::later(function() tpl_warm_on(dir, nm), 0.05)
  }
  shiny::observeEvent(rv$study$path, {
    dir <- rv$study$path
    session$onFlushed(function() later::later(function() tpl_warm_on(dir)), once = TRUE)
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
    # each template's arguments drawn once, shown when it is the chosen one
    # of the kind shown (a template of several kinds is in each one's list:
    # one set of inputs)
    # (a style asks no argument: the templates with processing only)
    lines <- lapply(trees, function(tr) tr$name[tr$selectable])
    picks <- lapply(trees, function(tr) tr$name[tr$selectable & tr$group != "page_look"])
    all_tp <- unique(unlist(picks, use.names = FALSE))
    # (the list's heading once, its order's switch under it, then the list
    # of the kind shown)
    shiny::tagList(
      shiny::tags$label(class = "control-label mb-0", t("Template (template)")),
      .tpl_tree_order_input(t), lapply(report_types(), function(kind) {
      shiny::conditionalPanel(
        sprintf("input.modal_type == '%s'", kind),
        if (!length(lines[[kind]])) {
          shiny::div(class = "alert alert-secondary py-1 small",
                     t("No template of this kind: choose Code."))
        } else .tpl_tree_input(tpl_input(kind), NULL, trees[[kind]], kind, t, desc = desc))
    }),
    shiny::uiOutput("modal_tpl_error"),
    lapply(all_tp, function(nm) {
      prm_all <- .tpl_params(nm)
      prm <- .tpl_shown(prm_all)
      req_p <- Filter(function(x) isTRUE(x$required), .tpl_dialog_shown(prm_all))
      # (the report's analysis set: one control for every template with an
      # argument of role population, asked first -- in the box here, in the
      # data block of a KM type's)
      if (.tpl_asks_report_pop(prm_all) && !.tpl_own_data(prm_all)) {
        req_p <- c(list(.tpl_pop_param(prm_all)), req_p)
      }
      ks <- names(picks)[vapply(picks, function(p) nm %in% p, NA)]
      # (shown while it is one of the templates picked)
      shiny::conditionalPanel(
        paste(sprintf("(input.modal_type == '%s' && [].concat(input['%s'] || []).indexOf('%s') >= 0)",
                      ks, tpl_input(ks), nm),
              collapse = " || "),
        if (.tpl_own_data(prm_all)) tpl_modal_data_ui(nm),
        if (!length(req_p)) {
          shiny::p(class = "small text-muted",
                   t("No argument is required: every one has its default."))
        } else shiny::div(
          class = "border rounded p-2 mb-2",
          shiny::h6(t("Required arguments")),
          # (a template with a `data` argument: drawn again when it changes)
          if (is.null(prm$data)) tpl_req_widgets(nm) else
            shiny::uiOutput(tpl_arg_id(nm, ".req_box"))))
    }),
    # the chosen template's other arguments, with their defaults (drawn for
    # it alone: a template has a dozen)
    shiny::uiOutput("tpl_modal_more"))
  }
  # the dialog's required arguments of a template, for the dataset `ds` (NULL:
  # the template's default); the study's value first (a table's `by` has none:
  # the planner only suggests settings.treatment, in grey)
  tpl_req_widgets <- function(nm, ds = NULL) {
    prm_all <- .tpl_params(nm)
    prm <- .tpl_shown(prm_all)
    req_p <- Filter(function(x) isTRUE(x$required), .tpl_dialog_shown(prm_all))
    sv <- .tpl_series_values(rv$p$spec$study, nm)
    shiny::tagList(
      # (the report's analysis set, asked first, as in the static list above;
      # a template's `population` argument is no field of its own)
      if (.tpl_asks_report_pop(prm_all) && !.tpl_own_data(prm_all)) tpl_pop_widget(nm),
      lapply(req_p, function(x) {
        tpl_widget(tpl_arg_id(nm, x$name), x, tpl_start(x, nm, sv),
                   dataset = ds %||% prm$data$default, params = prm, say_first = TRUE, tpl = nm,
                   rows = .tpl_data_rows(nm, params = prm_all))
      }))
  }
  # The report's analysis set in the dialog: one control for every template
  # that asks it (.tpl_asks_report_pop(): every one) -- the study's
  # populations only, its start the study's value else the template's
  # default.  ADSL's Y/N flags no population says are told in its (i), not
  # as lines under it: a flag that is an analysis set is registered in the
  # study first (#868)
  tpl_pop_widget <- function(nm) {
    x <- .tpl_pop_param(.tpl_params(nm))
    # ("(not chosen)" is its none: no "(none)" beside it)
    x$unset <- "stop"
    lab <- shiny::span(
      t("This report's population"),
      if (isTRUE(x$required)) shiny::span(class = "text-danger", " *"),
      help_tip(c(
        t("The report's analysis set: one of the study's populations (spec/data.yml populations). The report's subjects are its subjects."),
        tpl_flags_text())))
    tpl_widget(tpl_arg_id(nm, "population"), x, tpl_start(x, nm),
               label = lab, say_first = TRUE, tpl = nm)
  }
  # ADSL's Y/N flags no study population says, told in the (?) of a report's
  # set control (the Create dialog's, the data step's), not as lines under
  # it: not offered -- a flag that is an analysis set is registered in the
  # study first (#868, codex review 9).  NULL when there are none.
  tpl_flags_text <- function() {
    fl <- .tpl_flags_undefined(tpl_data()[[tflspec::.subject_data()]], rv$p$ard$populations)
    if (!length(fl)) return(NULL)
    sprintf(t("ADSL's Y/N flags %s are not study populations: a flag that is a real analysis set is registered as a study population (spec/data.yml populations) first, then chosen here."),
            paste(fl, collapse = ", "))
  }
  # (... drawn again, for a template with a `data` argument, when the dataset in
  # it changes: its columns and suggestions are the new dataset's; one output a
  # template, bound the first time it is chosen)
  tpl_req_bound <- new.env()
  shiny::observeEvent(tpl_chosen(), {
    nm <- tpl_chosen()
    if (is.null(.tpl_shown(.tpl_params(nm))$data) || exists(nm, tpl_req_bound, inherits = FALSE)) return()
    assign(nm, TRUE, envir = tpl_req_bound)
    box <- tpl_arg_id(nm, ".req_box")
    output[[box]] <- shiny::renderUI({
      ds <- tpl_cur_data(nm)
      shiny::isolate(tpl_req_widgets(nm, ds))
    })
    shiny::outputOptions(output, box, suspendWhenHidden = FALSE)
  })
  # (an argument's value as the dialog starts it: the sample value too when
  # reports are written in full)
  tpl_start <- function(x, nm, sv = .tpl_series_values(rv$p$spec$study, nm)) {
    .tpl_dialog_start(x, rv$p$spec$study, identical(.report_params(), "full"), sv)
  }
  output$tpl_modal_more <- shiny::renderUI({
    nm <- tpl_chosen()
    shiny::req(nm)
    prm <- .tpl_shown(.tpl_params(nm))
    opt <- Filter(function(x) !isTRUE(x$required), .tpl_dialog_shown(.tpl_params(nm)))
    if (!length(opt)) return(NULL)
    # (the key arguments right under the required ones, open, with their marker,
    # and those that start with a sample value, to be seen and edited; the folded
    # group holds the rest)
    sv <- .tpl_series_values(rv$p$spec$study, nm)
    smp <- function(x) {
      is.null(.tpl_dialog_start(x, rv$p$spec$study, series = sv)) && !is.null(tpl_start(x, nm, sv))
    }
    top <- Filter(function(x) .tpl_is_key(x) || smp(x), opt)
    opt <- opt[setdiff(names(opt), names(top))]
    drows <- .tpl_data_rows(nm, params = .tpl_params(nm))
    draw <- function(x, label = tpl_label(x)) tpl_widget(
      tpl_arg_id(nm, x$name), x, tpl_start(x, nm, sv), dataset = prm$data$default, params = prm,
      label = label, say_first = TRUE, tpl = nm, rows = drows)
    key_ui <- lapply(top, function(x) {
      if (.tpl_is_key(x)) draw(x, shiny::span(tpl_label(x), " ", .tpl_key_tag(x, t))) else draw(x)
    })
    if (!length(opt)) return(shiny::tagList(key_ui))
    shiny::tagList(key_ui, shiny::tags$details(
      class = "border rounded p-2 mb-2",
      shiny::tags$summary(class = "small fw-semibold",
                          with_tip(sprintf(t("More arguments (%d): filters, variables, columns ..."), length(opt)),
                                   t("Each starts at its default; only a value you change is written into the report."))),
      lapply(opt, draw)))
  })
  # (bound while the dialog fades in, it counts as hidden: drawn anyway)
  shiny::outputOptions(output, "tpl_modal_more", suspendWhenHidden = FALSE)
  # a template whose data stage is the report's (a KM type): the report's
  # data asked in the dialog -- its analysis set (the control a table's
  # report set has, tpl_pop_widget()), the dataset, its parameter --
  # written as its `data:`: the set its `population:`, the rest its steps
  tpl_modal_data_ui <- function(nm) {
    d <- tpl_data()
    ds_all <- sort(unique(c(names(d), toupper(stats::na.omit(rv$p$ard$datasets$dataset)))))
    first <- if ("ADTTE" %in% ds_all) "ADTTE" else ""
    pid <- tpl_arg_id(nm, ".data_param")
    did <- tpl_arg_id(nm, ".data_ds")
    if (is.null(tpl_obs[[did]])) {
      tpl_obs[[did]] <- TRUE
      shiny::observeEvent(input[[did]], {
        pcd <- tpl_data()[[toupper(input[[did]] %||% "")]]$PARAMCD
        pcd <- if (is.null(pcd)) character() else sort(unique(as.character(stats::na.omit(pcd))))
        shiny::updateSelectizeInput(session, pid, choices = c(stats::setNames("", t("(not chosen)")), pcd),
                                    selected = "")
      }, ignoreInit = TRUE)
    }
    pcd <- d[[first]]$PARAMCD
    pcd <- if (is.null(pcd)) character() else sort(unique(as.character(stats::na.omit(pcd))))
    shiny::div(
      class = "border rounded p-2 mb-2",
      shiny::h6(t("Data (the report's data: steps)")),
      if (.tpl_asks_report_pop(.tpl_params(nm))) tpl_pop_widget(nm),
      shiny::div(
        class = "d-flex flex-wrap gap-2",
        shiny::div(style = "flex: 1 1 140px",
                   shiny::selectizeInput(did, t("Dataset (read)"), c("", ds_all), selected = first,
                                         width = "100%", options = list(create = TRUE))),
        shiny::div(style = "flex: 1 1 140px",
                   shiny::selectizeInput(pid, t("Parameter (param)"),
                                         c(stats::setNames("", t("(not chosen)")), pcd),
                                         width = "100%", options = list(create = TRUE)))))
  }
  # the dialog's data as `data:` steps (NULL: not a template of the report's
  # data; `missing`: what is still to say).  Its analysis set is no step:
  # the report's `population:` (tpl_modal_args()), whose subjects tflspec
  # keeps itself
  tpl_modal_data <- function(nm) {
    if (!.tpl_own_data(.tpl_params(nm))) return(NULL)
    ds <- toupper(trimws(input[[tpl_arg_id(nm, ".data_ds")]] %||% ""))
    par <- trimws(input[[tpl_arg_id(nm, ".data_param")]] %||% "")
    if (!nzchar(ds)) return(structure(list(), missing = t("Dataset (read)")))
    if (ds != tflspec::.subject_data() && !nzchar(par)) return(structure(list(), missing = t("Parameter (param)")))
    list(steps = .tpl_steps_from(ds, NULL, par))
  }
  # what is in an argument's field (a picked "Add all suggested" is the suggestion)
  tpl_picked <- function(nm, x) {
    v <- input[[tpl_arg_id(nm, x$name)]]
    if (.tpl_suggest_all %in% v) {
      ds <- tpl_cur_data(nm)
      v <- .tpl_suggest_expand(v, tpl_suggestion(nm, x$name, .tpl_shown(.tpl_params(nm)),
                                                 if (!is.null(ds)) list(data = ds) else list()))
    }
    v
  }
  # the required arguments the dialog has (NULL: one is empty)
  # (its fields read as the card reads them: .tpl_dialog_args(), .tpl_field_arg())
  tpl_modal_args <- function(nm) {
    prm_all <- .tpl_params(nm)
    raws <- list()
    nones <- list()
    if (.tpl_asks_report_pop(prm_all)) raws["population"] <- list(input[[tpl_arg_id(nm, "population")]])
    for (x in .tpl_dialog_shown(prm_all)) {
      raws[x$name] <- list(tpl_picked(nm, x))
      nones[x$name] <- list(input[[paste0(tpl_arg_id(nm, x$name), "__none")]])
    }
    args <- .tpl_dialog_args(prm_all, raws, rv$p$spec$study, nones,
                             sample = identical(.report_params(), "full"),
                             series = .tpl_series_values(rv$p$spec$study, nm))
    if (!is.null(attr(args, "missing"))) return(args)
    dat <- tpl_modal_data(nm)
    if (!is.null(attr(dat, "missing"))) return(structure(list(), missing = attr(dat, "missing")))
    args
  }
  # Create: its missing required fields are named and marked when it is
  # pressed (it is never greyed out, 3-2-10)
  tpl_missing_ids <- function() {
    nm <- tpl_chosen()
    unname(c(tpl_input(input$modal_type %||% "table"),
      if (!is.null(nm)) c(tpl_arg_id(nm, ".data_ds"), tpl_arg_id(nm, ".data_param")),
      if (!is.null(nm)) vapply(.tpl_dialog_shown(.tpl_params(nm)),
                               function(x) tpl_arg_id(nm, x$name), "")))
  }
  # TRUE when the template and its required arguments are all there; else
  # the empty ones are named and marked, and nothing is made
  tpl_check_args <- function() {
    nm <- tpl_chosen()
    if (is.null(nm)) {
      f <- stats::setNames(t("Template"), tpl_input(input$modal_type %||% "table"))
      return(dlg_require(f, extra = tpl_missing_ids()))
    }
    args <- tpl_modal_args(nm)
    miss <- attr(args, "missing")
    if (is.null(miss)) return(TRUE)
    prm <- .tpl_params(nm)
    id <- switch(miss,
      "Dataset (read)" = tpl_arg_id(nm, ".data_ds"),
      "Parameter (param)" = tpl_arg_id(nm, ".data_param"),
      tpl_arg_id(nm, miss))
    lab <- if (!is.null(prm[[miss]])) {
      tryCatch(as.character(.tpl_arg_heading(prm[[miss]], t))[1L], error = function(e) miss)
    } else miss
    session$sendCustomMessage("rp-dlg-mark", list(all = as.list(tpl_missing_ids()), mark = list(id)))
    notify(.dlg_message(lab, t), "warning")
    FALSE
  }
  # the report head's mark of the template: "Template: tflspec_v1/f_km"
  tpl_head_link <- function(id) {
    tp <- .tpl_of(rv$p, id)
    if (is.null(tp)) return(NULL)
    shiny::tags$a(
      href = "#", class = "small",
      onclick = "Shiny.setInputValue('tpl_goto_card', Math.random(), {priority: 'event'}); return false;",
      paste0(t("Template"), ": ", tp$name))
  }
  # a template report made a code one: the template's items, with the
  # study's defaults and the report's own over them, written into the
  # report (tflspec::tfl_template_to_spec()); one way, asked first
  shiny::observeEvent(input$tpl_to_code, {
    id <- current()
    shiny::req(id, !is.null(.tpl_of(rv$p, id)))
    shiny::showModal(shiny::modalDialog(
      title = sprintf(t("Convert %s to code?"), id),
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
    if (identical(report_kind(), "table")) do_preview(id)
    notify(sprintf(t("%s is a code report now: its items are on the usual cards (save to keep it)."), id))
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
    if (loading && !isTRUE(shiny::isolate(review_hold()))) review_hold(TRUE)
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
      do_preview(id)
    }
  })
  tpl_ready_send <- function() {
    session$onFlushed(function() {
      if (session$isClosed()) return()
      session$sendCustomMessage("rp-report-ready", TRUE)
      review_last$held <- NULL
      review_hold(FALSE)
    }, once = TRUE)
  }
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
    tpl_mode_send(tpl, kind, loading = !is.null(id), ready = !is.null(id) && !tpl, id = id)
  }, ignoreNULL = FALSE, priority = 99)
  add_template_report <- function(id, desc) {
    .tpl_trace("OK", start = TRUE)
    # (not made: the page's "Loading ..." taken away again)
    fail <- function(msg, type) {
      session$sendCustomMessage("rp-report-ready", TRUE)
      if (!is.null(msg)) notify(msg, type)
    }
    nm <- tpl_chosen()
    if (is.null(nm)) return(fail(t("Choose a template"), "warning"))
    args <- tpl_modal_args(nm)
    if (!is.null(attr(args, "missing"))) {
      return(fail(sprintf(t("Fill in the required argument %s."), attr(args, "missing")), "warning"))
    }
    if (is.null(rv$p$spec)) {
      return(fail(t("A template report needs the study's YAML spec (save the study first)."), "error"))
    }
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
    # (a KM type: its data the report's own `data:` steps, from the dialog.
    # The analysis set -- the dialog's one set control, #868 -- is written by
    # the one setter, .write_report_population(), where the report's set
    # lives, never in `common:` (A2-T): a figure's on its data's
    # `population:` (no step of it, canon 11-15), a template's set argument,
    # and the template's `population` argument where it takes one, the same
    # value (H5).  A set the template's own default already is (demog's
    # SAF, canon 11-15 (1)) is not written: the template holds it)
    dat <- tpl_modal_data(nm)
    pop <- as.character(attr(args, "population") %||% NA_character_)
    attr(args, "population") <- NULL
    # (straight into the spec: its toc line and its file, the view of
    # that report alone -- .spec_add_output(); its set then written as every
    # report's is, .write_report_population())
    p2 <- guarded({
      o <- .new_template_output(id, kind, .tpl_write_args(list(name = full), args), rv$p$spec$study,
                                label = if (is.na(desc)) NA_character_ else desc,
                                data = if (length(dat$steps)) list(steps = dat$steps), sample = FALSE)
      .spec_add_template(rv$p, o, label = desc, section = if (nzchar(sec)) sec else NA_character_,
                         population = pop)
    })
    .tpl_trace("written into the spec")
    if (is.null(p2)) {
      tpl_pending$id <- NULL
      return(tpl_mode_send(!is.null(.tpl_of(rv$p, current() %||% "")), report_kind()))
    }
    after_id_change(p2, id)
    if (!is.null(p2)) go(switch(kind, table = "tables", listing = "lf", figure = "content", "outputs"))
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
      if (!is.null(p2)) attr(p2, "made") <- attr(p2, "left") <- NULL
    }
    after_id_change(p2, id)
    if (!is.null(p2)) go(switch(kind, table = "tables", listing = "lf", figure = "content", "outputs"))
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
  # (a write the page shows already, tpl_write(redraw = FALSE): the card is
  # left as it is while this flush is drawn -- it stands for "drawn as it was",
  # which the page keeps, .tpl_js)
  tpl_held <- FALSE
  tpl_obs <- new.env()
  # (a table field's edit that changes what the card shows around it: the
  # report whose card is drawn again once the focus leaves the table)
  tpl_tbl_due <- NULL
  shiny::observeEvent(input$tpl_tbl_left, {
    due <- tpl_tbl_due
    tpl_tbl_due <<- NULL
    if (!is.null(due) && identical(due, current())) tpl_ver(tpl_ver() + 1L)
  })
  # (per report, template and argument: the values its writes replaced, and when)
  tpl_past <- new.env()
  tpl_iid <- function(name, a) paste0("tpl_", .tpl_id_part(name), "__", .tpl_id_part(a))
  # (`population`: the report's analysis set written too, after the steps --
  # on the data map they make, .o_set_population(); NULL leaves it.  The toc
  # line always follows the report's set as written, also when an argument
  # write moved it, so the list and the designer read the same set)
  # A report written in full stays so: an argument taken back is written at
  # its default, another template's are all written.
  tpl_write <- function(id, args, name = NULL, steps = NULL, redraw = TRUE, population = NULL) {
    p2 <- guarded({
      p <- .spec_in_step(rv$p)
      full <- .report_is_full(p, id)
      o <- .tpl_output(p, id, args, name = name)
      if (length(steps)) o$data$steps <- steps
      if (full) o <- tflspec::tfl_report_params(o, p$spec$study, params = "full")
      .write_report_population(p, id, population, output = o)
    })
    if (is.null(p2)) return(invisible(FALSE))
    rv$p <- p2
    rv$bver <- rv$bver + 1L
    rv$status_ver <- rv$status_ver + 1L
    if (redraw) tpl_ver(tpl_ver() + 1L) else {
      tpl_held <<- TRUE
      session$onFlushed(function() tpl_held <<- FALSE, once = TRUE)
    }
    bump()
    invisible(TRUE)
  }
  tpl_edit <- function(name, a, v) {
    id <- current()
    tp <- .tpl_of(rv$p, id %||% "")
    if (is.null(tp) || !identical(tp$name, name)) return()
    prm <- .tpl_params(name)[[a]]
    type <- .tpl_type(prm, tpl_all_cols())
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
      if (!is.null(sh) && identical(trimws(v), .tpl_show(sh))) return()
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
      notify(sprintf(t("%s is not valid YAML, so it is not changed: %s"), a, conditionMessage(val)), "error")
      tpl_ver(tpl_ver() + 1L)
      return()
    }
    # (a field drawn again says its value back: what it shows already --
    # the report's, the study's or the default -- is no edit)
    # (a switch drawn off for its "(none)" says FALSE when drawn: not an edit
    # unless the switch was moved by hand, .tpl_flag_off_drawn())
    if (.tpl_flag_off_drawn(type, val, shown, input[[paste0(tpl_iid(name, a), "__none")]])) return()
    if (.tpl_table_none_drawn(type, val, shown)) return()
    list_key <- function(z) .tpl_list_text(z, prm) %||% .tpl_yaml_block(z)
    same <- if (!is.na(su <- .same_unset(val, shown))) su else if (identical(type, "table")) {
      identical(.tpl_table_key(val, prm), .tpl_table_key(shown, prm))
    } else if (type %in% c("list", "columns")) {
      identical(list_key(val), list_key(shown))
    } else if (is.null(val) || is.null(shown)) {
      # (an argument written `~` is drawn empty, and an empty field says so back)
      is.null(val) && is.null(shown)
    } else identical(as.character(unlist(val)), as.character(unlist(shown)))
    if (same) return()
    # (a field drawn from a card older than its last write says the value it
    # had then: not an edit -- drawn again, it shows the report's.  A person
    # who really types the old value again within the window sees the field
    # go back and types it once more)
    key <- paste(id, name, a)
    now <- as.numeric(Sys.time())
    as_key <- function(z) if (.is_unset(z)) .none_word else if (identical(type, "table")) .tpl_table_key(z, prm) else
      if (type %in% c("list", "columns")) list_key(z) else
      paste(as.character(unlist(z)), collapse = "\n")
    # (a table field is not drawn again while it is typed in: what it says is
    # what it shows -- a value typed and taken back again is an edit)
    if (!identical(type, "table") && .tpl_stale_say(as_key(val), tpl_past[[key]], now)) {
      tpl_ver(tpl_ver() + 1L)
      return()
    }
    args <- .tpl_set_arg(tp$args, prm, val)
    if (identical(args, tp$args)) return()
    # (the columns field shows its edit already, and a redraw takes the focus
    # from its table: the card is drawn again only when what it shows around
    # the field changes -- the field given or not, the required ones missing.
    # A table field's is put off until the focus leaves the table
    # (tpl_tbl_left): the first value typed into it is never cut off)
    around <- is.null(tp$args[[a]]) != is.null(args[[a]]) ||
      !identical(.tpl_missing(name, tp$args, rv$p$spec$study), .tpl_missing(name, args, rv$p$spec$study))
    redraw <- !type %in% c("columns", "table") || (around && !identical(type, "table"))
    # (the "(none)" button is outside the table: drawn again at once)
    if (identical(type, "table") && .is_unset(val)) redraw <- TRUE
    if (around && !redraw) tpl_tbl_due <<- id
    if (isTRUE(tpl_write(id, args, redraw = redraw))) {
      keep <- tpl_past[[key]] %||% data.frame(v = character(), t = numeric())
      keep <- keep[now - keep$t <= 60, , drop = FALSE]
      tpl_past[[key]] <- utils::tail(rbind(keep, data.frame(v = as_key(shown), t = now)), 5L)
    }
    # (a soft warning: the value is kept)
    msg <- if (!is.null(val) && a %in% .tpl_header_checked) .tpl_header_problem(val, a)
    if (!is.null(msg)) notify(t(msg), "warning")
  }
  tpl_observe <- function(name, prm) {
    for (a in names(prm)) {
      key <- paste(name, a)
      if (!is.null(tpl_obs[[key]])) next
      tpl_obs[[key]] <- TRUE
      local({
        a <- a
        iid <- tpl_iid(name, a)
        shiny::observeEvent(input[[iid]], tpl_edit(name, a, input[[iid]]),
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
  shiny::observeEvent(input$tpl_preview, do_preview())
  # another template: the arguments of the same name kept, the others
  # dropped -- said by name before; the report's own items stay.  The
  # report's set is no argument kept or dropped: it stays the report's,
  # written by the one setter where the new template reads it (its data,
  # `common:`, and its `population` argument where it takes one --
  # .write_report_population(); review M12)
  shiny::observeEvent(input$tpl_switch, {
    id <- current()
    tp <- .tpl_of(rv$p, id %||% "")
    to <- input$tpl_switch
    if (is.null(tp) || !length(to) || !nzchar(to) || identical(to, tp$name)) return()
    to_prm <- .tpl_params(to)
    keep <- tpl_switch_keep(tp, to_prm)
    # (to a KM type: the data stage goes to the report's `data:` steps; an
    # argument that is not the set is dropped)
    moved <- if (.tpl_own_data(to_prm)) setdiff(intersect(names(tp$args), c("data", "param")), keep)
    set <- tpl_switch_set(tp, id)
    drop <- setdiff(tpl_changed(tp), c(keep, moved, "population"))
    shiny::showModal(shiny::modalDialog(
      title = sprintf(t("Change the template to %s"), to),
      shiny::p(t("Arguments kept:"), " ",
               if (length(keep)) shiny::code(paste(keep, collapse = ", ")) else t("(none)")),
      if (length(moved)) shiny::p(t("To the report's data: steps:"), " ",
                                  shiny::code(paste(moved, collapse = ", "))),
      if (!is.na(set)) shiny::p(sprintf(
        t("Analysis set %s: the report's, kept: the new template takes it where it reads the set."),
        set)),
      shiny::p(t("Arguments dropped:"), " ",
               if (length(drop)) shiny::code(paste(drop, collapse = ", ")) else t("(none)")),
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
    setdiff(intersect(carry, names(.tpl_shown(to_prm))), "population")
  }
  tpl_changed <- function(tp) {
    tflspec::.tpl_changed_args(.tpl_write_args(list(name = tp$name), tp$args), rv$p$spec$study)
  }
  # (the report's set, kept over the switch, whatever the two templates say
  # of it: as its file says it, .o_population() -- else, an older file's,
  # the old template's `population` argument; NA none.  The setter writes
  # it for the new template: on a figure's data (no join step, canon 11-15),
  # in a table's `common:`, and as its `population` argument where it takes
  # one)
  tpl_switch_set <- function(tp, id) {
    pid <- .o_population(rv$p$spec$outputs[[id]])
    if (is.na(pid)) pid <- as.character(tp$args$population %||% NA_character_)[1L]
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
      rv$status_ver <- rv$status_ver + 1L
      tpl_ver(tpl_ver() + 1L)
      bump()
    }
    notify(sprintf(t("The report SPEC writes %d arguments of the template. The output stays the same."), n))
  })
  shiny::observeEvent(input$tpl_switch_ok, {
    shiny::removeModal()
    id <- current()
    tp <- .tpl_of(rv$p, id %||% "")
    to <- input$tpl_switch
    if (is.null(tp) || is.null(to)) return()
    if (!.tpl_is_copied(rv$study$path, to)) {
      notify(sprintf(t("The study has no copy of the template %s: copy it into the study first (tfl_copy_templates())."), to), "error")
      return(tpl_ver(tpl_ver() + 1L))
    }
    to_prm <- .tpl_params(to)
    args <- tp$args[tpl_switch_keep(tp, to_prm)]
    # (to a KM type: the old template's data stage -- its dataset, its
    # parameter -- becomes the report's `data:` steps, written with the
    # template in one go; steps of the report's own that say a parameter
    # are kept.  The report's set: the setter's, tpl_write(population =))
    steps <- NULL
    set <- tpl_switch_set(tp, id)
    if (.tpl_own_data(to_prm)) {
      have <- rv$p$spec$outputs[[id]]$data$steps
      f <- .tpl_steps_fields(have)
      if (!length(have) || (f$fields && !nzchar(f$param) && !identical(toupper(f$dataset), tflspec::.subject_data()))) {
        from <- .tpl_params(tp$name)
        ds <- as.character(tp$args$data %||% from$data$default %||% "")[1L]
        par <- as.character(tp$args$param %||% from$param$default %||% "")[1L]
        if (!nzchar(ds) || (!identical(toupper(ds), tflspec::.subject_data()) && !nzchar(par))) {
          tpl_ver(tpl_ver() + 1L)
          return(notify(sprintf(t("%s takes the report's data: fill in param (the PARAMCD) first."), to),
                        "warning"))
        }
        steps <- .tpl_steps_from(ds, NULL, par)
      }
    }
    tpl_write(id, args, name = to, steps = steps, population = if (!is.na(set)) set)
  })
  # the card drawn: "Loading ..." taken away when it is the report opened,
  # and a new template report's preview started after it
  tpl_card_drawn <- function(id) {
    .tpl_trace("argument card drawn")
    if (!identical(tpl_ready$id, id)) return(invisible())
    tpl_ready$id <- NULL
    tpl_ready_send()
    if (identical(tpl_autoprev$want, id)) {
      tpl_autoprev$want <- NULL
      session$onFlushed(function() if (!session$isClosed()) tpl_autoprev_go(id), once = TRUE)
    }
    invisible()
  }
  tpl_card_ui <- function() {
    id <- current()
    shiny::req(id)
    card <- tpl_card_draw(id, "content")
    tpl_card_drawn(id)
    card
  }
  # A template whose data stage is the report's (a KM type): the report's
  # `data:` steps -- the dataset, the parameter, a filter -- and its
  # analysis set (the data's `population:`, whose subjects the program keeps:
  # no join step of it), written by Match the analysis set.  Steps the
  # fields cannot say are kept and shown as they are.
  tpl_data_block <- function(id, steps) {
    f <- .tpl_steps_fields(steps)
    asks <- .tpl_asks_report_pop(.tpl_params(.tpl_of(rv$p, id)$name))
    pop <- tpl_data_pop(id)
    d <- tpl_data()
    ds_all <- sort(unique(c(names(d), toupper(stats::na.omit(rv$p$ard$datasets$dataset)))))
    pcd <- d[[toupper(f$dataset)]]$PARAMCD
    pcd <- if (is.null(pcd)) character() else sort(unique(as.character(stats::na.omit(pcd))))
    head <- shiny::div(class = "fw-semibold small mb-1", t("Data (the report's data: steps)"))
    if (!f$fields) {
      return(shiny::div(
        class = "border rounded p-2 mb-2", head,
        shiny::p(class = "small text-muted mb-1",
                 t("Steps the fields cannot say: kept as they are; change them in the report's YAML.")),
        shiny::tags$pre(class = "small mb-0", yaml::as.yaml(list(data = list(steps = steps))))))
    }
    cell <- function(x) shiny::div(style = "flex: 1 1 140px; min-width: 0", x)
    shiny::div(
      class = "border rounded p-2 mb-2", head,
      shiny::div(
        class = "d-flex flex-wrap gap-2",
        cell(shiny::selectizeInput("tpl_data_ds", t("Dataset (read)"), choices = c("", ds_all),
                                   selected = f$dataset, width = "100%", options = list(create = TRUE))),
        cell(shiny::selectizeInput("tpl_data_param", t("Parameter (param)"),
                                   choices = unique(c("", f$param, pcd)), selected = f$param,
                                   width = "100%", options = list(create = TRUE)))),
      # (the analysis set, then the subset: CDISC ARS's AnalysisSet and
      # DataSubset; a template with no argument of role population has none)
      if (asks) {
        shiny::selectInput("tpl_data_pop", shiny::span(
                             t("Analysis set (population)"),
                             help_tip(c(t("The report's analysis set: one of the study's populations (spec/data.yml populations). The report's subjects are its subjects."),
                                        tpl_flags_text()))),
                           tpl_data_pop_choices(id, f),
                           selected = tpl_data_pop_sel(id, f), width = "100%")
      },
      shiny::textInput("tpl_data_filter", t("Record condition (filter)"), f$filter, width = "100%",
                       placeholder = t("an R condition on the records, e.g. AVAL > 0")),
      shiny::div(class = "small text-muted mb-1",
                 if (is.null(pop) && f$join) {
                   sprintf(t("Analysis set: the report's own join (%s: %s)."), f$join_dataset, f$join_where)
                 } else if (is.null(pop)) t("Analysis set: none (the report has no population).") else
                   sprintf(t("Analysis set: %s (%s: %s), the report's set: the program keeps its subjects."),
                           pop$population_id, pop$dataset, pop$where %||% "")),
      # (a report of the study's set with a join in its steps -- written
      # before the set kept its subjects itself: a copy of it, or, the set
      # changed since, another one -- said; Match takes it out, canon 11-15)
      if (!is.null(pop) && f$join) {
        if (.tpl_join_stale(f, pop)) shiny::div(
          class = "alert alert-warning py-1 small",
          sprintf(t("The steps' join (%s: %s) is not the analysis set's: Match the analysis set takes it out."),
                  f$join_dataset, f$join_where))
        else shiny::div(
          class = "small text-muted mb-1",
          t("The steps also have the analysis set's join, written before the report's set kept its subjects: Match the analysis set takes it out."))
      },
      # (an action, not a save: the data: steps written from these fields,
      # the analysis set the report's -- #754, canon 11-15)
      .btn("tpl_data_apply", t("Match the analysis set"), class = "btn-sm btn-outline-primary",
           title = t("Writes the report's data: steps from these fields, and the analysis set as the report's data: population (no join step: the program keeps the set's subjects).")),
      if (length(steps)) shiny::tags$details(
        class = "mt-1",
        shiny::tags$summary(class = "small", t("The steps written")),
        shiny::tags$pre(class = "small mb-0", yaml::as.yaml(list(data = list(steps = steps))))))
  }
  # the card's analysis-set choice: the report's population, else its own
  # join as it is (".own": a join its file has, on a flag or not), else none
  tpl_data_pop_sel <- function(id, f) {
    pid <- .o_population(rv$p$spec$outputs[[id]])
    if (!is.na(pid)) return(pid)
    if (f$join) ".own" else ""
  }
  tpl_data_pop_choices <- function(id, f) {
    # (the study's populations only, as the Create dialog offers them: a
    # flag that is an analysis set is registered in the study first --
    # tpl_flags_text(); #868, codex review 9.  The report's set kept a
    # choice when the populations sheet has it not, as step 1's)
    ch <- pop_choices(.o_population(rv$p$spec$outputs[[id]]))
    # (the report's own join, when it has no population of the study: its
    # file's, kept as it is -- no flag offered as a set)
    if (f$join && is.null(tpl_data_pop(id))) {
      ch <- c(ch, stats::setNames(".own", sprintf("%s (%s: %s)", t("The report's own join"),
                                                   f$join_dataset, f$join_where)))
    }
    ch
  }
  tpl_data_pop <- function(id) {
    pid <- .o_population(rv$p$spec$outputs[[id]])
    pops <- rv$p$ard$populations
    if (is.na(pid) || is.null(pops) || !nrow(pops)) return(NULL)
    k <- match(as.character(pid)[1L], pops$population_id)
    if (is.na(k)) return(NULL)
    as.list(pops[k, intersect(c("population_id", "dataset", "where"), names(pops)), drop = FALSE])
  }
  shiny::observeEvent(input$tpl_data_ds, {
    # (the parameter's choices: the dataset's PARAMCD values)
    pcd <- tpl_data()[[toupper(input$tpl_data_ds %||% "")]]$PARAMCD
    pcd <- if (is.null(pcd)) character() else sort(unique(as.character(stats::na.omit(pcd))))
    shiny::updateSelectizeInput(session, "tpl_data_param", choices = unique(c("", input$tpl_data_param, pcd)),
                                selected = input$tpl_data_param)
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$tpl_data_apply, {
    id <- current()
    if (is.null(id) || is.null(.tpl_of(rv$p, id))) return()
    if (!nzchar(trimws(input$tpl_data_ds %||% ""))) return(notify(t("Choose the dataset."), "warning"))
    o <- rv$p$spec$outputs[[id]]
    f <- .tpl_steps_fields(o$data$steps)
    # the analysis set chosen: the study's -- the report's set, its data's
    # `population:`, whose subjects the program keeps (canon 11-15): no join
    # step of it, an old one taken out -- or the report's own join as its
    # file has it (".own"), kept as a join, or none
    sel <- input$tpl_data_pop %||% tpl_data_pop_sel(id, f)
    join <- NULL
    if (identical(sel, ".own")) {
      join <- list(dataset = f$join_dataset, where = f$join_where)
    }
    steps <- .tpl_steps_from(input$tpl_data_ds, join, input$tpl_data_param %||% "",
                             input$tpl_data_filter %||% "")
    if (is.null(steps)) o$data$steps <- NULL else o$data$steps <- steps
    # (the set written after the steps: on the data map they make --
    # .write_report_population())
    if (.tpl_asks_report_pop(.tpl_params(.tpl_of(rv$p, id)$name))) {
      o <- .o_set_population(o, if (is.null(join) && nzchar(sel)) sel else NA_character_,
                              rv$p$spec$study)
    }
    if (!length(o$data)) o$data <- NULL
    p2 <- guarded(.write_report_population(rv$p, id, output = o))
    if (is.null(p2)) return()
    rv$p <- p2
    rv$bver <- rv$bver + 1L
    rv$status_ver <- rv$status_ver + 1L
    tpl_ver(tpl_ver() + 1L)
    bump()
  })
  # the data step's analysis set of a template that hides it (demog): the
  # report's population, set as the report list sets it
  shiny::observeEvent(input$tpl_report_pop, {
    id <- current()
    tp <- .tpl_of(rv$p, id %||% "")
    if (is.null(tp) || !.tpl_pop_of_report(.tpl_params(tp$name))) return()
    o <- rv$p$spec$outputs[[id]]
    sel <- input$tpl_report_pop %||% ""
    now <- .o_population(o)
    if (identical(sel, if (is.na(now)) "" else now)) return()
    p2 <- guarded(.write_report_population(rv$p, id, if (nzchar(sel)) sel else NA_character_,
                                           output = o))
    if (is.null(p2)) return()
    rv$p <- p2
    rv$bver <- rv$bver + 1L
    rv$status_ver <- rv$status_ver + 1L
    tpl_ver(tpl_ver() + 1L)
    bump()
  }, ignoreInit = TRUE)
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
    rows <- .dcard_rows(.dcard_tpl(o, p$spec$study, .tpl_data_def_rows(tp$name)), own)
    if (!length(rows) && !length(attr(rows, "kept"))) return(NULL)
    list(tp = tp, own = own, rows = rows)
  }
  tpl_dc_ui <- function(id, args, prm) {
    st <- tpl_dc_state(id)
    defs <- .dcard_defs()
    if (is.null(st) || is.null(defs)) return(NULL)
    d <- tpl_data()
    ds <- sort(unique(c(names(d), toupper(stats::na.omit(rv$p$ard$datasets$dataset)))))
    pops <- as.character(.study_set_rows(rv$p)$population_id)
    tpl_dc_observe(vapply(st$rows, function(r) r$cid, ""), defs$name)
    tpl_dc_observe_add(.dcard_kinds(defs))
    .dcard_ui(st$rows, defs, function(i) {
      .dcard_sources(st$rows, i, ds, pops, cols = function(x) names(d[[toupper(x)]]),
                     fill = function(x) .tpl_fill_one(x, args, prm))
    }, lang, st$tp$name,
    # (the arguments the template's cards draw: a row's field that is one
    # of them is said so, not drawn twice)
    drawn = names(.tpl_shown(prm)),
    kind_of = function(i) {
      .dcard_kind(st$rows, i, defs, fresh = tpl_dc_fresh[[paste0(id, "\r", st$rows[[i]]$id)]])
    })
  }
  # (the report's data: written; `redraw` FALSE: the cards stay as they
  # are, a field typed in keeps its focus)
  tpl_dc_write <- function(id, data, redraw = TRUE) {
    p2 <- guarded(.write_report_population(rv$p, id, output = .dcard_put(rv$p$spec$outputs[[id]], data)))
    if (is.null(p2)) return(invisible(FALSE))
    rv$p <- p2
    rv$bver <- rv$bver + 1L
    rv$status_ver <- rv$status_ver + 1L
    if (redraw) tpl_ver(tpl_ver() + 1L) else {
      tpl_held <<- TRUE
      session$onFlushed(function() tpl_held <<- FALSE, once = TRUE)
    }
    bump()
    invisible(TRUE)
  }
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
    if (is.null(r$tpl) && identical(key, "id")) {
      v <- if (is.character(v)) trimws(v)
      if (identical(v, r$id)) return()
      if (!.dcard_id_ok(v, setdiff(vapply(st$rows, function(x) x$id, ""), r$id))) {
        notify(t("A data row's id is one name that no other row has."), "warning")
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
  tpl_card_draw <- function(id, part = c("content", "data", "ard", "page", "head")) {
    part <- match.arg(part)
    tpl_ver()
    rv$ver
    if (tpl_held) return(shiny::HTML("<!--rp-keep-->"))
    p <- shiny::isolate(rv$p)
    tp <- .tpl_of(p, id)
    if (is.null(tp)) return(NULL)
    prm_all <- .tpl_params(tp$name)
    own_data <- .tpl_own_data(prm_all)
    prm <- .tpl_shown(prm_all)
    tpl_observe(tp$name, prm)
    args <- tp$args
    steps <- p$spec$outputs[[id]]$data$steps
    dataset <- if (own_data) .tpl_steps_fields(steps)$dataset else args$data %||% prm$data$default
    # (the template's data rows and the report's own: their ids the report's
    # data, their datasets the columns a vars(<id>) offers)
    drows <- .tpl_data_rows(tp$name, args, prm_all, own = .dcard_own(p$spec$outputs[[id]]))
    sec_of <- vapply(names(prm), function(a) .tpl_arg_section(tp$name, a), "")
    miss <- .tpl_missing(tp$name, args, p$spec$study)
    # (the required arguments empty, said in the step they are drawn in)
    miss_all <- miss
    miss <- miss[vapply(miss, function(a) .tpl_arg_section(tp$name, a), "") %in% part]
    # (a template whose analysis set is the report's population: chosen in
    # the data step, written as the report's `population:`)
    pop_of_report <- part %in% c("data", "head") && .tpl_pop_of_report(prm_all)
    if (pop_of_report) {
      pid <- .o_population(p$spec$outputs[[id]])
      if (is.na(pid)) pid <- ""
      if (!nzchar(pid)) {
        miss <- c("population", miss)
        miss_all <- c("population", miss_all)
      }
      pop_of_report <- part == "data"
    }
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
        return(tag)
      }
      own_word <- t(if (identical(kind, "table")) "This table" else "This report")
      # (tflspec cannot say: the text it was)
      if (identical(og$from, "own")) {
        return(.tpl_from_badge(own_word, "own", if (!is.null(over)) paste(own_word, "\u2014", over)))
      }
      if (identical(og$from, "study")) {
        std <- if (!is.na(og$source)) sprintf(t("Study standard (%s)"), og$source) else t("Study standard")
        return(.tpl_from_badge(t("Study standard"), "study", paste0(std, ": ", .tpl_show(sv))))
      }
      .tpl_from_badge(t("Default"), "default", t("The function's default"))
    }
    # (a key argument's marker, small, beside its label)
    key_tag <- function(x) .tpl_key_tag(x, t)
    row <- function(a, upper) {
      x <- prm[[a]]
      og <- .tpl_arg_origin(study, x, args, filled)
      sv <- if (identical(og$from, "study")) og$study
      nk <- .tpl_none_key(a, args, rows, chg)
      # (a field as a card's: the one rule of .builder_cards_css, #1234)
      w <- tpl_widget(tpl_iid(tp$name, a), x, args[[a]] %||% sv, dataset, params = prm,
                      args = args, rows = drows, name = tp$name,
                      none = !is.null(nk),
                      # (its marks on the right of the label's line, as a field's switches)
                      label = shiny::span(class = "rp-tpl-arg-head", tpl_label(x, nk),
                                          shiny::span(class = "rp-tpl-arg-marks", key_tag(x), from_of(a))))
      back <- if (upper && !isTRUE(x$required) && a %in% chg) shiny::tags$button(
        type = "button", class = "btn btn-sm btn-outline-secondary rp-tpl-revert",
        title = t("Back to the default (the line is taken out of args)"),
        onclick = sprintf("event.preventDefault(); Shiny.setInputValue('tpl_revert', '%s', {priority: 'event'})", a),
        t("Revert"))
      shiny::div(class = "rp-tpl-arg-row",
                 shiny::div(style = "min-width: 0", .tpl_arg_marks_line(w, back)))
    }
    # a section's arguments: those required, given or key, then the others folded
    block <- function(secs, head = NULL) {
      nm <- names(prm)[sec_of %in% secs]
      if (!length(nm)) return(NULL)
      g <- .tpl_card_groups(prm[nm], args, chg)
      up <- g$up
      low <- g$low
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
    dcard <- if (part == "data" && !own_data) shiny::isolate(tpl_dc_ui(id, args, prm_all))
    missing_alert <- if (length(miss)) shiny::div(
      class = "alert alert-danger py-1 small",
      sprintf(t("Required arguments are empty: %s. The preview waits for them."),
              paste(miss, collapse = ", ")))
    if (part != "head") {
      none <- !any(sec_of %in% part) && !(part == "data" && own_data) && is.null(dcard)
      # (a template with no page arguments: no card, the step is the page's)
      if (none && part == "page") return(NULL)
      # (a step the template puts nothing in: no card, the step starts
      # empty and the report's function cards define it -- unless a
      # template item of the step was left out by its `when:`: the card
      # stays, to say which and why, plan 18.2)
      if (none && .tpl_step_card_gone(.tpl_step_has_items(p$spec$outputs[[id]], study, part),
                                      .tpl_conditions(p, id, part))) {
        return(NULL)
      }
      return(bslib::card(
        class = "mb-2 border-primary",
        bslib::card_header(shiny::strong(sprintf(t("Template arguments: %s"), .tpl_step_word[[part]]))),
        # (its argument rows as far apart as a card's fields: .5rem)
        bslib::card_body(
          gap = ".5rem",
          missing_alert,
          if (part == "data" && own_data) tpl_data_block(id, steps),
          # (the analysis set is the template's argument of role population,
          # drawn by its definition among the step's arguments; no line of
          # its own above them)
          if (pop_of_report) shiny::selectInput("tpl_report_pop", tpl_label(.tpl_role_param(prm_all)),
                                                pop_choices(pid),
                                                selected = pid, width = "100%"),
          dcard,
          block(part),
          # (the template's items placed only when a param says so, and why
          # one is left out: plan 18.2)
          .tpl_conditions_ui(.tpl_conditions(p, id, part), t, tp$name, part, lang),
          if (none) shiny::p(class = "small text-muted mb-0", t("This template has no arguments in this step.")))))
    }
    # (the head: the required arguments empty in any step, with the step's name)
    head_missing <- if (length(miss_all)) shiny::div(
      class = "alert alert-danger py-1 small mb-0 w-100",
      sprintf(t("Required arguments are empty: %s. The preview waits for them."),
              paste(vapply(miss_all, function(a) {
                sec <- if (identical(a, .tpl_role_arg(prm_all)) && .tpl_pop_of_report(prm_all)) "data" else
                  .tpl_arg_section(tp$name, a)
                sprintf("%s (%s)", a, t(.step_labels[[sec]]))
              }, ""), collapse = ", ")))
    others <- .tpl_list(kind, rv$study$path)$name
    # (a template outside the study's series -- an old study's, which this
    # tflspec still reads -- shown as the one chosen, greyed: not offered)
    outside <- if (!tp$name %in% others) tp$name
    others <- c(outside, others)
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
        with_tip(shiny::strong(t("Template")),
                 sprintf(t("Saved in spec/outputs/%s.yml as template: name and its args only."), id)),
        shiny::code(.tpl_call_name(tp$name)),
        # (another template: chosen here, confirmed in a dialog)
        shiny::tags$select(
          class = "form-select form-select-sm ms-auto", style = "width: auto",
          title = t("Change the template"),
          onchange = "Shiny.setInputValue('tpl_switch', this.value, {priority: 'event'})",
          lapply(others, function(n) shiny::tags$option(
            value = n, selected = if (identical(n, tp$name)) NA,
            disabled = if (identical(n, outside)) NA,
            # (several templates: "a + b", 2-4-7-4)
            if (grepl("+", n, fixed = TRUE)) .tpl_name_shown(n) else n))),
        # (one way: the template's items written into the report as code;
        # a plain button, not an input)
        shiny::tags$button(
          type = "button", class = "btn btn-sm btn-outline-primary",
          onclick = "Shiny.setInputValue('tpl_to_code', Math.random(), {priority: 'event'})",
          paste0(t("Convert to code"), " (tfl_template_to_spec)")),
        # (the whole SPEC, as written and expanded, read only: in any step, #1290)
        shiny::tags$button(
          type = "button", class = "btn btn-sm btn-outline-secondary",
          title = t("The report's SPEC as written, and expanded with its template (read only)"),
          onclick = "Shiny.setInputValue('tpl_spec_show', Math.random(), {priority: 'event'})",
          "SPEC"),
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
              if (identical(f, "full")) t("Write every argument in the report SPEC (params: full)") else
                t("Write only the arguments that differ from the defaults (params: minimal)")))),
            # (for later: greyed)
            shiny::tags$li(shiny::tags$a(class = "dropdown-item disabled", href = "#",
                                         t("Save as a template ..."))))),
        if (nzchar(.tpl_desc_of(tp$name))) shiny::div(class = "small text-muted w-100",
                                                      t(.tpl_desc_of(tp$name))),
        head_missing, head_extra)))
  }
  # a template figure: drawn here from the template's items
  # (tflspec::tfl_content_run(), the figure as its program makes it), the
  # PNG in the Report result tab
  tpl_fig <- shiny::reactiveVal(NULL)
  # what the figure's own ARD of the preview was made from (a table's is kept
  # by its Update preview; ard_preview_state())
  tpl_fig_ard <- shiny::reactiveVal(NULL)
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
        shiny::setProgress(0.1, detail = sprintf(t("making its ARD (%d analyses, in its own R process)"),
                                                  NROW(ard_rows(p, "analyses", src$id))))
        a <- run_ard(current_study(), src$id)
        if (is.null(a$ard)) stop(paste(t("The preview's ARD could not be made:"), a$error), call. = FALSE)
        d$ard <- a$ard
        if (identical(src$kind, "own")) {
          # (the ARD result tab shows it; what it was made from says when it is outdated)
          ard_res(list(ard = a$ard, objects = a$objects, scope = id, seconds = a$seconds))
          tpl_fig_ard(list(id = id, print = .ard_print(current_study(), id)))
          rv$ard_ver <- rv$ard_ver + 1L
        }
      }
      # (the study: the figure draws its report's set's subjects only, as
      # its program does -- canon 11-15; a set tflspec cannot make them
      # for stops with its message, said below as any error of the preview)
      g <- tflspec::tfl_content_run(r, d, study = .content_study(r, p$spec$study))
      f <- tempfile("tplfig", fileext = ".png")
      save <- getExportedValue("ggplot2", "ggsave")
      save(f, g, width = 7.3, height = 4.2, dpi = 110)
      list(id = id, png = f)
    }, error = function(e) list(id = id, error = conditionMessage(e))))
    res$key <- tpl_def_key(id)
    tpl_fig(res)
  }
  # what a preview was made from: the report's definition; the pane says
  # when it has changed since
  tpl_def_key <- function(id) tryCatch(.code_spec(rv$p)$outputs[[id]], error = function(e) NULL)
  # (Update preview refreshes what the tabs show: the tab shown stays --
  # only the user's click, or a step opened, changes it, #1234)
  # Update preview above the tabs (a figure's, a listing's; a table's is the ARD card's)
  # (and a template report's analysis step: the object shown, #1290)
  tpl_bar <- function(btn) shiny::tagList(
    shiny::div(class = "d-flex align-items-center gap-1 mb-1 rp-pv-bar", btn),
    shiny::div(class = "rp-step-ard-only", shiny::uiOutput("tpl_obj_ui")))
  output$tpl_fig_bar <- shiny::renderUI({
    id <- current()
    shiny::req(id, identical(report_kind(), "figure"), !is.null(.tpl_of(shiny::isolate(rv$p), id)))
    tpl_bar(shiny::tagList(
      .btn("tpl_fig_preview", t("Update preview"), class = "btn-sm btn-outline-primary py-0"),
      help_tip(t(.preview_tip))))
  })
  output$tpl_lf_bar <- shiny::renderUI({
    id <- current()
    shiny::req(id, identical(report_kind(), "listing"))
    tpl_bar(.btn("lf_preview_tpl", t("Update preview"), class = "btn-sm btn-outline-primary py-0"))
  })
  shiny::observeEvent(input$lf_preview_tpl, {
    id <- current()
    if (!identical(lf_type(), "listing")) return()
    lf_show_preview(id)
  })
  shiny::observeEvent(input$tpl_fig_preview, tpl_fig_draw())
  output$tpl_fig_out <- shiny::renderUI({
    if (!identical(report_kind(), "figure")) return(NULL)
    id <- current()
    if (is.null(id) || is.null(.tpl_of(shiny::isolate(rv$p), id))) return(NULL)
    r <- tpl_fig()
    old <- !is.null(r$key) && !identical(r$key, tpl_def_key(id))
    body <- if (is.null(r) || !identical(r$id, id)) {
      shiny::p(class = "small text-muted", t("Update preview draws the figure."))
    } else if (!is.null(r$error)) {
      shiny::div(class = "alert alert-danger py-2 small",
                 shiny::strong(t("The figure could not be drawn: ")), r$error)
    } else {
      bytes <- readBin(r$png, "raw", file.size(r$png))
      shiny::tagList(
        if (old) shiny::p(class = "small text-warning mb-1", t("Changed: preview again")),
        shiny::tags$img(src = paste0("data:image/png;base64,", jsonlite::base64_enc(bytes)),
                        style = "max-width: min(100%, 760px); border: 1px solid #dee2e6"))
    }
    # (not a card: it sits in the Report result tab; the expanded code is in
    # Report code)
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
    session$sendCustomMessage("rp-ard-tabs", list(on = on, tip = t("This report uses no ARD.")))
  })
  # ARD code: the code that makes the ARD, as Report code shows its program
  tpl_ard_program <- shiny::reactive({
    id <- tpl_now()
    shiny::req(id)
    a <- .with_figures(structure(rv$p$ard, class = "tfl_ard_spec"), rv$p)
    code <- if (any(a$analyses$output_id %in% id)) tryCatch(
      ard_program_code(a, id, dir = rv$study$path, codelists = .study_codelists(rv$p)),
      error = function(e) paste(t("The code cannot be written yet:"), conditionMessage(e)))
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
      !identical(k$print, tryCatch(.ard_print(current_study(), id), error = function(e) NULL))
  }
  # The Data tab (#1234): the code that makes the report's data rows, where
  # its programs have it (the report's, its ARD's: .data_rows_code()), and
  # the datasets it makes -- made again after an edit (not during it: 0.8 s
  # after the last), only while the tab is shown, or on Make them again.  A
  # program with no section that makes them: its data part, as written.
  tpl_data_kept <- new.env(parent = emptyenv())
  tpl_data_code <- shiny::reactive({
    id <- tpl_now()
    shiny::req(id)
    tryCatch({
      sp <- .code_spec(rv$p)
      o <- sp$outputs[[id]]
      # (the rows as tflspec resolves them -- the template's and the report's own)
      ro <- .tpl_resolve_kept(o, sp$study, tpl_data_kept)
      rows <- Filter(.dcard_is_row, c(.dcard_own(ro), .dcard_own(o)))
      ids <- vapply(rows, function(r) .dcard_id(r) %||% NA_character_, "")
      prog <- .with_study_code(.report_program(rv$p, id, todo = FALSE))
      ard <- if (.report_uses_ard(rv$p, id)) {
        a <- .with_figures(structure(rv$p$ard, class = "tfl_ard_spec"), rv$p)
        if (any(a$analyses$output_id %in% id)) {
          tryCatch(ard_program_code(a, id, dir = rv$study$path, codelists = .study_codelists(rv$p)),
                   error = function(e) NULL)
        }
      }
      files <- c(report_info(rv$p, id)$program,
                 file.path(study_layout()[["programs_ard"]], .ard_prog_name(id)))
      dc <- .data_rows_code(list(prog, ard), ids)
      if (is.null(dc)) {
        l <- .with_study_code(.report_program(rv$p, id, part = "data", todo = FALSE))
        dc <- list(lines = l, run = l, program = 1L, setup = TRUE)
      }
      dc$file <- files[[dc$program]]
      dc$targets <- .code_targets(dc$lines)
      dc
    }, error = function(e) list(error = conditionMessage(e)))
  })
  tpl_data_res <- shiny::reactiveVal(NULL)
  tpl_data_want <- shiny::debounce(shiny::reactive({
    id <- tpl_now()
    tabs <- switch(report_kind(), table = "table_right", listing = "lf_right", figure = "fig_right", NULL)
    shiny::req(id, tabs, identical(input[[tabs]], "data"), !identical(input$step, "page"))
    again <- sum(unlist(lapply(c("", "_lf", "_fig"), function(x) input[[paste0("tpl_data_again", x)]])),
                 rv$ard_ver %||% 0)
    list(id = id, code = tpl_data_code(), again = again)
  }), 800)
  shiny::observeEvent(tpl_data_want(), {
    w <- tpl_data_want()
    old <- tpl_data_res()
    if (!is.null(old) && identical(old[c("id", "code", "again")], w)) return()
    dc <- w$code
    r <- if (!is.null(dc$error)) list(objects = list(), error = dc$error) else
      tryCatch({
        # (a data part alone: after the study's setup, as its program runs it)
        run <- if (isTRUE(dc$setup)) c(.source_study_setup_line("globalenv()"), dc$run) else dc$run
        at <- if (isTRUE(dc$setup)) 2L else dc$start %||% 1L
        # (the study's datasets as the previews read them, those the code names)
        d <- tpl_data()
        names(d) <- make.names(tolower(names(d)))
        d <- d[vapply(names(d), function(n) .code_names(dc$lines, n), NA)]
        # (the setup files as a save would write them now: the saved ones
        # may be older than the study's data and figures)
        setup <- tryCatch(.with_study_code({
          i <- .study_setup_inputs(rv$p)
          out <- list()
          out[[.study_setup_path()]] <- study_setup_code(rv$study$meta, study = i$study, ard = i$ard,
                                                         setup = i$setup)
          out[[.study_helpers_path()]] <- study_helpers_code()
          out[[file.path(study_layout()[["programs_tfl"]], .fig_setup_file)]] <- .fig_setup_code(rv$p)
          out
        }), error = function(e) list())
        .report_data_glance(current_study(), w$id, run, dc$targets, data = d, at = at, setup = setup)
      }, error = function(e) list(objects = list(), error = conditionMessage(e)))
    tpl_data_res(c(w, r))
  })
  # The analysis step's object (#1290): one of those the analysis program
  # made at the last Update preview -- the ARD or any other -- chosen above
  # the tabs; a pick shows another one kept, nothing is run (8-7-7)
  tpl_objs <- shiny::reactive({
    id <- tpl_now()
    shiny::req(id)
    rv$ard_ver
    r <- ard_res()
    if (!is.null(r) && identical(r$scope, id) && !is.null(r$objects)) r$objects else
      .ard_objects_kept(current_study(), id)
  })
  # (one the report shown has not -- another report's: its ARD)
  tpl_obj <- shiny::reactive({
    o <- input$tpl_obj
    if (is.null(o) || !o %in% names(tpl_objs())) "ard" else o
  })
  output$tpl_obj_ui <- shiny::renderUI({
    id <- tpl_now()
    shiny::req(id, .report_uses_ard(rv$p, id))
    nm <- unique(c("ard", names(tpl_objs())))
    keep <- shiny::isolate(input$tpl_obj)
    shiny::div(
      class = "d-flex align-items-center gap-2 mb-2 small rp-tpl-obj",
      shiny::tags$label(`for` = "tpl_obj", class = "m-0 text-nowrap",
                        with_tip(t("Object"), t("What the analysis program makes, as the last Update preview made it: the ARD, its datasets, each analysis's own ARD. Choosing one shows its code and result; nothing is run again."))),
      shiny::selectInput("tpl_obj", NULL, choices = nm, width = "16rem", selectize = FALSE,
                         selected = if (!is.null(keep) && keep %in% nm) keep else "ard"),
      if (length(nm) == 1L) shiny::span(
        class = "text-muted",
        # (its rows taken from the study's ARD: no program ran -- fetch_ard())
        if (identical(tryCatch(ard_info(current_study(), id)$made, error = function(e) NULL), "study")) {
          t("Its ARD is the study's (an official run's): the analysis program did not run here, so only the ARD is listed.")
        } else t("Update preview lists the other objects the program makes.")))
  })
  # The report's SPEC, from the template's frame in any step (#1290,
  # 4-1-2-4): its file as written and expanded with its template, read
  # only, each with a copy button -- the edits are the cards'
  shiny::observeEvent(input$tpl_spec_show, {
    id <- tpl_now()
    shiny::req(id)
    sp <- tryCatch(.code_spec(rv$p), error = function(e) NULL)
    o <- sp$outputs[[id]]
    shiny::req(!is.null(o))
    expanded <- tryCatch(tflspec::tfl_template_to_spec(o, sp$study), error = function(e) NULL)
    shiny::showModal(shiny::modalDialog(
      title = sprintf(t("SPEC of %s (read only)"), id),
      .tpl_spec_view(sp$where[[id]] %||% paste0(id, ".yml"), .yaml_of_output(o),
                     if (!is.null(expanded)) .yaml_of_output(expanded), t),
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
      r <- tpl_data_res()
      .tpl_data_sets_ui(if (!is.null(r) && identical(r$id, id)) r, t)
    })
    output[[paste0("tpl_ard_pane", sfx)]] <- shiny::renderUI({
      id <- tpl_now()
      shiny::req(id)
      rv$ard_ver
      out <- "output/ard/ard.rds"
      run <- shiny::p(class = "small text-muted mb-1",
                      sprintf(t("A run saves it in the study's ARD (%s)."), out))
      # no ARD made yet: Update preview makes it
      if (.report_uses_ard(rv$p, id) && is.null(tpl_ard_of(id))) {
        return(shiny::tagList(
          shiny::p(class = "small text-muted mb-1", t("Update preview to see the ARD this report's analyses make.")), run))
      }
      old <- if (tpl_ard_outdated(id)) {
        shiny::p(class = "small text-warning mb-1", t("ARD outdated: Update preview"))
      }
      ob <- tpl_obj()
      if (!identical(ob, "ard")) {
        return(shiny::tagList(old, .tpl_obj_ui(ob, tpl_objs()[[ob]], paste0("tpl_obj_table", sfx), t)))
      }
      shiny::tagList(
        old,
        run,
        shiny::div(class = "rp-resize", DT::DTOutput(paste0("tpl_ard_table", sfx), height = "auto", fill = FALSE)))
    })
    output[[paste0("tpl_obj_table", sfx)]] <- DT::renderDT({
      x <- tpl_objs()[[tpl_obj()]]
      shiny::req(identical(x$kind, "data"))
      DT::datatable(.glance_df_view(x$head), rownames = FALSE, selection = "none",
                    class = "compact stripe nowrap", fillContainer = FALSE,
                    options = list(pageLength = .glance_rows, scrollX = TRUE, scrollY = "55vh",
                                   scrollCollapse = TRUE, dom = "t"))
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
    output[[paste0("tpl_ard_code", sfx)]] <- shiny::renderText({
      code <- tpl_ard_program()
      ob <- tpl_obj()
      if (identical(ob, "ard")) return(code)
      l <- .object_code(code, ob)
      if (!length(l)) return(paste("#", sprintf(t("The program has no line that makes %s."), ob)))
      paste(l, collapse = "\n")
    })
    output[[paste0("tpl_ard_code_head", sfx)]] <- shiny::renderUI({
      id <- tpl_now()
      shiny::req(id)
      f <- shiny::code(file.path(study_layout()[["programs_ard"]], .ard_prog_name(id)))
      ob <- tpl_obj()
      shiny::p(class = "small text-muted mb-1",
               if (identical(ob, "ard")) f else
                 shiny::tagList(f, " ", sprintf(t("The lines that make %s."), ob)))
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
      }, error = function(e) conditionMessage(e))
      shiny::tags$details(
        class = "mt-2",
        shiny::tags$summary(class = "small", t("The content's code expanded")),
        shiny::div(class = "rp-code", shiny::tags$pre(class = "small rp-flow", code)))
    })
  })
  .srv_keep(environment())
}
