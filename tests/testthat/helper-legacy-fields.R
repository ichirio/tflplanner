# The card's field as it was drawn before the one field dispatcher
# (R/field_ui.R): a verbatim copy of arg_field() at tflplanner origin/next
# c3468894 (R/builder_cards_fields.R lines 112-261), renamed
# .legacy_arg_field().  test-field-dispatch-card.R draws every field with
# both and expects the same HTML.  It calls the .field_* helpers as they
# are (unchanged by the dispatcher).  Deleted in step 3 of the plan (s1-tools
# one-dispatcher-plan-2026-11-25.md), when the look is meant to change.
# Do not edit the copy: it is the reference.
.legacy_arg_field <- function(id, arg, type = NULL, label = NULL, value = NULL, default = NULL,
                      choices = NULL, from = "own", help = NULL, required = FALSE,
                      lang = "en", fn = NULL, aes = NULL, nav = NULL, help_link = NULL,
                      own = NULL, def = NULL, ctx = NULL, fixed_rows = NULL, nested = FALSE,
                      r_ok = NULL) {
  t <- function(x) tr(x, lang)
  kind <- .arg_kind(type)
  fid <- paste0(id, "__", arg)
  # (a def's input form: the field it says; .def_kind() the kind it draws)
  form <- .def_input(def)
  tbl <- NULL
  if (!is.null(form)) {
    if (is.null(choices) && length(def$choices)) {
      choices <- .choice_values(def$choices, ctx, lang, values = def$values)
    }
    # (a logical among other types: its values -- TRUE, FALSE and the
    # others the definition gives -- offered, a value of one's own typed
    # where the definition is free)
    if (is.null(choices) && .logical_pick(def, type)) choices <- .def_entries(def, type)
    kind0 <- kind
    kind <- .def_kind(form, kind, type, def)
    # (a table: the table field of a map<K,V> or a rows<map<..>>, else the
    # field its type has)
    tbl <- if (identical(form, "table")) {
      .tbl_spec(type, def, ctx, value = if (!inherits(value, "tfl_r")) value, lang = lang,
                choices = choices)
    }
    if (!is.null(tbl)) kind <- "table"
    # (a value the table cannot show as it is -- a cell deeper than its
    # lines, normalize_ard(stack = )'s cross layer -- is shown as its R,
    # so that nothing of it is lost)
    if (!is.null(tbl) && !.tbl_holds(tbl, value)) value <- tflspec::tfl_r(.arg_to_r(value))
    # (a pick of text with nothing to choose from: the text field)
    if (identical(kind, "pick_one") && identical(kind0, "string") && !length(choices) &&
          !isTRUE(def$free)) {
      kind <- kind0
    }
  }
  # (a list whose entries are not each one plain value -- plan_titles(pages
  # = ), a page a list of lines -- cannot be a select of entries: shown as
  # its R, so that nothing of it is lost)
  if (kind %in% c("list", "pick_many") && is.list(value) && !inherits(value, c("tfl_r", "tfl_unset")) &&
        !all(vapply(value, function(x) is.atomic(x) && length(x) == 1L, NA))) {
    value <- tflspec::tfl_r(.arg_to_r(value))
  }
  # (a value that is not one plain value in a field of one -- a call,
  # plan_style(border = rtf_border(...)), in its text field -- is shown as
  # its R, so that nothing of it is lost)
  one_kinds <- c("string", "column", "stat", "template", "number", "integer", "enum", "pick_one",
                 "pick_enum", "object", "colour", "shape")
  if (kind %in% one_kinds && !is.null(value) && !inherits(value, c("tfl_r", "tfl_unset")) &&
        !(is.atomic(value) && length(value) == 1L)) {
    value <- tflspec::tfl_r(.arg_to_r(value))
  }
  # (an argument that is R only -- no other form -- shows its R in its own
  # field, as the others' R: no switch to press, its R mark fixed)
  r_only <- kind %in% c("r", "condition")
  is_r <- inherits(value, "tfl_r") && !r_only
  # (the R switch: the definition's type -- not the one the field is drawn
  # by -- takes R, or the value is R)
  r_ok <- !r_only && (is_r || (r_ok %||% .type_takes_r(def$def_type %||% type)))
  r_text <- if (is_r) as.character(unclass(value)) else ""
  if (is_r) value <- NULL
  # (`!unset`: the field says "(none)", and the control is hidden behind it)
  none <- .is_unset(value)
  if (none) value <- NULL
  # (a string in an argument that takes only R is that R's text; one only
  # drawn as R -- the definition's type is another, .spec_drawn_as()
  # -- is a value, shown as R source: "AEBODSYS", quotes kept)
  only_r <- .type_only_r(if ("def_type" %in% names(def)) def$def_type else type)
  if (only_r && !is.null(value)) value <- .only_r_value(value)
  control <- switch(
    kind,
    column = .field_select(fid, choices, value, multiple = FALSE, lang = lang, placeholder = default),
    # (a list typed -- a def's text form, normalize_ard(drop_contexts = ):
    # the choices offered, another value typed)
    list = .field_select(fid, choices, value, multiple = TRUE, lang = lang, placeholder = default,
                         create = identical(form, "text")),
    enum = .field_enum(fid, .type_enum(type), value, default, lang, labels = .enum_labels[[arg]]),
    number = .field_number(fid, value, default, step = "any"),
    integer = .field_number(fid, value, default, step = "1", min = "0"),
    logical = .field_check(fid, value, default),
    string = .field_text(fid, value, default, choices),
    template = .field_text(fid, value, default, choices, mono = TRUE),
    stat = .field_select(fid, choices, value, multiple = FALSE, lang = lang, placeholder = default),
    object = .field_select(fid, choices, value, multiple = FALSE, lang = lang, placeholder = default),
    plot = .field_select(fid, choices, value, multiple = TRUE, lang = lang, placeholder = default),
    colour = .field_colour(fid, choices, value, default, lang),
    shape = .field_shape(fid, choices, value, default, lang),
    call = .field_call(fid, .type_call_fn(type), value, default, lang),
    map = .field_map(fid, aes %||% .aes_default, value, choices, lang),
    # (a def's forms)
    pick_enum = .field_enum(fid, .def_entries(def, type), value, default, lang,
                            labels = .enum_labels[[arg]]),
    pick_one = .field_select(fid, choices, value, multiple = FALSE, lang = lang,
                             placeholder = default, create = isTRUE(def$free)),
    pick_many = .field_select(fid, choices, value, multiple = TRUE, lang = lang,
                              placeholder = default, create = isTRUE(def$free)),
    condition = .field_condition(fid, value, default, choices),
    table = .field_table(fid, tbl, value, fixed_rows, lang),
    .field_r(fid, value, default))
  r_input <- shiny::tags$input(type = "text", id = paste0(fid, "__r"), class = "form-control form-control-sm rp-mono rp-r-input",
                               value = r_text, placeholder = "R", spellcheck = "false")
  r_switch <- if (r_only) shiny::tags$span(class = "rp-r-toggle rp-r-fixed", title = t("As R"), "R") else
    if (r_ok) shiny::tags$label(
    class = "rp-r-toggle", title = t("As R"),
    shiny::tags$input(type = "checkbox", id = paste0(fid, "__isr"), class = "rp-isr",
                      checked = if (is_r) NA else NULL),
    shiny::tags$span("R"))
  # (the "(none)" toggle, as the R switch: not on a required argument, nor
  # on a field inside a call's small form -- `nested` -- nor where the
  # definition's `unset` is "stop" (tflspec: the argument needs a value;
  # "omit" and "step_off" offer it))
  none_ok <- !required && !nested && !identical(.def_unset(def), "stop")
  none <- none && none_ok
  none_switch <- if (none_ok) shiny::tags$label(
    class = "rp-none-toggle", title = t("None here (!unset)"),
    shiny::tags$input(type = "checkbox", id = paste0(fid, "__none"), class = "rp-isnone",
                      `data-init` = if (none) "1", checked = if (none) NA else NULL),
    shiny::tags$span(t(.none_word)))
  # (a def's form keeps its type's class: a pick of several is a list's)
  # (an R field's kind class is rp-field-rexpr: rp-field-r is the state "R
  # switch on", which hides the field's own input -- an R-only field's
  # input is its R box, so it would be hidden with nothing in its place)
  cls_kind <- switch(kind, pick_many = "list", pick_one = "column", pick_enum = "enum",
                     r = "rexpr", condition = "rexpr rp-field-condition", kind)
  cls <- c("rp-field", paste0("rp-field-", cls_kind), if (required) "rp-field-required",
           if (is_r) "rp-field-r", if (none) "rp-field-none",
           if (none || nzchar(r_text) || .has_value(value)) "rp-has-value")
  shiny::div(
    class = paste(cls, collapse = " "), `data-arg` = arg, `data-field` = fid,
    # (the "(none)" and R switches on the label's line, right: the input
    # keeps the field's whole width)
    shiny::div(class = "rp-field-head",
               shiny::tags$label(class = "rp-field-label", `for` = fid,
                                 builder_label(label, arg, "arg", lang),
                                 if (required) shiny::tags$span(class = "rp-req", title = t("Required"), "*"),
                                 from_badge(from, lang, own = own),
                                 help_tip(help), help_link),
               if (!is.null(none_switch) || !is.null(r_switch)) {
                 shiny::span(class = "rp-field-switches", none_switch, r_switch)
               }),
    shiny::div(class = "rp-field-row",
               shiny::div(class = "rp-form-input", control),
               if (r_ok) r_input, if (none_ok) shiny::div(class = "rp-none-show", t(.none_word))),
    if (identical(kind, "pick_many") && isTRUE(def$ordered)) {
      shiny::div(class = "rp-field-hint rp-ordered-hint", t("In order, top to bottom"))
    },
    if (!is.null(nav)) nav_hint(nav, "field", lang))
}

# The template's field as it was drawn before the one field dispatcher: a
# verbatim copy of tpl_widget() at tflplanner s1/data-card ba327829
# (R/srv_add_report.R lines 102-274, a closure of .srv_add_report()),
# renamed .legacy_tpl_widget() and moved out one indent.  Its free names
# (tpl_data(), tpl_all_cols(), tpl_label(), tpl_suggestion(), pop_choices(),
# rv, input, t) are the server's: test-field-dispatch-template.R gives it the
# server's environment and draws every template field with both.  Deleted in
# step 3 of the plan, with .legacy_arg_field().  Do not edit the copy: it is
# the reference -- but for the looks changed on purpose, each marked "T2"
# (the screen's name and kind branches made the def's rules, 12-21): a
# column field's columns are its def's data row's (vars(<id>), the dataset
# the row reads), a required pick of a variable's values has no PARAMCD
# proposal of its own beyond those values, a listing's columns take the
# template's dataset pick as their data.
.legacy_tpl_widget <- function(input_id, prm, value, dataset = NULL, params = list(), args = list(),
                       label = tpl_label(prm), say_first = FALSE, tpl = NULL,
                       none = FALSE, rows = NULL, name = tpl) {
  data <- tpl_data()
  type <- .tpl_type(prm, tpl_all_cols())
  # (T2: the def's data row's columns, .field_tpl_columns())
  cols <- .field_tpl_columns(prm, list(data = data, dataset = dataset, args = args, params = params,
                                       rows = rows))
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
      # proposals; the only one is used.  T2: its levels only)
      pv <- if (!several && identical(prm$name, "param") && isTRUE(prm$required) && !length(cur)) {
        u <- unique(as.character(unlist(ch)))
        u[!is.na(u) & nzchar(u)]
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
    # (T2: the template's dataset pick)
    columns = {
      src <- .tpl_dataset_args(params)[1L]
      .tpl_columns_widget(input_id, lab, shown, data,
                          data_id = if (!is.na(src)) sub(paste0("__", .tpl_id_part(prm$name), "$"),
                                                         paste0("__", .tpl_id_part(src)), input_id),
                          dataset = .tpl_source_dataset(args, params) %||% dataset, t = t,
                          say_first = say_first)
    },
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
