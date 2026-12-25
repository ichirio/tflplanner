# The template's field as it was drawn before the one field dispatcher: a
# verbatim copy of tpl_widget() at tflplanner s1/data-card ba327829
# (R/srv_add_report.R lines 102-274, a closure of .srv_add_report()),
# renamed .legacy_tpl_widget() and moved out one indent.  Its free names
# (tpl_data(), tpl_all_cols(), tpl_label(), tpl_suggestion(), pop_choices(),
# rv, input, t) are the server's: test-field-dispatch-template.R gives it the
# server's environment and draws every template field with both.  Deleted in
# step 3 of the plan (the card's copy went 12-22).  Do not edit the copy: it is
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
    # (with nothing to show: the grey word, 3-4-2-2)
    number = {
      w <- shiny::numericInput(input_id, lab, value = .num_or_null(shown), width = "100%", updateOn = "blur")
      if (is.null(shown)) {
        w <- htmltools::tagQuery(w)$find("input")$addAttrs(placeholder = ph("(default)"))$allTags()
      }
      w
    },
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
