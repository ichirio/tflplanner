# One field dispatcher, the template surface (step 2 of s1-tools
# one-dispatcher-plan-2026-11-25.md): a template argument's field, drawn by
# field_ui() (R/field_ui.R) as tpl_widget() drew it, with no change in what
# is drawn.  tpl_widget() (R/srv_add_report.R) is a thin wrapper: it reads
# what the server knows -- the study's data, its populations, the dialog's
# suggestion, a table's series value -- into field_ctx("template", ...),
# so that the field is a function of its arguments alone.  A template's
# argument of role population (its analysis set) is no case of its own: a
# pick of the study's populations, as its definition says.
#
#   .field_tpl_shown(value, def)       the value a field starts from
#   .field_tpl_prep(def, value, fc)    its look (.tpl_type()) and value
#   .field_tpl_control(kind, ...)      the control of a look
#   .field_tpl_pick_choices(def, fc)   what a pick from the def's source
#                                      words offers
#   .field_tpl_columns(def, fc)        the columns a column field offers
# The frame around the control is .tpl_none_wrap()'s (R/tpl_none.R).
#
# field_ctx()'s template values: lang, label (the label's line, made by the
# caller), data (the study's datasets, .tpl_data_cols()), dataset (the
# dataset the report's own data steps read; NULL: none -- a field's dataset
# is its definition's, .field_tpl_columns()), populations (the study's sets, what the
# choices word `populations` offers), params and args (the template's
# parameters and the report's arguments), rows (the template's data rows),
# say_first (the columns field tells the server its rows from the start),
# none (a study reference with no value: the placeholder says "(none)"),
# suggest (the suggestion of a field with no value, grey; its attribute
# "note" a line under the field; its attribute "use", a pick's only
# suggestion is its value), choices (what a pick with a suggestion
# offers, NULL: its own choices), candidates (a table's series value, shown
# light).

# The value a field starts from: the value, else the definition's default;
# `!unset` (tflspec::tfl_unset()) is none, and the field says "(none)".  A
# list(shown, unset).
#' @noRd
.field_tpl_shown <- function(value, def) {
  shown <- if (is.null(value)) def$default else value
  unset <- .is_unset(shown)
  list(shown = if (!unset) shown, unset = unset)
}

# A template field's look (.tpl_type(): the type its definition declares,
# guessed from the study's columns only when it declares none) and the value
# it starts from.  A list(look, value, unset).
#' @noRd
.field_tpl_prep <- function(def, value, fc) {
  s <- .field_tpl_shown(value, def)
  list(look = .tpl_type(def, unique(unlist(lapply(fc$data, names)))), value = s$shown,
       unset = s$unset)
}

# Whether a definition's choices say the source word `word` (populations:
# a pick of the study's analysis sets)
#' @noRd
.field_tpl_offers <- function(def, word) {
  w <- tryCatch(.choice_words(def$sources), error = function(e) character())
  word %in% vapply(w, function(x) .choice_word_parse(x)$name, "")
}

# What a pick from the definition's source words offers (objects(data),
# study_data, ...): the values the study's data and populations give them
#' @noRd
.field_tpl_pick_choices <- function(def, fc) {
  ctx <- .tpl_table_ctx(fc$data, fc$dataset, fc$args, fc$params, populations = fc$populations,
                        rows = fc$rows)
  tryCatch(.choice_values(def$sources, ctx, fc$lang, values = def$choices), error = function(e) character())
}

# The choices of a select of several, the values chosen first and in their
# own order: the select shows (and sends) its items in its options' order, so
# a report only opened would have its parameters sorted as the data has them
#' @noRd
.chosen_first <- function(choices, chosen) {
  if (!length(chosen)) return(choices)
  flat <- function(x, nm) if (length(x)) stats::setNames(as.character(x), nm %||% as.character(x))
  all <- if (is.list(choices)) {
    nm <- names(choices) %||% rep("", length(choices))
    unlist(lapply(seq_along(choices), function(i) {
      x <- unlist(choices[[i]])
      flat(x, if (length(x) == 1L && is.null(names(x)) && nzchar(nm[[i]])) nm[[i]] else names(x))
    }))
  } else flat(choices, names(choices))
  at <- match(chosen, all)
  lab <- ifelse(is.na(at) | !nzchar(names(all)[at]), chosen, names(all)[at])
  rest <- if (is.list(choices)) {
    x <- lapply(choices, function(g) g[!as.character(unlist(g)) %in% chosen])
    x[lengths(x) > 0L]
  } else choices[!choices %in% chosen]
  c(as.list(stats::setNames(chosen, lab)), as.list(rest))
}

# The columns a column field offers (var, vars, an R condition's): those of
# the data its definition names -- its first choices word vars(<id>): the
# data row <id> and the dataset it reads (its `from`, a "{param}" filled
# from the report's arguments: .tpl_data_rows()), or vars(from_args(<a>))
# the data argument <a> names -- as a table's choices read it
# (.tpl_table_ctx()); with no such word, or one that names no data yet, the
# report's dataset's, else every dataset's
#' @noRd
.field_tpl_columns <- function(def, fc) {
  w <- tryCatch(.choice_words(def$sources), error = function(e) character())
  w <- w[vapply(w, function(x) identical(.choice_word_parse(x)$name, "vars"), NA)]
  cols <- if (length(w)) {
    ctx <- .tpl_table_ctx(fc$data, fc$dataset, fc$args, fc$params, rows = fc$rows)
    unname(tryCatch(.choice_values(w[[1L]], ctx, fc$lang), error = function(e) character()))
  }
  if (length(cols)) cols else .tpl_columns(fc$data, fc$dataset)
}

# The control of a template field's look (`kind`), its input id `fid`;
# `shown` the value it starts from (.field_tpl_prep()), `p` the prep's list.
#' @noRd
.field_tpl_control <- function(kind, fid, def, shown, fc, p) {
  prm <- def
  input_id <- fid
  type <- kind
  lang <- fc$lang
  t <- function(x) tr(x, lang)
  data <- fc$data
  cols <- .field_tpl_columns(def, fc)
  dataset <- fc$dataset
  params <- fc$params
  args <- fc$args
  rows <- fc$rows
  lab <- fc$label
  sugg <- fc$suggest %||% character()
  unset <- p$unset
  # (`!unset`: the "(none)" switch on; `none`, a study reference with no
  # value, or the unset: the placeholder says "(none)")
  none <- isTRUE(fc$none) || unset
  # (a study reference with no value: its light placeholder says "(none)")
  ph <- function(x) if (none) t("(none)") else t(x)
  # (a value taken away with x: the list closed again)
  shut <- I("function() { this.close(); this.blur(); }")
  rm_btn <- list(plugins = list("remove_button"), onItemRemove = shut)
  switch(type,
    levels = {
      vr <- .tpl_levels_of(prm, params, args)
      ctx <- .tpl_table_ctx(data, dataset, args, params, rows = rows)
      lv <- ctx$levels(vr, .choice_levels_data(prm$sources, ctx))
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
    # (no value to show -- worked out at run time: "(default)", grey)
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
      ch <- .field_tpl_pick_choices(prm, fc)
      cur <- as.character(shown %||% character())
      # (a pick of one with no value: the caller's suggestion, grey -- in
      # the caller's choices, else the pick's own -- never filled in, but
      # where the caller says to use the only one; a note under it when the
      # caller has one)
      # (c(): the suggestion's values, without its attributes)
      pv <- if (!several && !length(cur)) c(sugg) else character()
      if (length(pv) == 1L && isTRUE(attr(sugg, "use"))) {
        cur <- as.character(pv)
        pv <- character()
      }
      miss <- setdiff(cur, unlist(ch))
      if (length(miss)) ch <- if (is.list(ch)) c(as.list(stats::setNames(miss, miss)), ch) else c(miss, ch)
      blank <- stats::setNames("", ph(if (is.null(prm$default)) "(not chosen)" else "(default)"))
      w <- if (length(pv)) .tpl_suggest_select(input_id, lab, fc$choices %||% c(blank, ch), pv, FALSE, list(), t) else
      shiny::selectizeInput(
        input_id, lab,
        if (several) .chosen_first(ch, cur) else c(blank, ch),
        selected = if (several) cur else if (length(cur)) cur[1L] else "",
        multiple = several, width = "100%",
        options = c(if (several) rm_btn, list(create = !isFALSE(prm$free))))
      if (is.null(attr(sugg, "note"))) w else
        shiny::tagList(w, shiny::div(class = "form-text text-muted", t(attr(sugg, "note"))))
    },
    # (a listing's columns: the data's, in order, each its heading and
    # width -- the template's dataset pick beside it (.tpl_dataset_args()),
    # by its id: this field's with the pick's name)
    columns = {
      src <- .tpl_dataset_args(params)[1L]
      .tpl_columns_widget(input_id, lab, shown, data,
                          data_id = if (!is.na(src)) sub(paste0("__", .tpl_id_part(prm$name), "$"),
                                                         paste0("__", .tpl_id_part(src)), input_id),
                          dataset = .tpl_source_dataset(args, params) %||% dataset, t = t,
                          say_first = fc$say_first)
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
    # template's own rows read only on top; its value the report's rows;
    # a !series default the caller's candidates, shown light, canon 1.39)
    # (a column header: the column header card's designer, R/srv_header_arg.R)
    table = if (.tpl_is_header(prm)) {
      shiny::div(class = "form-group shiny-input-container w-100",
                 shiny::tags$label(class = "control-label", lab),
                 shiny::uiOutput(paste0(input_id, "__hdr")))
    } else {
      ctx <- .tpl_table_ctx(data, dataset, args, params, rows = rows)
      spec <- .tpl_table_spec(prm, ctx, shown, lang)
      shiny::div(class = "form-group shiny-input-container w-100",
                 shiny::tags$label(class = "control-label", `for` = input_id, lab),
                 .field_table(input_id, spec, shown, fixed_rows = prm$fixed_rows, lang = lang,
                              candidates = fc$candidates),
                 if (isTRUE(prm$no_auto) && !length(prm$default)) shiny::div(
                   class = "form-text small",
                   t("This template has no automatic column header. Add rows and write it.")))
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
}
