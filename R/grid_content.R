# The content grids (#1513, step 8): a table's rows drawn from its report's
# own content items (its file's `content:`), and an edited cell written into
# the one argument it stands for, by the forms' writers where there is one.
#
# Kinds (R/grid_object.R):
#   args      one row a report: column -> <verb>.<argument>  (.grid_args)
#   variables plan_levels(), plan_labels(), plan_nest(): the builder's writer
#   cells     plan_cells() / plan_compare() entries, plan_digits(.rows =)
#   digits    decimals are the templates': typed, written into them
#   columns   plan_columns() and plan_hide()
#   styles    one plan_cell_style() a row
#   header    plan_col_header(header =): the header form's codec

# ---- column -> <verb>.<argument>, and how its cell is read ---------------------

# text      a text, as typed
# value     a number, TRUE / FALSE, else the text (the form's .pgs_value())
# bar       several, "A | B"
# role      table_plan()'s rows / label ("name = column | ...", "NA")
# the others: a codec of their own below
.grid_at <- function(fn, codec = "value", ...) {
  cols <- c(...)
  stats::setNames(lapply(unname(cols), function(a) list(fn = fn, arg = a, codec = codec)),
                  names(cols))
}
.grid_same <- function(prefix, cols) stats::setNames(sub(prefix, "", cols), cols)

.grid_args <- function(sheet) {
  switch(
    sheet,
    tables = c(
      .grid_at("table_plan", "bar", cols = "cols", show_keys = "show_keys"),
      .grid_at("table_plan", "role", rows = "rows", label = "label"),
      .grid_at("plan_cells", "text", stats = "stats", value = "value", na = "na"),
      .grid_at("plan_columns", "text", sep = "sep"),
      .grid_at("plan_sort", "sort", sort = "keys"),
      .grid_at("plan_sort", "text", sort_stat = "stat"),
      .grid_at("plan_col_header", "header_values", col_header_values = "values"),
      .grid_at("plan_total", "text", total = "label", total_position = "position"),
      .grid_at("normalize_ard", "text", overall_label = "overall", stack_sep = "stack_sep"),
      .grid_at("plan_stat_groups", "groups", stat_groups = "*"),
      .grid_at("normalize_ard", "stack", stack = "stack"),
      .grid_at("normalize_ard", "value", stack_nest = "stack_nest"),
      .grid_at("plan_compare", "compare", compare = "*"),
      .grid_at("plan_compare", "text", compare_by = "by", compare_position = "position"),
      .grid_at("plan_filter", "where", keep_where = "where"),
      .grid_at("plan_filter", "value", keep_any = "any"),
      .grid_at("plan_filter", "text", keep_parents = "parents")),
    style = {
      cols <- setdiff(sheet_columns("style"), c("output_id", "note", "auto_width", "col_header_align"))
      border <- cols[startsWith(cols, "border_") | cols == "border"]
      text <- c("border", "font", "table_align", "cell_valign", "markup", "header_align", "align",
                "blank_row_normalize")
      c(.grid_at("plan_style", "border", .grid_same("^$", setdiff(border, "border"))),
        .grid_at("plan_style", "text", .grid_same("^$", text)),
        .grid_at("plan_style", "value", .grid_same("^$", setdiff(cols, c(border, text)))),
        .grid_at("plan_columns", "value", auto_width = "auto_width"),
        .grid_at("plan_col_header", "text", col_header_align = "col_header_align"))
    },
    layout = {
      cols <- sheet_columns("layout")
      pre <- function(p) cols[startsWith(cols, p)]
      c(.grid_at("plan_paginate_rows", "value",
                 .grid_same("^pages_", setdiff(pre("pages_"), "pages_cont_label"))),
        .grid_at("plan_paginate_rows", "text", pages_cont_label = "cont_label"),
        .grid_at("plan_paginate_group", "text", group_col = "col", group_heading_at = "heading_at"),
        .grid_at("plan_paginate_group", "value", group_keep = "keep", group_heading = "heading"),
        .grid_at("plan_paginate_group", "item", group_page = "*"),
        .grid_at("plan_row_group", "text", group_mode = "mode"),
        .grid_at("plan_row_group", "collapse", group_collapse = "collapse"),
        .grid_at("plan_blanks", "value",
                 .grid_same("^blank_", pre("blank_"))),
        .grid_at("plan_stub", "bar", stub_vars = "vars"),
        .grid_at("plan_stub", "text", stub_name = "name", stub_heading = "heading"),
        .grid_at("plan_stub", "value", stub_indent = "indent", stub_summary = "group_summary",
                 stub_before = "before"),
        .grid_at("plan_paginate_cols", "value", .grid_same("^colpages_", pre("colpages_"))))
    })
}

# the verbs some content grid shows; a report's other items are the tables
# grid's content_more
.grid_verbs <- c("table_plan", "plan_cells", "plan_sort", "plan_filter", "plan_compare",
                 "plan_total", "plan_stat_groups", "normalize_ard", "plan_style", "plan_cell_style",
                 "plan_columns", "plan_hide", "plan_col_header", "plan_levels", "plan_labels",
                 "plan_nest", "plan_paginate_rows", "plan_paginate_group", "plan_paginate_cols",
                 "plan_row_group", "plan_blanks", "plan_stub")

# a report's own items (a content of R has none)
.grid_own <- function(o) if (inherits(o$content, "tfl_r")) list() else o$content %||% list()

# What the report's content says once its template and style are laid under
# it: the writers' base (.spec_set_items() keeps of it what is the report's
# own).  A grid shows the report's own only.
.grid_effective <- function(p, id) {
  o <- .spec_output(p, id)
  if (inherits(o$content, "tfl_r")) .stop_said("The report %s's content is R of its own.", id)
  tflspec::tfl_resolve_output(o, p$spec$study, provenance = TRUE)$content
}

# the arguments a layer below the report's own says
.grid_below <- function(its, fn, k = 1L) {
  its <- Filter(function(it) identical(it$fn, fn), its)
  if (length(its) >= k) its[[k]]$below$args
}

# `args` with `arg` as typed; blank (NULL): what lies below again
.grid_arg_put <- function(args, below, arg, value) {
  args[arg] <- list(value %||% below[[arg]])
  Filter(Negate(is.null), args)
}

.grid_bar <- function(v) {
  if (is.null(v) || !length(v)) return(NA_character_)
  x <- vapply(v, function(e) as.character(e)[1L], "")
  nm <- names(v) %||% rep("", length(v))
  paste(ifelse(nzchar(nm) & nm != x, paste(nm, "=", x), x), collapse = " | ")
}

# "name = a, b | other = c * d": a map of several values
.grid_groups <- function(text, star = FALSE) {
  parts <- .split_list(text)
  eq <- regexpr("=", parts, fixed = TRUE)
  if (any(eq < 2L)) .stop_said("%s is not name = value, value | name = value.", text)
  values <- lapply(substring(parts, eq + 1L), function(x) {
    v <- trimws(strsplit(x, ",", fixed = TRUE)[[1L]])
    if (!star || !any(grepl("*", v, fixed = TRUE))) return(v)
    lapply(strsplit(v, "*", fixed = TRUE), trimws)
  })
  stats::setNames(values, trimws(substr(parts, 1L, eq - 1L)))
}

.grid_groups_text <- function(v) {
  if (!length(v)) return(NA_character_)
  one <- function(x) paste(vapply(x, function(p) paste(unlist(p), collapse = " * "), ""), collapse = ", ")
  paste(paste(names(v), "=", vapply(v, one, "")), collapse = " | ")
}

# the cell of one column, from the report's own items
.grid_arg_cell <- function(its, at) {
  args <- .builder_args(its, at$fn)
  if (is.null(args)) return(NA_character_)
  if (at$codec == "item") return("TRUE")
  if (at$codec == "groups") return(.grid_groups_text(args))
  if (at$codec == "compare") return(.grid_bar(as.list(setdiff(names(args), c("by", "position")))))
  if (!at$arg %in% names(args)) return(NA_character_)
  v <- args[[at$arg]]
  switch(at$codec,
         role = .role_text(.item_arg_r(at$fn, args, at$arg)),
         bar = .grid_bar(v),
         sort = if (is.logical(v)) .grid_cell_text(v) else .grid_bar(v),
         header_values = .col_header_values_text(v),
         stack = .grid_groups_text(v),
         where = .filter_where_text(v) %||% NA_character_,
         border = if (inherits(v, "tfl_call")) {
           if (length(v$args)) paste(names(v$args), collapse = " | ") else "none"
         } else .grid_cell_text(v),
         .grid_cell_text(v))
}

# the argument a typed cell stands for (NULL: blank, the argument taken away)
.grid_arg_value <- function(at, text) {
  if (is.na(text) || !nzchar(text)) return(NULL)
  switch(at$codec,
         text = .grid_cell_value(text),
         role = .item_arg_from_r(at$fn, at$arg, .role_value(text)),
         bar = .split_list(text),
         sort = if (text %in% c("TRUE", "FALSE")) text == "TRUE" else .split_list(text),
         header_values = .col_header_values_list(text),
         stack = .grid_groups(text, star = TRUE),
         where = tflspec::tfl_r(text),
         border = tflspec::tfl_call("rtf_border", if (identical(text, "none")) list() else {
           sides <- .split_list(text)
           if (!all(sides %in% c("top", "bottom", "left", "right"))) {
             .stop_said("A border is sides of top | bottom | left | right, or none: not %s.", text)
           }
           stats::setNames(rep(list(TRUE), length(sides)), sides)
         }),
         collapse = if (identical(text, "TRUE")) "group" else .pgs_value(text, "value"),
         .pgs_value(text, "value"))
}

# ---- args: one row a report --------------------------------------------------

# the arguments of a verb some column or cell shows; the others are the
# tables grid's content_more
.grid_shown_args <- function(fn, args) {
  switch(
    fn,
    plan_cells = setdiff(names(args), "notes"),
    plan_labels = names(args)[vapply(names(args), function(k)
      k == "variable" || .label_is_heading(args[[k]]), NA)],
    plan_levels = , plan_nest = , plan_compare = , plan_stat_groups = names(args),
    plan_digits = ".rows",
    plan_hide = "cols",
    plan_col_header = c("header", "values", "col_header_align", if (!is.null(args$lines)) c("lines", "span")),
    plan_columns = c("row_title", "decimal", "sep", "auto_width",
                     if (!is.null(names(args$widths))) "widths"),
    plan_cell_style = .grid_style_cols(),
    unlist(lapply(c("tables", "style", "layout"), function(sheet)
      vapply(Filter(function(a) a$fn == fn, .grid_args(sheet)), `[[`, "", "arg")), use.names = FALSE))
}

# the items no column says, whole or in part
.grid_more_items <- function(its) {
  Filter(Negate(is.null), lapply(its, function(it) {
    if (!it$fn %in% .grid_verbs) return(it)
    rest <- setdiff(names(it$args), .grid_shown_args(it$fn, it$args))
    if (length(rest)) tflspec::tfl_item(it$fn, it$args[rest])
  }))
}

# content_more as typed put in: the parts no column says replaced
.grid_more_put <- function(p, id, text) {
  new <- .grid_more_read(text)
  o <- .spec_output(p, id)
  old <- .grid_more_items(.grid_own(o))
  # (a verb no column shows: its items whole)
  o$content <- c(Filter(function(it) it$fn %in% .grid_verbs, .grid_own(o)),
                 Filter(function(it) !it$fn %in% .grid_verbs, new))
  p <- .spec_set_output(p, id, o, content_only = TRUE)
  # (a verb some column shows: the arguments no column says)
  fns <- unique(Filter(function(fn) fn %in% .grid_verbs, vapply(c(old, new), function(it) it$fn, "")))
  its <- .grid_effective(p, id)
  items <- lapply(fns, function(fn) {
    args <- .builder_args(its, fn) %||% list()
    for (it in old) if (it$fn == fn) args[names(it$args)] <- NULL
    for (it in new) if (it$fn == fn) args[names(it$args)] <- it$args
    list(fn = fn, args = args, drop_empty = TRUE)
  })
  if (length(items)) p <- .spec_set_items(p, id, items)
  p
}

.grid_more_text <- function(items) {
  if (!length(items)) return(NA_character_)
  sub("\n$", "", yaml::as.yaml(.pgs_tflspec_fn(".items_to_list")(items), indent.mapping.sequence = TRUE,
                               handlers = .pgs_tflspec_fn(".yaml_out_handlers")()))
}

.grid_more_read <- function(text) {
  if (is.na(text) || !nzchar(trimws(text))) return(list())
  x <- tryCatch(yaml::yaml.load(text, handlers = .pgs_tflspec_fn(".yaml_handlers")()),
                error = function(e) .stop_said("content_more is not YAML: %s", conditionMessage(e)))
  if (!is.list(x) || !is.null(names(x))) .stop_said("content_more is a list of items (- plan_...: {}).")
  lapply(x, .pgs_tflspec_fn(".item_from_list"))
}

.grid_args_frame <- function(sheet, o, id) {
  its <- .grid_own(o)
  cells <- vapply(.grid_args(sheet), function(at) .grid_arg_cell(its, at), "")
  if (sheet == "tables") cells <- c(cells, content_more = .grid_more_text(.grid_more_items(its)))
  if (all(is.na(cells))) return(.empty_sheet(sheet))
  cols <- setdiff(sheet_columns(sheet), c("output_id", "note"))
  .grid_frame(sheet, id, stats::setNames(lapply(cols, function(col)
    if (col %in% names(cells)) cells[[col]] else NA_character_), cols))
}

.grid_args_put <- function(p, sheet, id, was, now) {
  if (nrow(now) > 1L) .stop_said("The %s of %s are one row.", sheet, id)
  cell <- function(d, col) if (!nrow(d)) NA_character_ else d[[col]][1L]
  places <- .grid_args(sheet)
  changed <- Filter(function(col) !identical(cell(was, col), cell(now, col)), names(places))
  its <- .grid_effective(p, id)
  new <- list()
  keep <- list()
  for (col in changed) {
    at <- places[[col]]
    text <- cell(now, col)
    args <- if (at$fn %in% names(new)) new[[at$fn]] else .builder_args(its, at$fn) %||% list()
    if (at$codec == "item") {
      # (the item itself: there for TRUE, else gone)
      if (identical(text, "TRUE")) keep[[at$fn]] <- TRUE else args <- list()
    } else if (at$codec == "groups") {
      args <- if (is.na(text)) list() else .grid_groups(text)
    } else if (at$codec == "compare") {
      p <- .grid_compare_put(p, id, .split_list(text))
      its <- .grid_effective(p, id)
      next
    } else {
      args <- .grid_arg_put(args, .grid_below(its, at$fn), at$arg, .grid_arg_value(at, text))
    }
    new[[at$fn]] <- args
  }
  if (length(new)) {
    p <- .spec_set_items(p, id, lapply(names(new), function(fn)
      list(fn = fn, args = new[[fn]], drop_empty = !isTRUE(keep[[fn]]))))
  }
  if (sheet == "tables" && !identical(cell(was, "content_more"), cell(now, "content_more"))) {
    p <- .grid_more_put(p, id, cell(now, "content_more"))
  }
  p
}

# The variables compared are plan_compare()'s entries: one added takes its
# templates from plan_cells(), one taken away gives them back
.grid_compare_put <- function(p, id, vars) {
  its <- .grid_effective(p, id)
  cp <- .builder_args(its, "plan_compare") %||% list()
  pc <- .builder_args(its, "plan_cells") %||% list()
  had <- setdiff(names(cp), c("by", "position"))
  for (v in setdiff(vars, had)) {
    if (is.null(pc[[v]])) .stop_said("Write %s's templates on the cells tab first, then name it here.", v)
    cp[v] <- pc[v]
    pc[[v]] <- NULL
  }
  for (v in setdiff(had, vars)) {
    pc[v] <- cp[v]
    cp[[v]] <- NULL
  }
  .spec_set_items(p, id, list(list(fn = "plan_cells", args = pc, drop_empty = TRUE),
                              list(fn = "plan_compare", args = cp, drop_empty = TRUE)))
}

# ---- variables -----------------------------------------------------------------

.grid_variables_frame <- function(p, o, id) {
  vr <- .builder_vars_rows(.grid_own(o), sheet_rows(p, "codelists", id))
  cols <- setdiff(sheet_columns("variables"), c("output_id", "note"))
  .grid_frame("variables", id, stats::setNames(lapply(cols, function(col)
    if (col %in% names(vr)) vr[[col]] else rep(NA_character_, nrow(vr))), cols))
}

.grid_variables_put <- function(p, id, was, now) {
  its <- .grid_effective(p, id)
  # (table_plan() is the tables tab's: its roles are not rewritten here)
  tp <- .builder_args(its, "table_plan") %||% list()
  tb <- data.frame(cols = .grid_bar(tp$cols), rows = .role_text(.item_arg_r("table_plan", tp, "rows")),
                   label = if ("label" %in% names(tp)) .role_text(.item_arg_r("table_plan", tp, "label"))
                   else NA_character_)
  items <- .builder_items_from_rows(its, tb, now, was, sheet_rows(p, "codelists", id))
  items <- Filter(function(w) w$fn != "table_plan", items)
  if (length(items)) p <- .spec_set_items(p, id, items)
  p
}

# ---- cells ---------------------------------------------------------------------

# one element of a chain: a template, or a condition ~ template
.grid_chain_row <- function(x) {
  if (!inherits(x, "tfl_r")) {
    return(if (is.character(x) && length(x) == 1L) c(when = NA, template = x))
  }
  # safe: R text that does not parse is no row the grid can say: the entry stays as written
  e <- tryCatch(str2lang(as.character(unclass(x))), error = function(e) NULL)
  if (!is.call(e) || !identical(e[[1L]], as.name("~")) || length(e) != 3L ||
      !is.character(e[[3L]])) return(NULL)
  c(when = paste(deparse(e[[2L]], width.cutoff = 500L), collapse = " "), template = e[[3L]])
}

# an entry as rows: data.frame(row, when, template); NULL: not one the grid
# can say (it stays as it is, untouched)
.grid_entry_rows <- function(v) {
  if (inherits(v, "tfl_call")) v <- if (identical(v$fn, "cell_rows")) v$args else return(NULL)
  nm <- names(v)
  labelled <- !is.null(nm) && all(nzchar(nm))
  parts <- if (labelled) as.list(v) else list(v)
  out <- list()
  for (i in seq_along(parts)) {
    chain <- if (is.list(parts[[i]]) && !inherits(parts[[i]], "tfl_r")) parts[[i]] else as.list(parts[i])
    if (inherits(parts[[i]], "tfl_r")) chain <- list(parts[[i]])
    for (x in chain) {
      r <- .grid_chain_row(x)
      if (is.null(r)) return(NULL)
      out[[length(out) + 1L]] <- data.frame(row = if (labelled) nm[i] else NA_character_,
                                            when = r[["when"]], template = r[["template"]])
    }
  }
  do.call(rbind, out)
}

# ... and back
.grid_entry_build <- function(d, was) {
  chain <- function(r) {
    els <- lapply(seq_len(nrow(r)), function(i) {
      if (is.na(r$when[i])) return(r$template[i])
      tflspec::tfl_r(sprintf("%s ~ %s", r$when[i], encodeString(r$template[i], quote = "\"")))
    })
    if (length(els) == 1L && is.na(r$when[1L])) els[[1L]] else els
  }
  if (all(is.na(d$row))) return(chain(d))
  if (anyNA(d$row)) .stop_said("An entry's rows all have a row label, or none has one.")
  labels <- unique(d$row)
  out <- stats::setNames(lapply(labels, function(l) chain(d[d$row == l, , drop = FALSE])), labels)
  if (inherits(was, "tfl_call")) {
    was$args <- out
    return(was)
  }
  out
}

# plan_cells()'s entries (and plan_compare()'s), by their key: the name, with
# "\r<context>"
.grid_entries <- function(its) {
  pc <- .builder_args(its, "plan_cells") %||% list()
  if (length(pc) && is.null(names(pc))) names(pc) <- rep("default", length(pc))
  names(pc)[!nzchar(names(pc) %||% character())] <- "default"
  pc <- pc[setdiff(names(pc), c("stats", "value", "na", "notes"))]
  cp <- .builder_args(its, "plan_compare") %||% list()
  list(plan_cells = pc, plan_compare = cp[setdiff(names(cp), c("by", "position"))])
}

.grid_key_parts <- function(k) {
  parts <- strsplit(k, "\r", fixed = TRUE)[[1L]]
  c(variable = if (identical(k, "default")) NA_character_ else parts[1L],
    context = if (length(parts) > 1L) parts[2L] else NA_character_)
}

.grid_key <- function(variable, context) {
  v <- ifelse(is.na(variable), "default", variable)
  ifelse(is.na(context), v, paste0(v, "\r", context))
}

.grid_cells_frame <- function(o, id) {
  its <- .grid_own(o)
  rows <- list()
  add <- function(variable = NA_character_, context = NA_character_, row = NA_character_,
                  when = NA_character_, template = NA_character_, digits = NA_character_,
                  signif = NA_character_) {
    rows[[length(rows) + 1L]] <<- data.frame(variable, context, row, when, template, digits, signif)
  }
  for (entries in .grid_entries(its)) {
    for (k in names(entries)) {
      d <- .grid_entry_rows(entries[[k]])
      at <- .grid_key_parts(k)
      for (i in seq_len(NROW(d))) {
        add(at[["variable"]], at[["context"]], d$row[i], d$when[i], d$template[i],
            .grid_row_digits(d$template[i], "f"), .grid_row_digits(d$template[i], "s"))
      }
    }
  }
  # the display formats of rows with no template: plan_digits(.rows = )
  dg <- .builder_args(its, "plan_digits")[[".rows"]]
  for (l in names(dg)) {
    v <- as.character(dg[[l]])
    if (grepl("s$", v)) add(row = l, signif = sub("s$", "", v)) else add(row = l, digits = v)
  }
  d <- do.call(rbind, rows)
  cols <- setdiff(sheet_columns("cells"), c("output_id", "note"))
  .grid_frame("cells", id, stats::setNames(lapply(cols, function(col) as.character(d[[col]])), cols))
}

# ---- decimals and significant digits -----------------------------------------
#
# A table's decimals are its templates' own ("{mean:.1f}", "{p:.3s}"): the
# cells and digits tabs hold none of their own.  What is typed there is
# written into the templates (.grid_digits_set()) and shown read back from
# them (.grid_digits_read()).

.grid_token <- "[{][^}]+[}]"
# a format that is a number of digits, or none
.grid_digits_format <- "^(:[.][0-9]+[fs]%?)?$"

# a template's statistics with the decimals (`f`) and significant digits (`s`)
# each one says
.grid_digits_read <- function(template) {
  tk <- if (length(template) == 1L && !is.na(template)) {
    regmatches(template, gregexpr(.grid_token, template))[[1L]]
  } else character()
  num <- function(type) {
    rx <- paste0("^[{][^}:]+:[.]([0-9]+)", type, "%?[}]$")
    ifelse(grepl(rx, tk), sub(rx, "\\1", tk), NA_character_)
  }
  data.frame(stat = sub("^[{]([^}:]+).*$", "\\1", tk), f = num("f"), s = num("s"))
}

# `template` with the digits of its statistics set: `digits` and `signif` one
# number each, or "1,2" in the statistics' order; NA both: none said.  `stat`:
# one statistic only.  A format of another kind (a width) stays
.grid_digits_set <- function(template, digits, signif = NA_character_, stat = NULL) {
  if (length(template) != 1L || is.na(template)) return(template)
  m <- gregexpr(.grid_token, template)
  tk <- regmatches(template, m)[[1L]]
  if (!length(tk)) return(template)
  numbers <- function(x) {
    v <- .split_list(gsub(",", "|", x %||% NA_character_, fixed = TRUE))
    if (!all(grepl("^ *[0-9]{1,9} *$", v))) .stop_said("The digits are a whole number, not %s.", x)
    as.integer(v)
  }
  f <- numbers(digits)
  g <- numbers(signif)
  pick <- function(v, i) v[min(i, length(v))]
  regmatches(template, m) <- list(vapply(seq_along(tk), function(i) {
    name <- sub("^[{]([^}:]+).*$", "\\1", tk[i])
    spec <- sub("^[{][^}:]+", "", sub("[}]$", "", tk[i]))
    if (!is.null(stat) && name != stat || !grepl(.grid_digits_format, spec)) return(tk[i])
    format <- if (length(g)) paste0(".", pick(g, i), "s") else if (length(f)) paste0(".", pick(f, i), "f")
    if (is.null(format)) return(paste0("{", name, "}"))
    paste0("{", name, ":", format, if (grepl("%[}]$", tk[i])) "%", "}")
  }, ""))
  template
}

# `f` over every template of an entry: its rows, the texts after a
# condition's `~`
.grid_map_templates <- function(x, f) {
  if (is.null(x)) return(x)
  if (inherits(x, "tfl_call")) {
    x$args <- .grid_map_templates(x$args, f)
    return(x)
  }
  if (inherits(x, "tfl_r")) {
    r <- .grid_chain_row(x)
    if (is.null(r)) return(x)
    t <- f(r[["template"]])
    if (identical(t, r[["template"]])) return(x)
    return(tflspec::tfl_r(sprintf("%s ~ %s", r[["when"]], encodeString(t, quote = "\""))))
  }
  if (is.list(x)) {
    x[] <- lapply(x, .grid_map_templates, f)
    return(x)
  }
  if (is.character(x)) x[] <- vapply(x, f, "")
  x
}

# a row's digits / signif cell, read from its template
.grid_row_digits <- function(template, type) {
  d <- .grid_digits_read(template)[[type]]
  if (!length(d) || anyNA(d)) return(NA_character_)
  if (length(unique(d)) == 1L) return(d[1L])
  # (several, in the statistics' order; significant digits are one number)
  if (type == "f") paste(d, collapse = ",") else NA_character_
}

.grid_cells_put <- function(p, id, was, now) {
  its <- .grid_effective(p, id)
  entries <- .grid_entries(its)
  bare <- is.na(now$template)
  typed <- now[!bare, , drop = FALSE]
  # (digits are written where they were typed: a template typed over keeps
  # what it says itself)
  at <- function(d) paste(d$variable, d$context, d$row, d$when, sep = "\r")
  for (i in seq_len(nrow(typed))) {
    j <- match(at(typed)[i], at(was))
    set <- if (is.na(j)) !is.na(typed$digits[i]) || !is.na(typed$signif[i]) else
      !identical(typed$digits[i], was$digits[j]) || !identical(typed$signif[i], was$signif[j])
    if (!set) next
    # (of the two, the one typed now)
    signif <- if (!is.na(j) && identical(typed$signif[i], was$signif[j]) &&
                  !identical(typed$digits[i], was$digits[j])) NA_character_ else typed$signif[i]
    typed$template[i] <- .grid_digits_set(typed$template[i], typed$digits[i], signif)
  }
  of <- function(d, k) {
    r <- d[.grid_key(d$variable, d$context) == k, c("row", "when", "template"), drop = FALSE]
    rownames(r) <- NULL
    r
  }
  before <- was[!is.na(was$template), , drop = FALSE]
  keys <- unique(c(.grid_key(before$variable, before$context),
                   .grid_key(typed$variable, typed$context)))
  pc <- .builder_args(its, "plan_cells") %||% list()
  cp <- .builder_args(its, "plan_compare") %||% list()
  changed <- character()
  for (k in keys) {
    a <- of(before, k)
    b <- of(typed, k)
    if (identical(a, b)) next
    fn <- if (k %in% names(entries$plan_compare)) "plan_compare" else "plan_cells"
    old <- if (fn == "plan_compare") cp[[k]] else pc[[k]]
    # (an entry's rows all taken away: the layers' own again)
    value <- if (nrow(b)) .grid_entry_build(b, old) else .grid_below(its, fn)[[k]]
    if (fn == "plan_compare") cp[k] <- list(value) else pc[k] <- list(value)
    changed <- union(changed, fn)
  }
  items <- lapply(changed, function(fn) {
    args <- if (fn == "plan_compare") cp else pc
    list(fn = fn, args = Filter(Negate(is.null), args), drop_empty = TRUE)
  })
  # rows with no template: plan_digits(.rows = )
  dg <- function(d) {
    d <- d[is.na(d$template) & !is.na(d$row), , drop = FALSE]
    v <- ifelse(!is.na(d$signif), paste0(d$signif, "s"), d$digits)
    stats::setNames(as.list(v), d$row)[!is.na(v)]
  }
  if (!identical(dg(was), dg(now))) {
    args <- .builder_args(its, "plan_digits") %||% list()
    v <- unlist(dg(now))
    args[".rows"] <- list(if (length(v)) {
      whole <- all(grepl("^ *-?[0-9]{1,9} *$", v))
      as.list(if (whole) stats::setNames(as.integer(v), names(v)) else v)
    })
    items <- c(items, list(list(fn = "plan_digits", args = Filter(Negate(is.null), args),
                                drop_empty = TRUE)))
  }
  if (length(items)) p <- .spec_set_items(p, id, items)
  p
}

# ---- digits ----------------------------------------------------------------

# the statistics' digits as the report's own templates say them: a row a
# statistic (every template), and one a variable with templates of its own
.grid_digits_frame <- function(o, id) {
  entries <- unlist(unname(.grid_entries(.grid_own(o))), recursive = FALSE)
  keys <- names(entries)
  d <- do.call(rbind, c(list(data.frame(key = character(), stat = character(), f = character(),
                                        s = character())),
    lapply(seq_along(entries), function(i) {
      t <- .grid_entry_rows(entries[[i]])$template
      x <- do.call(rbind, lapply(t, .grid_digits_read))
      if (NROW(x)) cbind(key = .grid_key_parts(keys[i])[["variable"]], x)
    })))
  d$key[is.na(d$key)] <- "default"
  rows <- list()
  add <- function(variable, x) {
    for (st in unique(x$stat)) {
      y <- x[x$stat == st, , drop = FALSE]
      if (all(is.na(y$f)) && all(is.na(y$s))) next
      same <- !anyNA(y$f) && length(unique(y$f)) == 1L
      rows[[length(rows) + 1L]] <<- c(variable, st, if (same) y$f[1L] else NA_character_)
    }
  }
  add(NA_character_, d)
  # (the kinds' defaults are no variable)
  for (v in setdiff(unique(d$key), c("default", "continuous", "categorical"))) {
    add(v, d[d$key == v, , drop = FALSE])
  }
  col <- function(i) vapply(rows, `[`, "", i)
  .grid_frame("digits", id, list(variable = col(1L), statistic = col(2L), digits = col(3L)))
}

# A statistic's digits typed: into the templates that show it (of one
# variable: into its own entry, made of the continuous one).  A row taken
# away or blanked: they say none.
.grid_digits_put <- function(p, id, was, now) {
  its <- .grid_effective(p, id)
  pc <- .builder_args(its, "plan_cells") %||% list()
  key <- function(d) paste(d$variable, d$statistic, sep = "\r")
  set <- now[!paste(key(now), now$digits) %in% paste(key(was), was$digits), , drop = FALSE]
  gone <- was[!key(was) %in% key(now) & !is.na(was$digits), , drop = FALSE]
  gone$digits <- rep(NA_character_, nrow(gone))
  set <- rbind(gone, set)
  for (i in seq_len(nrow(set))) {
    stat <- trimws(set$statistic[i])
    v <- set$variable[i]
    keys <- setdiff(names(pc), c("stats", "value", "na", "notes"))
    if (!is.na(v)) {
      # (the variable's own entries, whatever their context; only when it has
      # none and digits are typed, one made of the continuous one)
      keys <- keys[vapply(keys, function(k) identical(.grid_key_parts(k)[["variable"]], v), NA)]
      if (!length(keys) && !is.na(set$digits[i])) {
        pc[v] <- pc["continuous"]
        keys <- v
      }
    }
    shown <- FALSE
    for (k in keys) {
      t <- .grid_entry_rows(pc[[k]])$template
      if (!any(vapply(t, function(x) stat %in% .grid_digits_read(x)$stat, NA))) next
      shown <- TRUE
      pc[k] <- list(.grid_map_templates(pc[[k]], function(x) .grid_digits_set(x, set$digits[i], stat = stat)))
    }
    if (!shown && !is.na(set$digits[i])) {
      .stop_said("No template shows the statistic %s: there is nothing to give digits to.", stat)
    }
  }
  .spec_set_items(p, id, list(list(fn = "plan_cells", args = Filter(Negate(is.null), pc), drop_empty = TRUE)))
}

# ---- columns -------------------------------------------------------------------

.grid_columns_frame <- function(o, id) {
  its <- .grid_own(o)
  pc <- .builder_args(its, "plan_columns") %||% list()
  widths <- pc$widths
  if (is.null(names(widths))) widths <- NULL
  title <- as.character(unlist(pc$row_title))
  decimal <- as.character(unlist(pc$decimal))
  hide <- as.character(unlist(.builder_args(its, "plan_hide")$cols))
  columns <- unique(c(names(widths), title, decimal, hide))
  flag <- function(x) ifelse(columns %in% x, "TRUE", NA_character_)
  .grid_frame("columns", id, list(
    column = columns,
    rel_width = vapply(columns, function(cn) if (cn %in% names(widths))
      .grid_cell_text(widths[[cn]]) else NA_character_, ""),
    row_title = flag(title), decimal_split = flag(decimal), hide = flag(hide)))
}

.grid_columns_put <- function(p, id, was, now) {
  its <- .grid_effective(p, id)
  pc <- .builder_args(its, "plan_columns") %||% list()
  on <- function(d, col) d$column[!is.na(d[[col]]) & toupper(d[[col]]) == "TRUE"]
  widths <- function(d) {
    d <- d[!is.na(d$rel_width), , drop = FALSE]
    stats::setNames(lapply(d$rel_width, .pgs_value, "number"), d$column)
  }
  items <- list()
  new <- pc
  if (!identical(widths(was), widths(now))) new["widths"] <- list(if (length(widths(now))) widths(now))
  for (col in c("row_title", "decimal_split")) {
    arg <- if (col == "row_title") "row_title" else "decimal"
    if (!identical(on(was, col), on(now, col))) new[arg] <- list(if (length(on(now, col))) on(now, col))
  }
  if (!identical(new, pc)) {
    items <- list(list(fn = "plan_columns", args = Filter(Negate(is.null), new), drop_empty = TRUE))
  }
  if (!identical(on(was, "hide"), on(now, "hide"))) {
    args <- .builder_args(its, "plan_hide") %||% list()
    args["cols"] <- list(if (length(on(now, "hide"))) on(now, "hide"))
    items <- c(items, list(list(fn = "plan_hide", args = Filter(Negate(is.null), args), drop_empty = TRUE)))
  }
  if (length(items)) p <- .spec_set_items(p, id, items)
  p
}

# ---- cell styles ---------------------------------------------------------------

.grid_style_cols <- function() setdiff(sheet_columns("cell_styles"), c("output_id", "note"))

.grid_styles_frame <- function(o, id) {
  items <- Filter(function(it) it$fn == "plan_cell_style", .grid_own(o))
  cell <- function(col) vapply(items, function(it) {
    v <- it$args[[col]]
    if (is.null(v)) NA_character_ else if (col == "cols") .grid_bar(v) else
      if (col == "where") .filter_where_text(v) %||% NA_character_ else .grid_cell_text(v)
  }, "")
  cols <- .grid_style_cols()
  .grid_frame("cell_styles", id, stats::setNames(lapply(cols, cell), cols))
}

.grid_styles_put <- function(p, id, was, now) {
  old <- Filter(function(it) it$fn == "plan_cell_style", .grid_effective(p, id))
  row <- function(d, k) if (k <= nrow(d)) as.list(d[k, .grid_style_cols()])
  items <- list()
  # (from the last: an item taken away moves none before it)
  for (k in rev(seq_len(max(nrow(was), nrow(now))))) {
    a <- row(was, k)
    b <- row(now, k)
    if (identical(a, b)) next
    args <- if (k <= length(old)) old[[k]]$args else list()
    for (col in .grid_style_cols()) {
      if (!is.null(a) && !is.null(b) && identical(a[[col]], b[[col]])) next
      text <- if (is.null(b)) NA_character_ else b[[col]]
      codec <- switch(col, cols = "bar", where = "where", color = , background = , align = "text", "value")
      args[col] <- list(.grid_arg_value(list(codec = codec), text))
    }
    items <- c(items, list(list(fn = "plan_cell_style", k = k, args = Filter(Negate(is.null), args),
                                drop_empty = TRUE)))
  }
  if (length(items)) p <- .spec_set_items(p, id, items)
  p
}

# ---- the column header ---------------------------------------------------------

.grid_header_rows <- function(args) {
  if (!is.null(args[["header"]])) return(.header_df(args[["header"]]))
  # (a header written as `lines:`, one map of column = text a line, its
  # `span:` one word or a map a line; said nothing of: "each", as the plan
  # reads it; "one" is a blank cell)
  d <- do.call(rbind, lapply(seq_along(args$lines), function(i) {
    l <- unlist(args$lines[[i]])
    span <- if (is.character(args$span)) rep(args$span[1L], length(l)) else
      vapply(names(l), function(col) as.character(unlist(args$span[[i]])[col] %||% NA_character_), "")
    span[is.na(span)] <- "each"
    data.frame(line = as.character(i), cols = names(l), span = ifelse(span == "one", NA, span),
               text = unname(l))
  }))
  if (is.null(d)) return(.header_df(NULL))
  for (k in setdiff(.header_cols, names(d))) d[[k]] <- NA_character_
  d[.header_cols]
}

.grid_header_frame <- function(o, id) {
  d <- .grid_header_rows(.builder_args(.grid_own(o), "plan_col_header") %||% list())
  cols <- setdiff(sheet_columns("col_header"), c("output_id", "note"))
  .grid_frame("col_header", id, stats::setNames(lapply(cols, function(col) as.character(d[[col]])), cols))
}

.grid_header_put <- function(p, id, was, now) {
  args <- .builder_args(.grid_effective(p, id), "plan_col_header") %||% list()
  rows <- now[, setdiff(names(now), c("output_id", "note")), drop = FALSE]
  args["header"] <- list(if (nrow(rows)) .header_list(rows))
  # (rows are the one form from here)
  if (!is.null(args$lines)) args$lines <- args$span <- NULL
  .spec_set_items(p, id, list(list(fn = "plan_col_header", args = Filter(Negate(is.null), args),
                                   drop_empty = TRUE)))
}

# ---- the report grid's treatment column -----------------------------------------
#
# The value of the template's one group argument (`role: group` in its
# definition), written there.  Never to a guessed one: none, several, or a
# list of variables, and the cell is shown only, with the reason.

.grid_group_words <- c(
  none = "The report's template has no group argument.",
  several = "The report's template has several group arguments: set them in step 2.",
  list = "The group argument holds several variables: set them in step 2.")

# `params`: the template's (.tpl_params()); `args`: what the report says
.grid_group <- function(params, args) {
  group <- Filter(function(prm) identical(prm$def$role, "group"), params)
  held <- function(prm) as.character(unlist(args[[prm$name]]))
  value <- unlist(lapply(group, held), use.names = FALSE)
  why <- if (!length(group)) "none" else if (length(group) > 1L) "several" else
    if (length(value) > 1L) "list"
  list(value = if (length(value)) paste(value, collapse = " | ") else NA_character_,
       why = why, prm = if (length(group) == 1L) group[[1L]])
}

.grid_group_of <- function(p, id) {
  tpl <- .tpl_of(p, id)
  if (is.null(tpl)) return(.grid_group(list(), list()))
  .grid_group(.tpl_params(tpl$name[1L]), tpl$args)
}

# The treatment cell typed (NULL: the argument taken away)
.grid_treatment_put <- function(p, id, text) {
  g <- .grid_group_of(p, id)
  if (!is.null(g$why)) .stop_said(.grid_group_words[[g$why]])
  .report_object_put(p, id, function(o) {
    args <- .tpl_args_of(o$template)
    value <- if (!is.null(text)) {
      if (g$prm$multiple) .split_list(text) else text
    }
    o$template <- .tpl_write_args(o$template, .tpl_set_arg(args, g$prm, value))
    o
  }, content = FALSE)
}

# ---- what a cell says beside its value ----------------------------------------

# Cells with a hint (`grey`: not typed into): data.frame(row, col, text, grey)
# of the rows drawn
.grid_hints <- function(sheet, d, t = identity, p = NULL) {
  out <- list()
  add <- function(rows, col, text, grey = FALSE) {
    if (col %in% names(d) && length(rows)) {
      out[[length(out) + 1L]] <<- data.frame(row = rows, col = match(col, names(d)),
                                             grey = grey, dim = FALSE, text = text)
    }
  }
  none <- function(col) which(is.na(d[[col]]) | !nzchar(d[[col]]))
  # (the lines kept while the band is off: grey, and typed into all the same)
  if (sheet %in% .kept_bands && !is.null(p$spec) && "output_id" %in% names(d)) {
    off <- Filter(function(id) .kept_band_off(p$spec, id, sheet),
                  intersect(d$output_id, names(p$spec$outputs)))
    for (col in setdiff(names(d), "output_id")) {
      rows <- which(d$output_id %in% off)
      if (length(rows)) {
        out[[length(out) + 1L]] <- data.frame(
          row = rows, col = match(col, names(d)), grey = FALSE, dim = TRUE,
          text = t(if (sheet == "header") "The header is off" else "The footer is off"))
      }
    }
  }
  if (sheet == "report") {
    # (the rows' reports: the grid of one report shows no ID column)
    ids <- if (!is.null(p$spec)) intersect(d$output_id, names(p$spec$outputs))
    for (id in ids) {
      why <- .grid_group_of(p, id)$why
      if (!is.null(why)) add(which(d$output_id == id), "treatment", t(.grid_group_words[[why]]), TRUE)
    }
    for (col in names(.grid_no_place)) {
      add(seq_len(nrow(d)), col, t("A report has no such setting: its template names its page and look."), TRUE)
    }
  }
  if (sheet == "cells") {
    shown <- which(!is.na(d$template) & nzchar(d$template))
    for (col in c("digits", "signif")) {
      add(intersect(none(col), shown), col,
          t("The template says no such number, or its statistics differ."))
    }
  }
  if (sheet == "digits") {
    add(intersect(none("digits"), which(!is.na(d$statistic) & nzchar(d$statistic))), "digits",
        t("The templates differ, or say no number of decimals."))
  }
  do.call(rbind, out)
}
