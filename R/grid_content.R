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

.grid_more_items <- function(its) {
  Filter(function(it) {
    !it$fn %in% .grid_verbs ||
      (it$fn == "plan_digits" && length(setdiff(names(it$args), ".rows")) > 0L)
  }, its)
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
    o <- .spec_output(p, id)
    old <- .grid_more_items(.grid_own(o))
    kept <- Filter(function(it) !any(vapply(old, identical, NA, it)), .grid_own(o))
    o$content <- c(kept, .grid_more_read(cell(now, "content_more")))
    p <- .spec_set_output(p, id, o, content_only = TRUE)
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
        add(at[["variable"]], at[["context"]], d$row[i], d$when[i], d$template[i])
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

# a row's decimals ("1,2") or significant digits put into its template
.grid_template_digits <- function(template, digits, signif) {
  if (!is.na(digits)) return(.with_digits(template, .row_digits(template, digits)))
  if (is.na(signif)) return(template)
  gsub("[{]([^}:]+)[}]", paste0("{\\1:.", signif, "s}"), template)
}

.grid_cells_put <- function(p, id, was, now) {
  its <- .grid_effective(p, id)
  entries <- .grid_entries(its)
  bare <- is.na(now$template)
  typed <- now[!bare, , drop = FALSE]
  typed$template <- unname(mapply(.grid_template_digits, typed$template, typed$digits, typed$signif))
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
      n <- suppressWarnings(as.integer(v))
      as.list(if (anyNA(n)) v else stats::setNames(n, names(v)))
    })
    items <- c(items, list(list(fn = "plan_digits", args = Filter(Negate(is.null), args),
                                drop_empty = TRUE)))
  }
  if (length(items)) p <- .spec_set_items(p, id, items)
  p
}

# ---- digits --------------------------------------------------------------------

# A statistic's decimals are its templates': typed here, written into the
# report's templates (of one variable: into its own entry, made of the
# continuous one).  The tab holds no row of its own.
.grid_digits_put <- function(p, id, now) {
  its <- .grid_effective(p, id)
  pc <- .builder_args(its, "plan_cells") %||% list()
  for (i in seq_len(nrow(now))) {
    d <- suppressWarnings(as.integer(now$digits[i]))
    if (is.na(d)) .stop_said("The digits are a whole number, not %s.", now$digits[i])
    dg <- stats::setNames(d, trimws(now$statistic[i]))
    v <- now$variable[i]
    if (is.na(v)) {
      for (k in setdiff(names(pc), c("stats", "value", "na", "notes"))) pc[[k]] <- .cells_redigit(pc[[k]], dg)
    } else {
      own <- pc[[v]] %||% pc[["continuous"]]
      if (is.null(own)) .stop_said("%s has no template to give decimals to.", v)
      pc[[v]] <- .cells_redigit(own, dg)
    }
  }
  .spec_set_items(p, id, list(list(fn = "plan_cells", args = pc, drop_empty = TRUE)))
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
  if (!is.null(args$header)) return(.header_df(args$header))
  # (a header written as `lines:`, one map of column = text a line)
  d <- do.call(rbind, lapply(seq_along(args$lines), function(i) {
    l <- unlist(args$lines[[i]])
    data.frame(line = as.character(i), cols = names(l), text = unname(l))
  }))
  if (is.null(d)) return(.header_df(NULL))
  for (k in setdiff(.header_cols, names(d))) d[[k]] <- NA_character_
  d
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
  args$lines <- NULL
  .spec_set_items(p, id, list(list(fn = "plan_col_header", args = Filter(Negate(is.null), args),
                                   drop_empty = TRUE)))
}
