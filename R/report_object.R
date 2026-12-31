# A report's analysis data and analyses changed in its own SPEC object
# (tflplanner#1513).  The functions and forms of the data and the analysis
# step work out the report's rows as before; .ard_edit() (or
# .ard_on_object()) then puts what changed into the report's SPEC: a changed
# cell its one key of its one item, an untouched key never written again (a
# condition's own form, a note stay), and .spec_set_output() makes the view's
# rows again from it.  So the screen shows what the file says, and the save
# has nothing of these rows to convert back.
#
# The plain way -- the rows alone -- is a planner's with no SPEC of the
# report yet, and that of a report that shares its file with others.

# The sheets whose rows are a report's data and analyses
.ard_item_sheets <- function() c("analysis_data", .ard_report_sheets)

# `f(x)`, a function of the rows alone, its change put into the reports'
# SPEC at once: one write a report, however many steps `f` takes (inside it
# set_ard_rows() and the others only set rows).  `first`: .ard_on_object()'s.
.ard_edit <- function(x, f, first = FALSE) {
  if (.ard_held(x)) return(f(x))
  y <- x
  attr(y, "ard_held") <- TRUE
  y <- f(y)
  attr(y, "ard_held") <- NULL
  .ard_on_object(x, y, first)
}
.ard_held <- function(x) isTRUE(attr(x, "ard_held", exact = TRUE))

# The planner `after`, its reports' rows changed since `before`, with those
# changes in the reports' SPEC objects.  A report new to the study has its
# object made from the rows it had before the change; with `first` (a TOC
# taken in: many reports at once) from the rows with it, all in one go.
.ard_on_object <- function(before, after, first = FALSE) {
  if (.ard_held(after) || is.null(before$spec) || is.null(after$spec)) return(after)
  sheets <- .ard_item_sheets()
  # (the study's own sheets -- datasets, populations, study keys: the study's object)
  study <- .study_sheets_put(before, after)
  all_sheets <- c(sheets, .study_ard_sheets)
  ids <- unique(unlist(lapply(sheets, function(s) .ard_changed_reports(before$ard[[s]], after$ard[[s]]))))
  if (!length(ids)) return(if (is.null(study)) after else .rest_of(study, before, after, all_sheets))
  tpl <- ids[vapply(ids, function(id) !is.null(.tpl_of(before, id)), NA)]
  if (length(tpl)) {
    stop(structure(class = c("tflplanner_template_rows", "error", "condition"), list(
      message = sprintf(.tpl_rows_words, paste(tpl, collapse = ", ")), call = NULL, output_id = tpl)))
  }
  # (put into the study as it was before the change, which its SPEC is in step
  # with: nothing of it is bridged for that)
  x <- if (is.null(study)) before else study
  new <- if (first) setdiff(ids, names(before$spec$outputs))
  for (id in new) x <- .ard_rows_from(x, after, id)
  x <- .spec_in_step(x)
  ids <- setdiff(ids, new)
  own <- vapply(ids, function(id) .has_own_file(x, id), NA)
  for (id in ids[own]) {
    rows <- function(p) stats::setNames(lapply(sheets, function(s) .ard_rows_of(p$ard[[s]], id)), sheets)
    o <- .o_put_ard_rows(x$spec$outputs[[id]], rows(before), rows(after))
    x <- .spec_set_report(x, id, o)
  }
  for (id in ids[!own]) x <- .ard_rows_from(x, after, id)
  for (s in sheets) x$ard[[s]] <- .ard_no_report(x$ard[[s]], after$ard[[s]])
  .rest_of(x, before, after, all_sheets)
}
# A report's SPEC written: a table's normalize_ard() with its own hierarchical
# analysis (.o_with_hierarchy()), and its line of the TOC's file with it when its
# set is another now (the list on the screen shows the report's; the view and the
# base agree after this write, so no later save would mend the line)
.spec_set_report <- function(x, id, o) {
  x <- .spec_in_step(x)
  st <- x$spec$study
  was <- x$spec$outputs[[id]]
  set <- .o_population(o, st)
  if (!is.null(was) && !identical(.o_population(was, st), set)) x <- .spec_set_toc_population(x, id, set)
  .spec_set_output(x, id, if (is.null(.tpl_of(x, id))) .o_with_hierarchy(was, o) else o)
}
# The table `o` whose normalize_ard() has the hierarchy of its own hierarchical
# analysis, when that is another than `was` has: it follows for as long as it
# says what the analysis said; any other was set by a person and stays
.o_with_hierarchy <- function(was, o) {
  of <- function(o) {
    for (a in Filter(is.list, if (is.list(o$ard)) o$ard$analyses)) {
      if (any(a$method %in% .hier_methods)) return(as.character(unlist(a$variables)))
    }
    character()
  }
  now <- of(o)
  if (!identical(o$kind, "table") || identical(now, of(was))) return(o)
  k <- which(vapply(o$content, function(it) identical(it$fn, "normalize_ard"), NA))[1L]
  has <- if (!is.na(k)) o$content[[k]]$args$hierarchy
  if (!is.null(has) && !identical(as.character(unlist(has)), of(was))) return(o)
  if (is.na(k)) {
    if (length(now)) o$content <- c(list(tflspec::tfl_item("normalize_ard", list(hierarchy = now))), o$content)
    return(o)
  }
  o$content[[k]]$args$hierarchy <- if (length(now)) now
  if (!length(o$content[[k]]$args)) o$content[[k]] <- NULL
  o
}
.hier_methods <- c("hierarchical", "cards::ard_stack_hierarchical", "cards::ard_stack_hierarchical_count")
# `x` with what else changed from `before` to `after` (a report's line of the
# list, the study's datasets), and the attributes `after` carries
.rest_of <- function(x, before, after, sheets) {
  for (n in setdiff(names(after), c("ard", "spec"))) {
    if (!identical(before[[n]], after[[n]])) x[[n]] <- after[[n]]
  }
  for (n in setdiff(names(after$ard), sheets)) {
    if (!identical(before$ard[[n]], after$ard[[n]])) x$ard[[n]] <- after$ard[[n]]
  }
  at <- attributes(after)
  for (n in setdiff(names(at), c("names", "class", "changed", names(attributes(before))))) attr(x, n) <- at[[n]]
  x
}
# the rows of `d` with those of no report yet (typed in the grid of every
# report before their output_id) as `now` has them: one given its report is a
# row of the report's only
.ard_no_report <- function(d, now) {
  a <- d[is.na(d$output_id), , drop = FALSE]
  b <- now[is.na(now$output_id), , drop = FALSE]
  if (.same_ard_rows(a, b)) return(d)
  cols <- union(names(d), names(now))
  d <- rbind(.ard_with_cols(d[!is.na(d$output_id), , drop = FALSE], cols), .ard_with_cols(b, cols))
  rownames(d) <- NULL
  d
}
# the view's rows of a report as `y` has them
.ard_rows_from <- function(x, y, id) {
  for (s in .ard_item_sheets()) {
    d <- .ard_rows_of(y$ard[[s]], id)
    if (!is.null(d)) x <- .put_ard_rows(x, s, id, d)
  }
  x
}

# (the words of the refusal, and of the grid that shows such rows)
.tpl_rows_words <- "%s: the analyses and their data are the template's. Change them in the report's template arguments."
.tpl_rows_note <- "Rows in gray are a template's. Change them in the report's template arguments."

# The reports made from a template
.tpl_report_ids <- function(x) {
  ids <- x$outputs$output_id
  ids[vapply(ids, function(id) !is.null(.tpl_of(x, id)), NA)]
}

# Has a report a SPEC of its own, in a file of its own?
.has_own_file <- function(x, id) {
  sp <- x$spec
  !is.null(sp$outputs[[id]]) && id %in% names(sp$where) && sum(sp$where == sp$where[[id]]) == 1L
}

.ard_rows_of <- function(d, id) {
  if (is.null(d) || !"output_id" %in% names(d)) return(NULL)
  d <- d[!is.na(d$output_id) & d$output_id == id, , drop = FALSE]
  rownames(d) <- NULL
  d
}

# the reports whose rows of a sheet are not the same
.ard_changed_reports <- function(a, b) {
  if (identical(a, b)) return(character())
  ids <- unique(c(a$output_id, b$output_id))
  ids <- ids[!is.na(ids)]
  ids[!vapply(ids, function(id) .same_ard_rows(.ard_rows_of(a, id), .ard_rows_of(b, id)), NA)]
}
# (a column one of them has not is a column of blanks)
.same_ard_rows <- function(a, b) {
  if (NROW(a) != NROW(b)) return(FALSE)
  if (!NROW(a)) return(TRUE)
  cols <- union(names(a), names(b))
  identical(as.list(.ard_with_cols(a, cols)), as.list(.ard_with_cols(b, cols)))
}

# Report `o` with its rows `was` changed to `now` (each a list: a sheet's
# rows): the changed keys of its items alone
.o_put_ard_rows <- function(o, was, now) {
  id <- o$id
  if (!.same_ard_rows(was$analysis_data, now$analysis_data)) {
    o <- .o_put_data_items(o, .items_changed(
      .o_data_items(o), was$analysis_data, now$analysis_data, "data_id",
      tflspec::.data_items(now$analysis_data, id)))
  }
  if (!all(vapply(.ard_report_sheets, function(s) .same_ard_rows(was[[s]], now[[s]]), NA))) {
    new <- tflspec::.analysis_items(now$analyses, now$conditions, now$ards, id)
    # (an analysis's condition rows and calls are its item's own lists)
    of <- function(d, a) if (NROW(d)) d[d$analysis_id %in% a, , drop = FALSE]
    parts <- function(item, from, to, made) {
      for (s in .ard_open_sheets) {
        w <- of(was[[s]], from)
        n <- of(now[[s]], to)
        # (its rows named by the analysis's old name still are its rows)
        if (!NROW(n) && !identical(from, to)) n <- of(now[[s]], from)
        w$analysis_id <- NULL
        n$analysis_id <- NULL
        if (.same_ard_rows(w, n)) next
        item <- .put_key(item, s, .rows_changed(item[[s]], w, n, made[[s]]), names(made))
      }
      item
    }
    o$ard$analyses <- .items_changed(o$ard$analyses, was$analyses, now$analyses, "analysis_id", new, parts)
  }
  if (!length(o$ard$analyses)) o$ard$analyses <- NULL
  o
}

# A report's data rows where its model keeps them (.dcard_own()), and put
# back there: its data: a map (a figure's data map, steps after the ARD) has
# them in its ARD's analysis_data, as has a report with analyses
.o_data_rows_in_data <- function(o) {
  d <- o[["data"]]
  is.list(d) && !is.object(d) && is.null(names(d)) && length(d) > 0L
}
.o_data_items <- function(o) if (.o_data_rows_in_data(o)) o$data else o$ard$analysis_data
.o_put_data_items <- function(o, items) {
  was <- vapply(.o_data_items(o), .item_id, "")
  if (!length(items)) items <- NULL
  if (.o_data_rows_in_data(o) ||
        (identical(o$kind, "figure") && is.null(o[["data"]]) && !length(o$ard$analyses))) {
    o$data <- items
  } else {
    o$ard$analysis_data <- items
    # (a listing prints its last data row, as tflspec reads its file: a row renamed,
    # added below it or taken away is another name there; one that names a row
    # above the last keeps it)
    printed <- as.character(unlist(o$data$data))
    above <- length(printed) == 1L && !printed %in% utils::tail(was, 1L) && printed %in% vapply(items, .item_id, "")
    if (identical(o$kind, "listing") && !above && (is.null(o[["data"]]) || .o_prints_row(o[["data"]]))) {
      o$data <- if (length(items)) list(source = "dataset", data = as.character(items[[length(items)]]$id))
    }
  }
  o
}
# a listing's data as the map of the one data row it prints
.o_prints_row <- function(d) {
  is.list(d) && !is.object(d) && setequal(names(d), c("source", "data")) && identical(as.character(d$source), "dataset")
}

# The items with their rows `was` changed to `now` (`idc` the column of
# their names, `new` the items the rows `now` make): an item of a row that
# stays keeps all but its changed cells' keys; a row added is its new item, a
# row gone its item gone, and the order is the rows'.  `parts(item, from, to,
# made)`: what an item holds besides its row's cells.
.items_changed <- function(items, was, now, idc, new, parts = function(item, from, to, made) item) {
  items <- items %||% list()
  iid <- vapply(items, .item_id, "")
  # (items that are no row one to one -- an analysis's analysis_ids is a row a
  # variable, a name twice: the rows' own items)
  if (NROW(was) && !(all(was[[idc]] %in% iid) && !anyDuplicated(was[[idc]]) && !anyDuplicated(iid))) return(new)
  from <- .rows_from(was, now, idc)
  out <- lapply(seq_len(NROW(now)), function(r) {
    if (is.na(from[r])) return(.where_item_rule(new[[r]], NULL, identical(idc, "data_id")))
    item <- items[[match(was[[idc]][from[r]], iid)]]
    item <- .cells_onto(item, was[from[r], ], now[r, ], new[[r]], data_row = identical(idc, "data_id"))
    parts(item, was[[idc]][from[r]], now[[idc]][r], new[[r]])
  })
  # (an item the view has no row of stays: a listing's data, shown by its
  # own screen)
  c(items[!iid %in% was[[idc]]], out)
}
.item_id <- function(e) {
  v <- if (is.list(e)) as.character(unlist(e[["id"]]))
  if (length(v)) v[1L] else NA_character_
}

# The row of `was` each row of `now` was: its name's; a renamed one the row
# in its place, when the most of its other cells are the same
.rows_from <- function(was, now, idc) {
  if (!NROW(was)) return(rep(NA_integer_, NROW(now)))
  from <- match(now[[idc]], was[[idc]])
  from[duplicated(from)] <- NA_integer_
  if (NROW(was) == NROW(now)) {
    free <- which(is.na(from) & !seq_len(NROW(was)) %in% from)
    cols <- setdiff(intersect(names(was), names(now)), c(idc, "output_id"))
    alike <- vapply(free, function(i) {
      a <- as.character(was[i, cols])
      b <- as.character(now[i, cols])
      has <- !is.na(a) | !is.na(b)
      !any(has) || mean(mapply(identical, a, b)[has]) >= 0.5
    }, NA)
    from[free[alike]] <- free[alike]
  }
  from
}

# A list of small rows (an analysis's conditions, its calls) with its rows
# `was` changed to `now`; `made`: the rows as they make them
.rows_changed <- function(items, was, now, made) {
  # (its first row, or its last one gone)
  if (!NROW(now)) return(NULL)
  if (!NROW(was)) return(made)
  if (is.data.frame(items) || length(items) != NROW(was) || length(made) != NROW(now)) return(made)
  by_row <- function(d) {
    d <- d[order(suppressWarnings(as.integer(d$row))), , drop = FALSE]
    d$row <- NULL
    d
  }
  was <- by_row(was)
  now <- by_row(now)
  cols <- union(names(was), names(now))
  was <- .ard_with_cols(was, cols)
  now <- .ard_with_cols(now, cols)
  key <- function(d) if (NROW(d)) do.call(paste, c(unname(as.list(d)), sep = "\r")) else character()
  from <- match(key(now), key(was))
  from[duplicated(from)] <- NA_integer_
  if (NROW(was) == NROW(now)) {
    free <- which(is.na(from) & !seq_len(NROW(was)) %in% from)
    from[free] <- free
  }
  lapply(seq_len(NROW(now)), function(r) {
    if (is.na(from[r])) .where_item_rule(made[[r]], NULL) else .cells_onto(items[[from[r]]], was[from[r], ], now[r, ], made[[r]])
  })
}

# One item with the cells of its row that changed (`was`, `now`: one row
# each) as its keys; `made`: the item the row makes
.cells_onto <- function(item, was, now, made, data_row = FALSE) {
  cols <- setdiff(union(names(was), names(now)), "output_id")
  cell <- function(d, k) if (k %in% names(d)) as.character(d[[k]]) else NA_character_
  for (k in cols) {
    if (identical(cell(was, k), cell(now, k))) next
    key <- switch(k, data_id = , analysis_id = "id", population_id = "population",
                  row_analysis_id = "analysis_id", k)
    # (the function's arguments: the cell has those the item gives as keys of
    # its own too)
    if (identical(k, "args")) item <- item[names(item) %in% .analysis_own_keys(cols)]
    v <- if (key %in% .where_args) .cell_where(item[[key]], made[[key]], data_row) else .same_form(item[[key]], made[[key]])
    item <- .put_key(item, key, v, names(made))
  }
  item
}

# A changed condition cell as the item holds it: the form it had when the R
# still fits it (a map), a new condition that fits one as a map, else R
# (.where_value_write()); a data row's map with its R beside it, as tflspec
# reads the file (.where_in()).  A list of conditions is the row's as it is.
.cell_where <- function(old, made, data_row = FALSE) {
  if (is.null(made) || inherits(made, "tfl_unset") || !is.null(attr(made, "tfl_where_items"))) return(made)
  txt <- tryCatch(.where_value_r(made), error = function(e) NULL)
  if (is.null(txt)) return(made)
  w <- .where_keep_form(if (inherits(made, "tfl_r")) made else tflspec::tfl_r(txt), old)
  if (is.null(w)) return(made)
  if (data_row && .is_where_map(w)) w <- tflspec::.where_in(w)
  w
}
.analysis_own_keys <- function(cols) {
  c("id", "population", cols, .ard_open_sheets, "analysis_ids", "ref", "note", "name", "from")
}

# key `k` of an item set to `v` (NULL: out), in its place; a new key goes
# after those that come before it in `order`
.put_key <- function(item, k, v, order) {
  if (is.null(v)) {
    item[k] <- NULL
    return(item)
  }
  if (k %in% names(item)) {
    item[k] <- list(v)
    return(item)
  }
  up <- which(names(item) %in% order[seq_len(match(k, order, nomatch = 1L) - 1L)])
  append(item, stats::setNames(list(v), k), after = if (length(up)) max(up) else 0L)
}

# A changed value in the form the item had it: a map of single values
# (`formats: {mean: 2}`, `derive: {X: <R>}`) stays one when the new pieces
# are all `name = value`, its unchanged values as they were
.same_form <- function(old, v) {
  if (!is.list(old) || is.object(old) || is.null(names(old)) || is.null(v) || inherits(v, "tfl_unset")) return(v)
  if (!is.null(names(v))) return(v)
  one <- vapply(old, function(e) length(e) == 1L && (is.atomic(e) || inherits(e, "tfl_r")), NA)
  if (!all(one)) return(v)
  p <- unlist(lapply(v, function(e) .split_bar(as.character(unclass(e)))))
  m <- regmatches(p, regexec("^\\s*([A-Za-z.][A-Za-z0-9._:]*)\\s*=(?!=)\\s*(.*?)\\s*$", p, perl = TRUE))
  if (!length(m) || !all(lengths(m) == 3L)) return(v)
  nm <- vapply(m, `[[`, "", 2L)
  if (anyDuplicated(nm)) return(v)
  r <- any(vapply(old, inherits, NA, "tfl_r"))
  stats::setNames(lapply(m, function(e) {
    was <- old[[e[2L]]]
    if (!is.null(was) && identical(as.character(unclass(was)), e[3L])) return(was)
    if (r) return(tflspec::tfl_r(e[3L]))
    utils::type.convert(e[3L], as.is = TRUE)
  }), nm)
}

# An item whose condition cells are typed R (a new item, or a row a grid gave
# back): each by the rule of one condition against the value `old` (the item
# the cell was in, NULL for a new one) had; other values as they are
.where_item_rule <- function(item, old = NULL, data_row = FALSE) {
  if (!is.list(item)) return(item)
  for (a in intersect(names(item), .where_args)) {
    v <- item[[a]]
    if (!inherits(v, "tfl_r") || !is.null(attr(v, "tfl_where_form"))) next
    item[a] <- list(.cell_where(old[[a]], v, data_row))
  }
  item
}

# A copy copies (SR1535): items made from the rows of a copy -- an analysis
# or a data row copied within a report, imported into another -- hold the
# condition of the item they are a copy of, form and all, where it says the
# same records.  `x` the study with the copy's rows put, `from` / `to` the
# reports (a copy within a report: the same), `from_ids` / `to_ids` the
# items' names, one for one; `data`: data rows (else analyses).
.copy_where_forms <- function(x, from, to, from_ids, to_ids, data = TRUE) {
  src <- x$spec$outputs[[from]]
  dst <- x$spec$outputs[[to]]
  if (is.null(src) || is.null(dst)) return(x)
  items <- function(o) if (data) .o_data_items(o) else o$ard$analyses
  si <- items(src)
  di <- items(dst)
  sid <- vapply(si %||% list(), .item_id, "")
  did <- vapply(di %||% list(), .item_id, "")
  changed <- FALSE
  for (k in seq_along(to_ids)) {
    a <- match(from_ids[[k]], sid)
    b <- match(to_ids[[k]], did)
    if (is.na(a) || is.na(b)) next
    for (key in intersect(.where_args, names(si[[a]]))) {
      was <- si[[a]][[key]]
      now <- di[[b]][[key]]
      if (is.null(now) || identical(was, now) || !.cond_same(now, was)) next
      di[[b]][key] <- list(was)
      changed <- TRUE
    }
  }
  if (!changed) return(x)
  dst <- if (data) .o_put_data_items(dst, di) else { dst$ard$analyses <- di; dst }
  .spec_set_output(x, to, dst)
}
