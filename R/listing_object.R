# A listing's settings changed in its own SPEC object (tflplanner#1513): the
# rows of its form and of its columns' table (`listings`, `listing_cols`) are
# made from the object, and what changed in them goes into it -- a changed
# cell its one argument, everything else as it was.

# `rows` as the listing's rows of `sheet`, by what they change
.set_listing_rows <- function(x, sheet, output_id, rows) {
  x <- .spec_in_step(x)
  was <- .listing_rows(x, output_id)
  rows <- .drop_blank_rows(as.data.frame(rows, stringsAsFactors = FALSE))
  rows$output_id <- rep(output_id, nrow(rows))
  now <- was
  now[[sheet]] <- .normalize_lf_sheet(rows, sheet)
  a <- was$listings
  b <- now$listings
  if (nrow(b) > max(1L, nrow(a))) .stop_said(.lf_one_row_words)
  # (the row of a listing that prints a named data leaves that data's own
  # facts empty: the form shows them and changes them)
  own <- c("dataset", "population_id", "where", "sort")
  if (is.null(.tpl_of(x, output_id)) && nrow(a) && nrow(b) && !is.na(a$data[1L]) &&
        !identical(as.list(a[1L, own]), as.list(b[1L, own]))) {
    .stop_said(.lf_named_words, a$data[1L])
  }
  .set_listing(x, output_id, was, now)
}
.listing_rows <- function(x, output_id) {
  rows <- lapply(c(listings = "listings", listing_cols = "listing_cols"), function(s) lf_rows(x, s, output_id))
  lapply(rows, `rownames<-`, NULL)
}

# The listing with its rows `was` changed to `now` (each list(listings,
# listing_cols))
.set_listing <- function(x, output_id, was, now) {
  if (identical(was, now)) return(x)
  if (!is.null(.tpl_of(x, output_id))) {
    .stop_said(.lf_tpl_words, output_id)
  }
  o <- x$spec$outputs[[output_id]]
  if (is.null(o)) stop("No report '", output_id, "'.", call. = FALSE)
  .spec_set_report(x, output_id, .o_put_listing(o, was, now, .listing_set(x, output_id), x$ard$populations$population_id))
}
# The set a listing's first data row takes: the report's; with no data yet it
# is on the TOC line alone (report_population() says what the file has, as
# the program reads it)
.listing_set <- function(x, output_id) {
  pop <- report_population(x, output_id)
  if (!is.na(pop)) return(pop)
  for (e in x$spec$study$toc$outputs) {
    if (identical(as.character(e$id), output_id) && !.is_blank(e$population)) return(as.character(e$population))
  }
  NA_character_
}
.lf_one_row_words <- "A listing has one row here."
.lf_named_words <- "The listing prints the analysis data %s: change its dataset, set, condition and order in the form above or in the analysis data."
.lf_code_words <- "%s: the content is its own R code. Change the columns and the settings there."
.lf_tpl_words <- "%s: the listing's data and columns are the template's. Change them in the report's template arguments."

# The listing's row as its form shows it: one that prints a named data of the
# report (`data`) with that data's dataset, condition and order, which the
# sheet's row leaves out
.listing_form_row <- function(x, output_id) {
  l <- lf_rows(x, "listings", output_id)
  rownames(l) <- NULL
  if (!nrow(l) || is.na(l$data[1L]) || !is.null(.tpl_of(x, output_id))) return(l)
  a <- tflspec::.listing_row(x$spec$outputs[[output_id]])
  if (is.null(a)) return(l)
  one <- function(v) if (length(v)) as.character(v)[1L] else NA_character_
  l$dataset[1L] <- one(unlist(a$from))
  # (a condition that has no R text of its own is not shown; it is not
  # changed either, as the form gives back the same empty field)
  l$where[1L] <- if (is.null(a$where)) NA_character_ else one(tryCatch(.where_value_r(a$where), error = function(e) NULL))
  l$sort[1L] <- if (length(a$arrange)) paste(vapply(a$arrange, as.character, ""), collapse = " | ") else NA_character_
  l
}
# The form's changed fields (`values`, a list by the row's columns) written
.set_listing_form <- function(x, output_id, values) {
  if (is.null(x$spec)) {
    row <- lf_rows(x, "listings", output_id)
    if (!nrow(row)) row[1L, ] <- NA
    row[names(values)] <- values
    return(set_lf_rows(x, "listings", output_id, row))
  }
  x <- .spec_in_step(x)
  was <- .listing_rows(x, output_id)
  was$listings <- .normalize_lf_sheet(.listing_form_row(x, output_id), "listings")
  now <- was
  if (!nrow(now$listings)) now$listings[1L, ] <- NA
  now$listings[names(values)] <- values
  now$listings$output_id <- output_id
  now$listings <- .normalize_lf_sheet(now$listings, "listings")
  .set_listing(x, output_id, was, now)
}

# Report `o`, a listing, with its rows `was` changed to `now`.  `population`:
# the set of a data row made new; `sets`: the study's
.o_put_listing <- function(o, was, now, population = NA_character_, sets = character()) {
  cell <- function(d, k) if (NROW(d) && k %in% names(d)) as.character(d[[k]][1L]) else NA_character_
  a <- was$listings
  b <- now$listings
  moved <- function(k) !identical(cell(a, k), cell(b, k))
  # (the cards the sheet cannot say are shown there, not changed)
  if (moved("content_more")) .stop_said(.lf_more_words)
  # its data: which row it prints, and that row's own keys
  if (moved("data")) o$data <- .put_key(o$data %||% list(source = "dataset"), "data", .na_null(cell(b, "data")), "source")
  if (any(vapply(c("dataset", "population_id", "where", "sort"), moved, NA))) {
    o <- .o_put_listing_data(o, moved, function(k) cell(b, k), population, sets)
  }
  cols <- .rows_differ(was$listing_cols, now$listing_cols)
  if (!cols && !any(vapply(c("type", "wrap", "align", "record", "max_rows", "blank_row"), moved, NA))) return(o)
  if (inherits(o$content, "tfl_r")) {
    .stop_said(.lf_code_words, o$id)
  }
  made <- tflspec::.listing_args(b, now$listing_cols, o$id)
  content <- o$content %||% list()
  if (!"plan_listing" %in% .content_fns(content)) content <- .content_put(content, "plan_listing", 1L, tflspec::tfl_item("plan_listing", list(cols = list())))
  at <- match("plan_listing", .content_fns(content))
  args <- content[[at]]$args
  for (k in c("type", "wrap", "align", "record")) if (moved(k)) args <- .put_key(args, k, made[[k]], names(made))
  if (cols) args$cols <- .listing_cols_onto(args$cols, was$listing_cols, now$listing_cols, made$cols)
  content[[at]]$args <- args
  o$content <- content
  if (moved("blank_row")) o$content <- .o_blank_rows(o$content, cell(b, "blank_row"))
  if (moved("max_rows")) o$content <- .o_max_rows(o$content, cell(b, "max_rows"))
  o
}
.lf_more_words <- "content_more is shown only: change those settings in the report's YAML."
.na_null <- function(v) if (length(v) && !is.na(v[1L])) v
.rows_differ <- function(a, b) !.same_ard_rows(a, b)

# Its data row with the changed cells: the row's one key each.  A listing
# with none gets one, its dataset's records (`adae_sub`), in the report's set
.o_put_listing_data <- function(o, moved, value, population, sets = character()) {
  keys <- c(dataset = "from", population_id = "population", where = "where", sort = "arrange")
  order <- c("id", "label", "from", "population", "subjects_in", "subjects_by", "add", "derive", "where", "arrange")
  # (its data as a list of rows -- a set given before a dataset made its
  # subjects' row --: its ARD's rows, and the data names the one it prints)
  if (.o_data_rows_in_data(o)) {
    o$ard$analysis_data <- c(o$data, o$ard$analysis_data)
    o$data <- list(source = "dataset")
  }
  row <- tflspec::.listing_row(o)
  as_key <- function(k, old = NULL) {
    v <- .na_null(value(k))
    if (is.null(v)) return(NULL)
    switch(k, where = .cell_where(old, tflspec::tfl_r(gsub("\r\n?", "\n", v)), TRUE),
           sort = .split_bar(v), v)
  }
  items <- .o_data_items(o) %||% list()
  ids <- vapply(items, .item_id, "")
  new_id <- function(dataset) utils::tail(make.unique(c(ids, paste0(tolower(dataset), "_sub")), sep = ""), 1L)
  if (is.null(row)) {
    # (no dataset yet: nothing to put a condition or an order on)
    if (is.na(value("dataset"))) .stop_said(.lf_no_dataset)
    row <- list(id = new_id(value("dataset")))
    for (k in names(keys)) row <- .put_key(row, keys[[k]], as_key(k), order)
    if (is.null(row$population) && !is.na(population)) row <- .put_key(row, "population", population, order)
    o$data <- .put_key(o$data %||% list(source = "dataset"), "data", row$id, "source")
    return(.o_put_data_items(o, c(items, list(row))))
  }
  at <- match(row$id, ids)
  was_id <- row$id
  # (a row named after its dataset takes the new one's name)
  if (moved("dataset")) {
    if (is.na(value("dataset"))) .stop_said(.lf_no_dataset)
    # (the row a set made, with the report, is named after both; its set may
    # have been changed since)
    of <- as.character(row$from)
    if (row$id %in% c(paste0(tolower(of), "_sub"), vapply(sets, function(s) .adata_default_name(of, s), ""))) {
      ids <- ids[-at]
      row$id <- new_id(value("dataset"))
    }
  }
  for (k in names(keys)) if (moved(k)) row <- .put_key(row, keys[[k]], as_key(k, row[[keys[[k]]]]), order)
  if (!identical(row$id, was_id)) o <- .o_data_renamed(o, was_id, row$id)
  items <- .o_data_items(o)
  items[[at]] <- row
  .o_put_data_items(o, items)
}
.lf_no_dataset <- "A listing reads a dataset: choose it first."
.lf_greyed <- "Greyed until a dataset is chosen."
# A data's new name where the report's other rows read it, and as the data the
# listing prints
.o_data_renamed <- function(o, from, to) {
  if (identical(as.character(unlist(o$data$data)), from)) o$data$data <- to
  items <- lapply(.o_data_items(o), function(a) {
    for (k in intersect(c("from", "subjects_in"), names(a))) if (identical(as.character(unlist(a[[k]])), from)) a[[k]] <- to
    a
  })
  o <- .o_put_data_items(o, items)
  .o_analyses_map(o, function(a) {
    if (identical(as.character(unlist(a$data)), from)) a$data <- to
    a
  })
}

# Its columns: a changed cell its one argument of its listing_col()
.listing_cols_onto <- function(cols, was, now, made) {
  if (is.data.frame(cols) || length(cols) != NROW(was)) return(made)
  # (other arguments of a column typed as YAML: the columns as written)
  more <- function(d) sort(as.character(stats::na.omit(d$more)))
  if (length(setdiff(more(now), more(was))) || (NROW(was) == NROW(now) && !identical(more(was), more(now)))) return(made)
  of <- function(d) {
    d$row <- seq_len(nrow(d))
    d
  }
  args <- .rows_changed(lapply(cols, function(cl) cl$args), of(was), of(now), lapply(made, function(cl) cl$args))
  lapply(args, function(a) tflspec::tfl_call("listing_col", a))
}

# A blank row after each record: its card, or none
.lf_blank_row_words <- "blank_row (a blank row after each record) is TRUE or FALSE."
.o_blank_rows <- function(content, value) {
  on <- toupper(value) %in% "TRUE"
  if (!on && !toupper(value) %in% c(NA, "FALSE")) .stop_said(.lf_blank_row_words)
  is_it <- vapply(content, function(it) identical(it$fn, "plan_blanks") && identical(it$args, list(where = "records")), NA)
  if (!on) return(content[!is_it])
  if (any(is_it)) return(content)
  append(content, list(tflspec::tfl_item("plan_blanks", list(where = "records"))),
         after = match("plan_listing", .content_fns(content)))
}
.lf_max_rows_words <- "Rows per page: a whole number of 1 or more."
# The rows of a page: that argument of its card
.o_max_rows <- function(content, n) {
  at <- match("plan_paginate_rows", .content_fns(content))
  v <- if (!is.na(n)) suppressWarnings(as.numeric(n))
  if (length(v) && (is.na(v) || v < 1 || v != round(v))) .stop_said(.lf_max_rows_words)
  if (is.na(at)) {
    if (is.null(v)) return(content)
    return(c(content, list(tflspec::tfl_item("plan_paginate_rows", list(max_rows = as.integer(v))))))
  }
  it <- content[[at]]
  it$args <- .put_key(it$args, "max_rows", if (length(v)) as.integer(v), "max_rows")
  if (length(it$args)) content[[at]] <- it else content[[at]] <- NULL
  content
}
