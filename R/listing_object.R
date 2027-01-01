# A listing's settings changed in its own SPEC object (tflplanner#1513): the
# rows of its form and of its columns' table (`listings`, `listing_cols`) are
# made from the object, and what changed in them goes into it -- a changed
# cell its one argument, everything else as it was.

# `rows` as the listing's rows of `sheet`, by what they change
.set_listing_rows <- function(x, sheet, output_id, rows) {
  was <- .listing_rows(x, output_id)
  rows <- .drop_blank_rows(as.data.frame(rows, stringsAsFactors = FALSE))
  rows$output_id <- rep(output_id, nrow(rows))
  now <- was
  now[[sheet]] <- .normalize_lf_sheet(rows, sheet)
  if (nrow(now$listings) > max(1L, nrow(was$listings))) .stop_said(.lf_one_row_words)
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
  named <- !all(is.na(c(was$listings$data, now$listings$data)))
  .spec_set_report(x, output_id, .o_put_listing(o, was, now, .listing_set(x, output_id), .study_rows(x, "populations")$population_id,
                                                if (named) .listing_subjects(x, output_id)))
}
# The data rows an edit made for a listing that prints a named data
# (.o_row_put()): `after` against `before`
.listing_rows_made <- function(before, after, output_id) {
  if (!any(!is.na(lf_rows(before, "listings", output_id)$data))) return(NULL)
  ids <- function(x) vapply(.o_data_items(x$spec$outputs[[output_id]]), .item_id, "")
  a <- ids(before)
  b <- ids(after)
  if (length(b) > length(a)) setdiff(b, a)
}
.lf_own_row_words <- "The listing has a data row of its own now: %s"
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
.lf_code_words <- "%s: the content is its own R code. Change the columns and the settings there."
.lf_tpl_words <- "%s: the listing's data and columns are the template's. Change them in the report's template arguments."

# The listing's row `l` as its form and its table show it: one that prints a
# named data of the report (`data`) with that data's own facts, which the
# view's row leaves out (its set: its own, else that of the subjects it keeps)
.named_data_shown <- function(x, output_id, l) {
  if (!nrow(l) || is.na(l$data[1L]) || !is.null(.tpl_of(x, output_id))) return(l)
  a <- tflspec::.listing_row(x$spec$outputs[[output_id]])
  if (is.null(a)) return(l)
  one <- function(v) if (length(v)) as.character(v)[1L] else NA_character_
  l$dataset[1L] <- one(unlist(a$from))
  subjects <- .listing_subjects(x, output_id)
  items <- .o_data_items(x$spec$outputs[[output_id]])
  s <- match(subjects[a$id], vapply(items, .item_id, ""))
  l$population_id[1L] <- one(unlist(a$population %||% if (!is.na(s)) items[[s]]$population))
  # (a condition that has no R text of its own is not shown; it is not
  # changed either, as the same empty cell comes back)
  l$where[1L] <- if (is.null(a$where)) NA_character_ else one(tryCatch(.where_value_r(a$where), error = function(e) NULL))
  l$sort[1L] <- if (length(a$arrange)) paste(vapply(a$arrange, as.character, ""), collapse = " | ") else NA_character_
  .normalize_lf_sheet(l, "listings")
}
# The subjects each data row of a report keeps, by its name
.listing_subjects <- function(x, output_id) {
  ad <- .adata_rows(x, output_id)
  stats::setNames(.adata_subjects(ad), ad$data_id)
}
# The R added after the keys of the row a listing prints (its `then`; in pieces:
# as tflspec reads them, one a line): "" when it has none
.listing_then <- function(x, output_id) {
  v <- tflspec::.listing_row(x$spec$outputs[[output_id]])$then
  paste(unlist(lapply(v, as.character)), collapse = "\n")
}
# Does `code` go on from the row's data as the program writes it, `data |>` before
# it?  R's own reading says so (`data$X`, `1 + 1` and `function(d) d` are calls
# too, and no step); an assignment reads, and is none
.is_then_step <- function(code) {
  # safe: what R does not read is no step; the caller says it
  read <- function(text) tryCatch(parse(text = text, keep.source = FALSE), error = function(e) NULL)
  e <- read(code)
  length(e) == 1L && length(read(paste0("data |>\n  ", code))) == 1L &&
    !(is.call(e[[1L]]) && as.character(e[[1L]])[1L] %in% c("<-", "<<-", "="))
}
# ... changed: one step more of the row's pipe
.set_listing_then <- function(x, output_id, code) {
  if (!is.null(.tpl_of(x, output_id))) .stop_said(.lf_tpl_words, output_id)
  o <- x$spec$outputs[[output_id]]
  row <- tflspec::.listing_row(o)
  if (is.null(row)) .stop_said(.lf_no_dataset)
  if (nzchar(code) && !.is_then_step(code)) .stop_said(.lf_then_words)
  r <- .o_row_put(o, row$id, function(a) .put_key(a, "then", if (nzchar(code)) tflspec::tfl_r(code), c(names(a), "then")),
                  .listing_subjects(x, output_id))
  o <- r$o
  o$data$data <- r$id
  .spec_set_report(x, output_id, o)
}
.lf_then_words <- "One step that goes on from the row's data, with no assignment: dplyr::mutate(X = 1)."
# The form's changed fields (`values`, a list by the row's columns, and `then`)
# written
.set_listing_form <- function(x, output_id, values) {
  if (!is.null(values$then)) {
    code <- trimws(values$then)
    values$then <- NULL
    if (length(values)) x <- .set_listing_form(x, output_id, values)
    return(.set_listing_then(x, output_id, code))
  }
  was <- .listing_rows(x, output_id)
  now <- was
  if (!nrow(now$listings)) now$listings[1L, ] <- NA
  now$listings[names(values)] <- values
  now$listings$output_id <- output_id
  now$listings <- .normalize_lf_sheet(now$listings, "listings")
  .set_listing(x, output_id, was, now)
}

# Report `o`, a listing, with its rows `was` changed to `now`.  `population`:
# the set of a data row made new; `sets`: the study's; `subjects`: whose
# subjects each data row keeps (.listing_subjects(); only for a listing that
# prints a named data)
.o_put_listing <- function(o, was, now, population = NA_character_, sets = character(), subjects = NULL) {
  cell <- function(d, k) if (NROW(d) && k %in% names(d)) as.character(d[[k]][1L]) else NA_character_
  a <- was$listings
  b <- now$listings
  # (a row that names its data has no dataset or set beside it: not cleared)
  named <- !is.na(cell(b, "data"))
  moved <- function(k) {
    !identical(cell(a, k), cell(b, k)) && !(named && k %in% c("dataset", "population_id") && is.na(cell(b, k)))
  }
  # (the cards the sheet cannot say are shown there, not changed)
  if (moved("content_more")) .stop_said(.lf_more_words)
  # its data: which row it prints, and that row's own keys
  if (moved("data")) o$data <- .put_key(o$data %||% list(source = "dataset"), "data", .na_null(cell(b, "data")), "source")
  if (any(vapply(c("dataset", "population_id", "where", "sort"), moved, NA))) {
    o <- .o_put_listing_data(o, moved, function(k) cell(b, k), population, sets, subjects)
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
.o_put_listing_data <- function(o, moved, value, population, sets = character(), subjects = NULL) {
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
  was_id <- row$id
  # (a row named after its dataset takes the new one's name)
  if (moved("dataset")) {
    if (is.na(value("dataset"))) .stop_said(.lf_no_dataset)
    # (the row a set made, with the report, is named after both; its set may
    # have been changed since)
    of <- as.character(row$from)
    if (row$id %in% c(paste0(tolower(of), "_sub"), vapply(sets, function(s) .adata_default_name(of, s), ""))) {
      ids <- setdiff(ids, row$id)
      row$id <- new_id(value("dataset"))
    }
  }
  edit <- Filter(moved, names(keys))
  # (the set of the subjects it keeps is on their row: changed there, when the
  # row is the only one to keep them and no other reads it; a row has no set of
  # its own beside another's subjects)
  subj <- unname(subjects[was_id])
  keeps <- NULL
  if ("population_id" %in% edit && is.null(row$population) && length(subj) && !is.na(subj)) {
    r <- .o_row_put(o, subj, function(a) .put_key(a, "population", as_key("population_id"), order), subjects,
                    by = if (!.o_row_read(o, was_id, subjects)) was_id)
    o <- r$o
    edit <- setdiff(edit, "population_id")
    if (!identical(r$id, subj)) keeps <- r$id
    if (!length(edit) && is.null(keeps)) return(o)
  }
  r <- .o_row_put(o, was_id, function(a) {
    for (k in edit) a <- .put_key(a, keys[[k]], as_key(k, a[[keys[[k]]]]), order)
    if ("population_id" %in% edit) a$subjects_in <- NULL
    if (!is.null(keeps)) a <- .put_key(a, "subjects_in", keeps, order)
    a
  }, subjects)
  o <- r$o
  if (!identical(r$id, was_id)) {
    o$data$data <- r$id
  } else if (!identical(row$id, was_id)) o <- .o_data_renamed(o, was_id, row$id)
  o
}
# Data row `id` of `o` changed by `f`: in its place when only the listing that
# prints it (or its data row `by`) reads it; else a copy of it, changed, below
# it, so that what else reads it stays.  list(o, id of the row changed).  With
# no `subjects`, always in its place
.o_row_put <- function(o, id, f, subjects = NULL, by = NULL) {
  items <- .o_data_items(o)
  ids <- vapply(items, .item_id, "")
  at <- match(id, ids)
  row <- f(items[[at]])
  if (is.null(subjects) || !.o_row_read(o, id, subjects, by)) {
    items[[at]] <- row
  } else {
    row$id <- utils::tail(make.unique(c(ids, paste0(id, "_lst")), sep = ""), 1L)
    items <- append(items, list(row), at)
  }
  list(o = .o_put_data_items(o, items), id = row$id)
}
# Does anything of `o` read its data row `id`, but the listing's own `data:`
# and row `by`?  Any key that names it -- another row's, an analysis', a
# card's --, and R code with its name in it
.o_row_read <- function(o, id, subjects, by = NULL) {
  if (id %in% subjects[!names(subjects) %in% c(id, by)]) return(TRUE)
  word <- paste0("(^|[^A-Za-z0-9_.])", gsub(".", "[.]", id, fixed = TRUE), "($|[^A-Za-z0-9_.])")
  names_it <- function(v, code = FALSE) {
    if (is.list(v)) {
      k <- names(v) %||% rep("", length(v))
      return(any(vapply(seq_along(v), function(i) names_it(v[[i]], k[i] == "code"), NA)))
    }
    if (code || inherits(v, "tfl_r")) return(any(grepl(word, as.character(v))))
    is.character(v) && id %in% v
  }
  # (only a row below it reads it: `from: adae` on the row `adae` itself, or
  # above it, is the dataset)
  rows <- .o_data_items(o)
  rows <- rows[seq_along(rows) > match(id, vapply(rows, .item_id, ""))]
  rows <- lapply(rows, function(a) a[setdiff(names(a), c("id", if (identical(.item_id(a), by)) "subjects_in"))])
  o$ard$analysis_data <- NULL
  if (.o_data_rows_in_data(o)) o$data <- NULL
  if (is.list(o$data)) o$data$data <- NULL
  names_it(list(rows, unclass(o)[setdiff(names(o), c("id", "label"))]))
}
.lf_no_dataset <- "A listing reads a dataset: choose it first."
.lf_greyed <- "Greyed until a dataset is chosen."
# A data's new name on its row, where the report's other rows read it, and as
# the data the listing prints
.o_data_renamed <- function(o, from, to) {
  if (identical(as.character(unlist(o$data$data)), from)) o$data$data <- to
  items <- lapply(.o_data_items(o), function(a) {
    if (identical(.item_id(a), from)) a$id <- to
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
