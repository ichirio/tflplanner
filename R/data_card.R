# The data step of a template report: one card a data row (3-6-6, canon
# 12-20; RULES f0be4bd, bbe4d18).  Every field is drawn from tflspec's
# definitions of a data: row's keys (tfl_arg_defs(fn = "data")) by its
# input form and type (arg_field()), above or in the fold by its tier; no
# key has code of its own -- `id` alone is the row's identity.
#
#   .dcard_rows(tpl, own)          the rows drawn: the template's, then the
#                                  report's own
#   .dcard_ui(rows, defs, ...)     the cards and the "Add a data row" button
#   .dcard_set(own, row, key, v)   the report's data: with one key written
#   .dcard_add(own, rows)          ... with a new row
#   .dcard_drop(own, id)           ... with the report's entry of a row out
#
# A template report's own `data:` holds only what differs from its
# template (tflspec's tfl_template_resolve() merges it by id, key by key,
# `!unset` taking a key out) and the rows it adds.  So a template row's
# field shows the template's value as its hint and the report's value
# over it as its value; a field emptied writes nothing, and the template's
# value is the row's again.

# The definitions of a data row's keys (NULL: a tflspec without them)
.dcard_defs <- function() .arg_defs(fn = "data")

# ... as builder_card_read()'s schema
.dcard_schema <- function(defs) {
  list(args = stats::setNames(lapply(defs$name, function(n) .arg_def(defs, n)), defs$name))
}

# a data row: a map with one id
.dcard_is_row <- function(r) {
  is.list(r) && !is.object(r) && !is.null(names(r)) && length(r[["id"]]) == 1L &&
    !is.na(as.character(unlist(r[["id"]]))[1L])
}
.dcard_id <- function(r) as.character(unlist(r[["id"]]))[1L]
# the name row `r` (.dcard_rows()'s) has in the report: its id, or the one
# the report gives a template's row (`new_id:`, 3-6-6-2)
.dcard_name <- function(r) {
  n <- if (!is.null(r$tpl)) as.character(unlist(r$over[["new_id"]]))[1L]
  if (length(n) && !is.na(n) && nzchar(trimws(n))) trimws(n) else r$id
}

# a report's data: that is rows (a list, not a map): NULL and none too
.dcard_is_rows <- function(own) is.null(own) || (is.list(own) && !is.object(own) && is.null(names(own)))

# a listing's `data:` as its model holds it: the map of the one data row it
# prints, `{source: dataset, data: <id>}` -- the rows are its ARD's analysis_data
.dcard_is_print_map <- function(d) {
  is.list(d) && !is.object(d) && !is.null(names(d)) && all(names(d) %in% c("source", "data")) &&
    identical(as.character(unlist(d[["source"]])), "dataset")
}

# A report's own data rows where its model keeps them -- its data: list and
# its ARD's analysis_data (tflspec's reader puts a table's data: list
# there, as its .data_rows() reads both; a listing's rows are there alone,
# its data: the map of the row it prints); NULL for a report whose data: is
# any other map (the steps, a figure's data map), which has no rows
.dcard_own <- function(o) {
  d <- o[["data"]]
  ad <- o[["ard"]][["analysis_data"]]
  ad <- if (is.list(ad) && !is.object(ad) && is.null(names(ad))) ad
  if (.dcard_is_print_map(d)) return(.dcard_once(ad %||% list()))
  if (!.dcard_is_rows(d)) return(NULL)
  .dcard_once(c(d, ad) %||% list())
}

# entries once: a row by its id (the first), another entry as written
# (a model that keeps the rows in both places gives each once)
.dcard_once <- function(x) {
  ids <- vapply(x, function(r) if (.dcard_is_row(r)) .dcard_id(r) else NA_character_, "")
  x[ifelse(is.na(ids), !duplicated(x), !duplicated(ids))]
}

# ... and put there: written as the file says them (data:) and read back,
# so that tflspec's reader places them as it does when the study opens
.dcard_put <- function(o, rows) {
  o <- .dcard_put_rows(o, rows)
  f <- tempfile("tflplanner-dcard", fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  tflspec::tfl_write_output(o, f)
  tflspec::tfl_read_output(f)
}
# (... the rows as its data: list, out of its ARD's analysis_data)
.dcard_put_rows <- function(o, rows) {
  o$data <- if (length(rows)) rows
  if (is.list(o$ard)) {
    o$ard$analysis_data <- NULL
    if (!length(o$ard)) o$ard <- NULL
  }
  o
}

# The template's rows as it gives them to report `o` (in `study`): the
# rows tflspec resolves for the report with no data: rows of its own (its
# template and arguments alone; its `extends:` chain folded, the
# "{param}"s filled).  A field the resolution leaves empty, or a row it
# cannot resolve, keeps the text the template writes (`raw`: its rows as
# .tpl_data_def_rows() reads them).  But a "{name}" that is none of the
# template's arguments (`params`, their names; NULL: not asked) is a name
# inside its definition, no word of the screen: that field is blank.
.dcard_tpl <- function(o, study, raw = NULL, params = NULL) {
  # (one that writes none is that report as it is)
  bare <- if (is.null(o$data) && !length(o$ard$analysis_data)) o else .dcard_put_rows(o, NULL)
  res <- Filter(.dcard_is_row, .dcard_own(.tpl_resolve_kept(bare, study)) %||% list())
  raw <- Filter(.dcard_is_row, raw %||% list())
  # (each row keeps the template's text of it: attribute "raw")
  if (!length(res)) return(lapply(raw, function(r) structure(r, raw = r)))
  rid <- vapply(raw, .dcard_id, "")
  lapply(res, function(r) {
    k <- match(.dcard_id(r), rid)
    if (is.na(k)) return(r)
    for (key in names(raw[[k]])) {
      if (.dcard_empty(r[[key]]) && !.dcard_inner(raw[[k]][[key]], params)) r[key] <- list(raw[[k]][[key]])
    }
    structure(r, raw = raw[[k]])
  })
}
.dcard_inner <- function(v, params) {
  !is.null(params) && length(v) == 1L && !.dcard_filled(v) && is.character(v) &&
    !gsub("[{}]", "", v) %in% params
}
.dcard_empty <- function(v) is.null(v) || !length(v) || (is.character(v) && !any(nzchar(v)))

# the place of the report's entry of row `id` in its data: (NA: none)
.dcard_at <- function(own, id) {
  ids <- vapply(own, function(r) if (.dcard_is_row(r)) .dcard_id(r) else NA_character_, "")
  match(id, ids)
}

# The rows the step draws, in the order the report runs them: the
# template's rows, then the rows the report adds (its entries of an id no
# template row has).  Each a list: `cid` the card's id (by place), `id`,
# `tpl` the template's row (NULL: one the report added), `over` the
# report's entry of that id (NULL: none), `tpl_ids` the template's rows'.
# Attribute "kept": the report's entries that are no row (`!unset {id:
# x}` ...), kept as written.
.dcard_rows <- function(tpl, own) {
  tpl <- .dcard_once(Filter(.dcard_is_row, tpl %||% list()))
  own <- if (.dcard_is_rows(own)) .dcard_once(own %||% list()) else list()
  tid <- vapply(tpl, .dcard_id, "")
  mine <- Filter(.dcard_is_row, own)
  oid <- vapply(mine, .dcard_id, "")
  rows <- c(
    lapply(seq_along(tpl), function(i) {
      k <- match(tid[i], oid)
      list(id = tid[i], tpl = tpl[[i]], over = if (!is.na(k)) mine[[k]], raw = attr(tpl[[i]], "raw"))
    }),
    lapply(which(!oid %in% tid), function(k) list(id = oid[k], tpl = NULL, over = mine[[k]])))
  # (what the template writes that names a row the report renames reads the
  # new name, as tflspec resolves it: spec tflspec 1-10-17-3)
  now <- vapply(rows, .dcard_name, "")
  ren <- which(now != vapply(rows, function(r) r$id, ""))
  for (i in seq_along(rows)) {
    rows[[i]]$cid <- paste0("tpl_dc", i)
    rows[[i]]$tpl_ids <- tid
    k <- setdiff(names(rows[[i]]$tpl), c("id", "label"))
    for (n in if (length(k)) ren) rows[[i]]$tpl[k] <- lapply(rows[[i]]$tpl[k], .dcard_follow, tid[n], now[n])
  }
  attr(rows, "kept") <- Filter(Negate(.dcard_is_row), own)
  rows
}

# a template's value with row `was` named `now`: a whole text that is the
# name, alone or in a list (an R text stays)
.dcard_follow <- function(v, was, now) {
  if (is.list(v) && !is.object(v)) {
    v[] <- lapply(v, .dcard_follow, was, now)
  } else if (is.character(v) && !is.object(v)) {
    v[!is.na(v) & v == was] <- now
  }
  v
}

# a row's value of a key as the report runs it: the report's over the
# template's (`!unset`: none)
.dcard_value <- function(r, key) {
  v <- if (!is.null(r$over) && key %in% names(r$over)) r$over[[key]] else r$tpl[[key]]
  if (.is_unset(v)) NULL else v
}

# The keys a report's row adds to the template's instead of writing over them
# (tflspec 1-10-17-4, -5), as tflspec names them
.dcard_both_keys <- function() {
  as.character(get0(".row_both_keys", envir = asNamespace("tflspec"), inherits = FALSE))
}
# Whether a template's row gives a value here: not a whole "{name}" that
# stayed as it is (nothing given for it, so nothing runs)
.dcard_filled <- function(v) {
  length(v) && !.is_unset(v) && !(is.character(v) && length(v) == 1L && grepl("^[{][A-Za-z0-9_.]+[}]$", v))
}
# What the template's own condition or R code does beside the report's (spec
# 3-6-6-4), for the line under its field; NULL: the report adds none here, or
# the template has none
.dcard_both_say <- function(k, r, lang = "en") {
  if (!k %in% .dcard_both_keys() || is.null(r$over[[k]]) || .is_unset(r$over[[k]]) || !.dcard_filled(r$tpl[[k]])) {
    return(NULL)
  }
  say <- if (identical(k, "where")) tr("The template's own condition applies too: %s", lang) else
    tr("The template's own R code runs after it: %s", lang)
  sprintf(say, .dcard_text(r$tpl[[k]]))
}

# a value as one line of text (a template's value shown as a field's hint,
# a "{param}" as it is)
.dcard_text <- function(v) {
  if (is.null(v)) return(NULL)
  if (.is_unset(v)) return("!unset")
  if (is.atomic(v)) return(paste(as.character(v), collapse = ", "))
  if (is.list(v) && is.null(names(v)) && all(vapply(v, function(x) is.atomic(x) && length(x) == 1L, NA))) {
    return(paste(vapply(v, as.character, ""), collapse = ", "))
  }
  as.character(jsonlite::toJSON(v, auto_unbox = TRUE))
}

# one text of a definition's cell (NULL: none)
.dcard_one <- function(x) {
  if (length(x) == 1L && !is.na(x) && nzchar(as.character(x))) as.character(x)
}

# two values the same setting (an R text and a plain text of the same
# words alike)
.dcard_same <- function(a, b) {
  if (is.null(a) || is.null(b)) return(is.null(a) && is.null(b))
  if (.is_unset(a) || .is_unset(b)) return(.is_unset(a) && .is_unset(b))
  ua <- unlist(a)
  ub <- unlist(b)
  # (entries with no name have none)
  nm <- function(x) if (any(nzchar(names(x) %||% ""))) names(x)
  identical(as.character(ua), as.character(ub)) && identical(nm(ua), nm(ub))
}

# ---- a key the model holds as ONE text and its table draws as a map --------
# `derive:` (and `levels:`) are one text of pieces `NAME = R` joined by " | "
# in the model (tflspec's reader); the table draws a map, a row a name.  The
# text is split once, here, on the way in: its pieces by tflspec's
# .split_bar(), each piece by R's own reader (parse() of `list(<piece>)`),
# never by commas or patterns.  What does not read so -- a text that does
# not parse, a name twice, a piece with no name -- is shown whole, as it is
# (the table's one row with no name), and is never written back changed.

# the keys whose table is a map (tfl_arg_defs(fn = "data")'s map<K,V>) and
# the model holds as one text: `derive` and `levels` are split into their
# entries; `join` (`join(data, X = Y, by = ...)`, a call the table's flat map
# cannot hold) is shown whole
.dcard_map_keys <- function() c("derive", "levels", "join")

# piece `NAME = <R>` as list(name =, value =): the name as R reads it, the
# value as it was written; NULL when it is not one
.dcard_piece <- function(piece) {
  ex <- tryCatch(parse(text = paste0("list(", piece, ")"), keep.source = TRUE), error = function(e) NULL)
  if (length(ex) != 1L || !is.call(ex[[1L]]) || length(ex[[1L]]) != 2L) return(NULL)
  name <- names(ex[[1L]])[2L]
  if (is.null(name) || is.na(name) || !nzchar(name)) return(NULL)
  pd <- utils::getParseData(ex)
  top <- pd$id[pd$parent == 0L]
  eq <- pd[pd$token == "EQ_SUB" & pd$parent %in% top, ]
  if (nrow(eq) != 1L) return(NULL)
  val <- pd[pd$token == "expr" & pd$parent %in% top &
              (pd$line1 > eq$line1 | (pd$line1 == eq$line1 & pd$col1 > eq$col1)), ]
  if (nrow(val) != 1L) return(NULL)
  list(name = name, value = utils::getParseText(pd, val$id))
}
# a name as R writes it in `NAME = <R>`: bare, or in backticks
.dcard_name_r <- function(n) paste(deparse(as.name(n), backtick = TRUE), collapse = "")

# a text's pieces as a map name -> value text (NULL: it is not such a text)
.dcard_pieces <- function(x) {
  pieces <- lapply(tflspec::.split_bar(x), .dcard_piece)
  nm <- vapply(pieces, function(p) p$name %||% NA_character_, "")
  if (!length(pieces) || anyNA(nm) || anyDuplicated(nm)) return(NULL)
  stats::setNames(lapply(pieces, `[[`, "value"), nm)
}

# a plain list of levels, `c("M", "F")` or one text: its values (NULL: other R)
.dcard_levels_of <- function(txt) {
  e <- tryCatch(str2lang(txt), error = function(e) NULL)
  if (is.character(e) && length(e) == 1L) {
    as.list(e)
  } else if (is.call(e) && identical(e[[1L]], as.name("c")) && is.null(names(e)) && length(e) > 1L &&
             all(vapply(as.list(e)[-1L], is.character, NA))) {
    as.list(vapply(as.list(e)[-1L], identity, ""))
  }
}

# The model's value of `key` as its table draws it: derive: a map of the
# columns to their R (values `tfl_r`), levels: of the variables to their
# values; a text that is not split as one entry with no name (the table's
# one row with no name); any other value as it is
.dcard_shown <- function(key, v) {
  if (!key %in% .dcard_map_keys() || !is.character(v) || is.object(v) || length(v) != 1L ||
      !is.null(names(v)) || is.na(v)) {
    return(v)
  }
  if (!nzchar(trimws(v))) return(v)
  # (shown whole: one row with no name, its text as R source, which the table
  # draws without quotes)
  whole <- list(tflspec::tfl_r(v))
  names(whole) <- ""
  if (identical(key, "join")) return(whole)
  p <- .dcard_pieces(v)
  if (is.null(p)) return(whole)
  if (identical(key, "levels")) {
    p <- lapply(p, .dcard_levels_of)
    return(if (any(vapply(p, is.null, NA))) whole else p)
  }
  lapply(p, tflspec::tfl_r)
}

# ... and the table's map as the model's one text (a value that is no map
# as it is): the names as R needs them, the pieces in order
.dcard_text_of <- function(key, v) {
  if (!key %in% c("derive", "levels") || !is.list(v) || is.object(v) || is.null(names(v)) || !all(nzchar(names(v)))) {
    return(v)
  }
  val <- vapply(v, function(x) {
    if (identical(key, "levels") && !inherits(x, "tfl_r")) {
      return(paste(deparse(as.character(unlist(x))), collapse = ""))
    }
    as.character(unlist(unclass(x)))[1L]
  }, "")
  paste(sprintf("%s = %s", vapply(names(v), .dcard_name_r, ""), val), collapse = " | ")
}

# The report's data: with key `key` of row `row` (.dcard_rows()'s) set to
# `v` -- NULL: taken out (a template row's: the template's value again);
# `!unset`: the template's value taken out.  On a template row only what
# differs from the template is written, and an entry left with its id
# alone goes; its `id` finds the template's row, so another name typed
# there is its `new_id:` (3-6-6-2).  NULL when nothing changes.
.dcard_set <- function(own, row, key, v) {
  own <- if (.dcard_is_rows(own)) own %||% list() else return(NULL)
  tpl <- !is.null(row$tpl)
  if (tpl && identical(key, "id")) {
    key <- "new_id"
    if (is.character(v) && (!nzchar(trimws(paste(v, collapse = ""))) || identical(trimws(v), row$id))) v <- NULL
  }
  # (an empty value is none)
  if (!is.null(v) && !length(v)) v <- NULL
  # ("(none)" over nothing, or in a row of the report's own: no key)
  if (.is_unset(v) && (!tpl || is.null(row$tpl[[key]]))) v <- NULL
  if (tpl && !is.null(v) && !.is_unset(v) && .dcard_same(v, .dcard_shown(key, row$tpl[[key]]))) v <- NULL
  k <- .dcard_at(own, row$id)
  e <- if (is.na(k)) list(id = row$id) else own[[k]]
  # (the table's map and the model's text are the same setting when it reads the same)
  if (.dcard_same(.dcard_shown(key, e[[key]]), v)) return(NULL)
  e[key] <- list(.dcard_text_of(key, v))
  if (is.null(v)) e[[key]] <- NULL
  if (tpl && !length(setdiff(names(e), "id"))) {
    return(if (is.na(k)) NULL else own[-k])
  }
  if (!is.na(k)) {
    own[[k]] <- e
    return(own)
  }
  # (a template row's new entry: before the rows the report adds)
  added <- vapply(own, function(r) .dcard_is_row(r) && !.dcard_id(r) %in% row$tpl_ids, NA)
  at <- which(added)[1L]
  if (is.na(at)) c(own, list(e)) else append(own, list(e), after = at - 1L)
}

# the report's data: with a row added: an id no row has (data1, data2, ...)
# and nothing else
.dcard_add <- function(own, rows) {
  own <- if (.dcard_is_rows(own)) own %||% list() else return(NULL)
  ids <- vapply(rows, function(r) c(r$id, .dcard_name(r)), c("", ""))
  k <- 1L
  while (paste0("data", k) %in% ids) k <- k + 1L
  c(own, list(list(id = paste0("data", k))))
}

# ... with the report's entry of row `id` taken out (a row it added: gone;
# a template row: the template's again); NULL when it has none
.dcard_drop <- function(own, id) {
  if (!.dcard_is_rows(own)) return(NULL)
  k <- .dcard_at(own %||% list(), id)
  if (is.na(k)) NULL else own[-k]
}

# Where the values of a report of `template` are written, by tflspec's record
# of the definition (.tpl_def(): `from`, `chain`, `files`).  A file under
# the study's folder by its path there; a definition the study has no copy
# of by its series and name.  Each NULL where the record says nothing:
# `row(part, id)` a data or analysis row's, `arg(a, key)` an argument's
# (`key`: "defaults" its value, "params" its declaration), `report(id)` the
# report's own file, `study(f)` a file of the study's spec folder
.written_in <- function(study, template) {
  ns <- function(f) get0(f, envir = asNamespace("tflspec"), inherits = FALSE)
  f <- ns(".tpl_def")
  def <- if (is.function(f)) tryCatch(f(template, study$dir), error = function(e) NULL)
  under <- function(x) .written_under(study, x)
  series <- sub("/.*$", "", template)
  of <- function(name) {
    if (length(name) != 1L || is.na(name)) return(NULL)
    file <- attr(def, "files")[match(name, attr(def, "chain"))]
    if (!length(file) || is.na(file)) return(NULL)
    under(file) %||% paste0(series, "/", name)
  }
  from <- function(key, id) {
    x <- attr(def, "from")[[key]]
    if (id %in% names(x)) of(unname(x[id]))
  }
  spec <- function(...) {
    d <- ns(".spec_dir")
    file <- if (is.function(d) && length(study$dir)) file.path(d(study$dir), ...)
    if (length(file) && file.exists(file)) under(file)
  }
  list(row = from, arg = function(a, key = "defaults") from(key, a),
       report = function(id) spec("outputs", paste0(id, ".yml")), study = spec)
}
# A file's path under the study's folder; NULL when it is not there
.written_under <- function(study, file) {
  full <- function(x) normalizePath(x, winslash = "/", mustWork = FALSE)
  root <- if (length(study$dir)) paste0(full(study$dir), "/")
  file <- full(file)
  if (length(root) && startsWith(file, root)) substring(file, nchar(root) + 1L)
}
# ... said, for a badge's title
.written_say <- function(file, lang = "en") if (length(file)) sprintf(tr("Written in %s", lang), file)

# The keys other fields depend on -- those a definition's choices read
# (from_args(<key>)) or its only_with names: an edit of one draws the cards
# again (the choices, the fields shown)
.dcard_drives <- function(defs) {
  ch <- paste(unlist(defs$choices), collapse = " ")
  m <- regmatches(ch, gregexpr("from_args\\(([^()]*)\\)", ch))[[1L]]
  a <- trimws(unlist(strsplit(sub("^from_args\\((.*)\\)$", "\\1", m), ",", fixed = TRUE)))
  unique(c(a, as.character(unlist(defs$only_with))))
}

# an id a row of the report's own may take: one name, no other row's
.dcard_id_ok <- function(v, others) {
  is.character(v) && length(v) == 1L && !is.na(v) && nzchar(trimws(v)) && !trimws(v) %in% others
}

# The kinds of data rows the definitions say (their `rows`: each field's
# kind of row, `all` a field of every row) -- character() for definitions
# without it
.dcard_kinds <- function(defs) {
  if (!"rows" %in% names(defs)) return(character())
  setdiff(unique(stats::na.omit(as.character(defs$rows))), c("all", ""))
}
# ... a field's (NA: every row's)
.dcard_kind_of <- function(defs, k) {
  v <- as.character(unlist(.arg_def(defs, k)$rows))[1L]
  if (length(v) && !is.na(v) && nzchar(v) && !identical(v, "all")) v else NA_character_
}

# The kind of row `i` the report added (NA: definitions without kinds):
# `fresh`, the kind it was added as in this session; else the kind of the
# fields it sets, when they say one; else a row another row names by a
# field that picks a row (objects(data)) is of the kind that field's row is
# not; else the kind of the rows that name others.  Nothing is saved for it.
.dcard_kind <- function(rows, i, defs, fresh = NULL) {
  kinds <- .dcard_kinds(defs)
  if (!length(kinds)) return(NA_character_)
  if (length(fresh) == 1L && fresh %in% kinds) return(fresh)
  r <- rows[[i]]
  set <- setdiff(names(Filter(function(k) !is.null(.dcard_value(r, k)),
                              stats::setNames(nm = names(r$over)))), "id")
  k <- intersect(unique(vapply(set, function(x) .dcard_kind_of(defs, x), "")), kinds)
  if (length(k) == 1L) return(k)
  namers <- defs$name[vapply(defs$name, function(f) {
    !is.na(.dcard_kind_of(defs, f)) &&
      any(grepl("objects(data)", unlist(.arg_def(defs, f)$choices), fixed = TRUE))
  }, NA)]
  for (f in namers) {
    by <- vapply(rows[-i], function(x) as.character(unlist(.dcard_value(x, f)))[1L] %||% NA_character_, "")
    other <- setdiff(kinds, .dcard_kind_of(defs, f))
    if (.dcard_name(r) %in% by && length(other) == 1L) return(other)
  }
  if (length(namers)) .dcard_kind_of(defs, namers[[1L]]) else kinds[[1L]]
}

# a template field's value that is one "{param}" of an argument the
# template's cards draw (`drawn`): that argument's name, else NULL
.dcard_param_of <- function(raw, drawn) {
  x <- as.character(unlist(raw))
  if (length(x) != 1L || is.na(x)) return(NULL)
  m <- regmatches(x, regexec("^[{]([A-Za-z][A-Za-z0-9_.]*)[}]$", x))[[1L]]
  if (length(m) == 2L && m[[2L]] %in% drawn) m[[2L]]
}

# What the choices of row `i`'s fields are made from (.choice_values()'s
# ctx): the study's datasets and populations, the rows above it
# (objects(data)), the columns of a dataset or of a row (by the dataset it
# reads, row by row; `cols(dataset)` its columns), and the row's values
# (`fill`: a "{param}" value filled, .tpl_fill_one()).
.dcard_sources <- function(rows, i, datasets = character(), populations = character(),
                           cols = function(ds) NULL, fill = function(x) x) {
  ids <- vapply(rows, .dcard_name, "")
  was <- vapply(rows, function(r) r$id, "")
  from_of <- function(what) {
    for (n in seq_along(rows)) {
      # (a template's row still named by the id it had)
      k <- match(what, ids, nomatch = match(what, was))
      if (is.na(k)) break
      f <- fill(.dcard_value(rows[[k]], "from"))
      if (is.null(f) || is.na(f) || identical(f, what)) return(NULL)
      what <- f
    }
    what
  }
  args <- lapply(stats::setNames(nm = unique(c(names(rows[[i]]$tpl), names(rows[[i]]$over)))),
                 function(k) .dcard_value(rows[[i]], k))
  if (!is.null(args$from)) args$from <- fill(args$from)
  list(study_data = datasets, populations = populations,
       objects = list(data = ids[seq_len(i - 1L)]),
       vars = function(what) {
         ds <- if (!is.null(what)) from_of(what)
         if (!is.null(ds) && !is.na(ds)) cols(ds)
       },
       args = Filter(Negate(is.null), args))
}

# What a blank key is by its definition (tfl_arg_defs()'s `default`, of
# kind "value"), as text; NULL when it gives none, or reads it from the
# study or a series (said by the field's own help)
.def_blank <- function(d) {
  if (!identical(as.character(d$default_kind)[1L], "value")) return(NULL)
  v <- d[["default"]]
  if (inherits(v, "tfl_tagged")) v <- v$value
  if (is.list(v) && !is.object(v) && length(v) == 1L) v <- v[[1L]]
  if (!is.atomic(v) || !length(v) || anyNA(v)) return(NULL)
  .dcard_text(v)
}

# The kind of a template's row: as tflspec's map of it says, else by its
# `population` (a subject-level row's alone); NA for definitions without kinds
.dcard_tpl_kind <- function(r, defs) {
  kinds <- .dcard_kinds(defs)
  k <- attr(r$raw, "kind") %||% if (.dcard_empty(r$tpl$population)) "records" else "subject"
  if (length(k) == 1L && k %in% kinds) k else NA_character_
}

# Where each of the step's arguments (`here`, their names) is put in: the
# first field, in the rows' and the definitions' order, whose text reads
# it (attribute "params" of the row's `raw`).  A list by card id of lists
# by key; an argument no field reads is in none (spec 3-6-6-1).
.dcard_places <- function(rows, defs, here = character()) {
  out <- list()
  for (r in rows) {
    pa <- attr(r$raw, "params")
    for (k in intersect(defs$name, names(pa))) {
      a <- setdiff(intersect(pa[[k]], here), unlist(out, use.names = FALSE))
      if (length(a)) out[[r$cid]][[k]] <- a
    }
  }
  out
}

# One row's card: its fields by the definitions (`defs`, a row each key;
# a key that needs another, `only_with`, only when that one has a value),
# those of its kind (`kind`, NA: every field) and any it has.  The same for
# a template's row and one the report added (canon 12-20, spec 3-6-6-3):
# the definitions' order, the required and key fields above, the rest in
# the fold, those of them set named above it.  A template row's field: the
# template's value its hint, the report's its value; no remove.  `places`: this row's of .dcard_places(), the arguments put in
# its fields; `param_ui(a, label)`: an argument's field, `label` the data
# field's (NULL: the argument's own).  A template row's `id` is its name in
# the report: another one typed is its `new_id:`, which has no field of its
# own (3-6-6-2).  A field that is one "{param}" is
# that argument's field; one that reads them in a longer text is its name
# and theirs under it, with no box for the text (the template's own words
# round them, a computed "{name}"), until the report writes over it.  An argument put in elsewhere (`drawn`) is named with its
# value.  `ask`: the required arguments still empty, never in the fold.
# `sources`: .dcard_sources().
.dcard_card <- function(r, defs, sources, lang = "en", template = NULL, drawn = character(),
                        kind = NA_character_, places = list(), param_ui = NULL, ask = character()) {
  t <- function(x) tr(x, lang)
  tpl <- !is.null(r$tpl)
  if (tpl) kind <- .dcard_tpl_kind(r, defs)
  has <- function(k) !is.null(.dcard_value(r, k))
  keys <- defs$name[vapply(defs$name, function(k) {
    need <- as.character(unlist(.arg_def(defs, k)$only_with))
    kk <- .dcard_kind_of(defs, k)
    # (`new_id` on a row it does not go with: shown, to be taken out)
    (!identical(k, "new_id") || (!tpl && has(k))) && all(vapply(need, has, NA)) && (is.na(kind) || is.na(kk) || identical(kk, kind) || has(k))
  }, NA)]
  param_of <- function(k) if (tpl) .dcard_param_of(r$raw[[k]], drawn)
  field <- function(k) {
    d <- .arg_def(defs, k)
    a <- param_of(k)
    put <- if (is.function(param_ui)) places[[k]]
    # (the field is one argument, put in here: its field, the data field's label)
    if (!is.null(a) && a %in% put && is.null(r$over[[k]])) {
      return(param_ui(a, builder_label(.def_label(d), k, "arg", lang)))
    }
    # (what a blank field is: the template's value, else the definition's
    # default -- a value it gives, not a study key it reads, .def_blank())
    # (added to the template's: a "{name}" nothing is given for is no value of it)
    idle <- is.null(a) && !is.null(r$over[[k]]) && k %in% .dcard_both_keys() && !.dcard_filled(r$tpl[[k]])
    tpl_hint <- if (tpl && !idle) .dcard_text(r$tpl[[k]])
    hint <- tpl_hint %||% .def_blank(d)
    v <- if (identical(k, "id")) .dcard_name(r) else .dcard_shown(k, r$over[[k]])
    help <- (if (identical(lang, "ja")) .dcard_one(d$help_ja)) %||%
      t(.dcard_one(d$help_en) %||% .dcard_one(d$description) %||% "")
    put_ui <- if (length(put)) shiny::div(class = "rp-dc-args ps-3", lapply(put, param_ui, label = NULL))
    if (length(put) && is.null(r$over[[k]])) {
      # (the text, once its "{name}"s are filled)
      filled <- !is.null(tpl_hint) && !identical(tpl_hint, .dcard_text(r$raw[[k]]))
      return(shiny::div(
        class = "rp-dc-made", `data-made` = paste0(r$cid, "__", k),
        shiny::div(class = "rp-field-head", shiny::tags$label(
          class = "rp-field-label", builder_label(.def_label(d), k, "arg", lang),
          from_badge("template", lang), help_tip(help))),
        if (filled) shiny::div(class = "rp-field-hint rp-dc-tpl", shiny::code(tpl_hint)),
        put_ui))
    }
    f <- arg_field(r$cid, k, d$type, label = .def_label(d), value = v,
                   # (the hint as R source: each field shows its text as it is)
                   default = if (!is.null(hint)) tflspec::tfl_r(hint),
                   help = help, required = isTRUE(d$required), lang = lang, def = d, ctx = sources,
                   # (a blank field the template writes: said so, as a card of its is)
                   from = if (!is.null(tpl_hint) && is.null(v)) "template")
    # (the template's value under the field where the field cannot hint
    # it, or the report's is over it)
    look <- field_look(d, k, v, field_ctx("card", lang = lang, type = d$type, sources = sources))
    over <- if (identical(k, "id")) !identical(v, r$id) else !is.null(v) || look %in% c("table", "map", "logical")
    both <- .dcard_both_say(k, r, lang)
    if (!is.null(both)) {
      f <- htmltools::tagAppendChild(f, shiny::div(class = "rp-field-hint rp-dc-both", both))
    } else if (!is.null(a)) {
      # (the value is a template argument's: said, with what it is now)
      now <- if (identical(hint, .dcard_text(r$raw[[k]]))) t(.none_word) else hint
      f <- htmltools::tagAppendChild(f, shiny::div(class = "rp-field-hint rp-dc-param",
                                                   sprintf(t("= %s (template argument): %s"), a, now)))
    } else if (!is.null(tpl_hint) && over) {
      f <- htmltools::tagAppendChild(f, shiny::div(class = "rp-field-hint rp-dc-tpl",
                                                   sprintf(t("The template's value: %s"), tpl_hint)))
    }
    if (length(put)) shiny::tagList(f, put_ui) else f
  }
  tier <- vapply(keys, function(k) as.character(.arg_def(defs, k)$tier %||% NA_character_)[1L], "")
  up <- keys[tier %in% c("required", "key") | vapply(keys, function(k) any(places[[k]] %in% ask), NA)]
  low <- setdiff(keys, up)
  set <- low[vapply(low, has, NA)]
  fn <- as.character(attr(defs, "fn")$fn %||% "data_row")[1L]
  builder_card(r$cid, fn, label = .dcard_name(r), lang = lang, switchable = FALSE,
               from = if (tpl) paste0("template:", template %||% "") else "own",
               tools = if (tpl) character() else "remove",
               revert = tpl && length(setdiff(names(r$over), "id")) > 0L,
               tag = if (!is.na(kind)) .dcard_kind_words[[kind]] %||% kind,
               body = shiny::tagList(
                 lapply(up, field),
                 if (length(set)) shiny::div(class = "small text-muted rp-dc-set",
                                             sprintf(t("Set in More settings: %s"), paste(set, collapse = ", "))),
                 if (length(low)) arg_more(r$cid, fn, schema = .dcard_schema(defs), lang = lang,
                                           rest = low, fields = lapply(low, field))))
}

# The step's cards, a row each (.dcard_rows()), and "+ Add a data row" --
# one a kind of row where the definitions say kinds (tpl_dc_add__<kind>);
# the report's entries that are no row shown as written.  `sources_of(i)`:
# row i's .dcard_sources(); `kind_of(i)`: a row the report added, its kind
# (.dcard_kind()); `drawn`: the arguments the template's cards draw;
# `places`, `param_ui`, `ask`: .dcard_card()'s, `places` every row's.  NULL
# without the definitions.
.dcard_ui <- function(rows, defs, sources_of, lang = "en", template = NULL, drawn = character(),
                      kind_of = function(i) NA_character_, places = list(), param_ui = NULL,
                      ask = character(), written = NULL) {
  if (!is.data.frame(defs) || !nrow(defs)) return(NULL)
  t <- function(x) tr(x, lang)
  kept <- attr(rows, "kept")
  kinds <- .dcard_kinds(defs)
  add <- paste0("+ ", t("Add a data row"))
  # (the badges of row `r` say the file: its template's, the report's own)
  tips <- function(r) {
    if (is.null(written)) return(NULL)
    c(template = .written_say(written$row("data", r$id), lang),
      own = .written_say(written$report(written$id), lang))
  }
  shiny::div(
    class = "rp-dc mb-2",
    lapply(seq_along(rows), function(i) {
      .with_badge_files(tips(rows[[i]]), .dcard_card(
        rows[[i]], defs, sources_of(i), lang, template, drawn = drawn,
        kind = if (is.null(rows[[i]]$tpl)) kind_of(i) else NA_character_,
        places = places[[rows[[i]]$cid]], param_ui = param_ui, ask = ask))
    }),
    if (length(kept)) shiny::div(
      class = "small text-muted",
      t("The report's data: entries kept as written:"),
      shiny::tags$pre(class = "small mb-1", yaml::as.yaml(kept))),
    if (!length(kinds)) .btn("tpl_dc_add", add, class = "btn-sm btn-outline-primary") else
      shiny::div(class = "d-flex flex-wrap gap-1", lapply(kinds, function(k) {
        .btn(paste0("tpl_dc_add__", k), paste0(add, ": ", t(.dcard_kind_words[[k]] %||% k)),
             class = "btn-sm btn-outline-primary")
      })))
}

# a kind of row's words on its "Add" button (a kind not listed: its name)
.dcard_kind_words <- list(subject = "Subject-level row", records = "Record-level row")
