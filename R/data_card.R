# A template report's data and analysis rows: one card a row (spec rows
# 3-6-6 and 3-1-5).  Every field is drawn from
# tflspec's definitions of the row's keys (tfl_arg_defs(fn = "data" or
# "analysis")) by its input form and type (arg_field()), above or in the
# fold by its tier; no key has code of its own -- `id` alone is the row's
# identity.  The data rows are edited; the analysis rows are read only.
#
#   .dcard_own(o, part)            the report's own rows of a part
#   .dcard_written(template, ...)  a template's analysis rows as it writes them
#   .dcard_rows(tpl, own, prefix)  the rows drawn: the template's, then the
#                                  report's own
#   .dcard_ui(rows, defs, ...)     the cards and the "Add a data row" button
#   .dcard_set(own, row, key, v)   the report's data: with one key written
#   .dcard_add(own, rows)          ... with a new row
#   .dcard_drop(own, id)           ... with the report's entry of a row out
#   .dcard_remove(own, row)        ... with a template's row removed
#   .dcard_restore(own, id)        ... and back
#   .dcard_users(o, study, ...)    what still reads a removed row
#
# A template report's own `data:` holds only what differs from its
# template (tflspec's tfl_template_resolve() merges it by id, key by key,
# `!unset` taking a key out) and the rows it adds.  So a template row's
# field shows the template's value as its hint and the report's value
# over it as its value; a field emptied writes nothing, and the template's
# value is the row's again.  `!unset {id}` takes a template's row out of
# the report: its card is then one grey line.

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

# A report's own rows of `part` where its model keeps them.  "data": its
# data: list and its ARD's analysis_data (tflspec's reader puts a table's
# data: list there, as its .data_rows() reads both); NULL for a report whose
# data: is a map (the steps, a figure's data map), which has no rows.
# "analysis": its ARD's analyses
.dcard_own <- function(o, part = "data") {
  if (identical(part, "analysis")) {
    an <- o[["ard"]][["analyses"]]
    return(if (.dcard_is_rows(an)) .dcard_once(an %||% list()))
  }
  d <- o[["data"]]
  if (!.dcard_is_rows(d)) return(NULL)
  ad <- o[["ard"]][["analysis_data"]]
  .dcard_once(c(d, if (is.list(ad) && !is.object(ad) && is.null(names(ad))) ad) %||% list())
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
# .tpl_data_def_rows() reads them).
.dcard_resolved_cache <- new.env(parent = emptyenv())
.dcard_tpl <- function(o, study, raw = NULL) {
  bare <- .dcard_put_rows(o, NULL)
  res <- Filter(.dcard_is_row, .dcard_own(.tpl_resolve_kept(bare, study, .dcard_resolved_cache)) %||% list())
  raw <- Filter(.dcard_is_row, raw %||% list())
  # (each row keeps the template's text of it: attribute "raw")
  if (!length(res)) return(lapply(raw, function(r) structure(r, raw = r)))
  rid <- vapply(raw, .dcard_id, "")
  lapply(res, function(r) {
    k <- match(.dcard_id(r), rid)
    if (is.na(k)) return(r)
    for (key in names(raw[[k]])) if (.dcard_empty(r[[key]])) r[key] <- list(raw[[k]][[key]])
    structure(r, raw = raw[[k]])
  })
}
.dcard_empty <- function(v) is.null(v) || !length(v) || (is.character(v) && !any(nzchar(v)))

# A template's analysis rows as it writes them (their ids are what a
# report's entries name; the resolved analyses are expanded from them), its
# `extends:` chain folded.  Each row's value that is one "{param}" filled by
# `value_of(param)` (NULL: left as written) and a renamed data row's name
# followed (`was` -> `now`); the row as written kept (attribute "raw")
.dcard_written <- function(template, study, value_of = function(a) NULL, was = character(),
                           now = character()) {
  f <- get0(".tpl_def", envir = asNamespace("tflspec"), inherits = FALSE)
  def <- if (is.function(f)) tryCatch(f(template, study$dir), error = function(e) NULL)
  lapply(Filter(.dcard_is_row, def[["analysis"]] %||% list()), function(r) {
    out <- r
    for (k in setdiff(names(r), c("id", "label"))) {
      v <- .dcard_filled(r[[k]], value_of)
      for (n in seq_along(was)) v <- .dcard_follow(v, was[n], now[n])
      out[k] <- list(v)
    }
    structure(out, raw = r)
  })
}
.dcard_filled <- function(v, value_of) {
  if (is.list(v) && !is.object(v) && length(v) > 1L) return(lapply(v, .dcard_filled, value_of))
  x <- if (!is.object(v) || inherits(v, "tfl_r")) as.character(unlist(v))
  if (length(x) != 1L || is.na(x)) return(v)
  m <- regmatches(x, regexec("^[{]([A-Za-z][A-Za-z0-9_.]*)[}]$", x))[[1L]]
  if (length(m) != 2L) return(v)
  value_of(m[[2L]]) %||% v
}

# the place of the report's entry of row `id` in its data: (NA: none)
.dcard_at <- function(own, id) {
  ids <- vapply(own, function(r) if (.dcard_is_row(r)) .dcard_id(r) else NA_character_, "")
  match(id, ids)
}

# the id a report's `!unset {id: x}` entry names (NA: another entry)
.dcard_unset_id <- function(e) {
  id <- if (.is_unset(e)) as.character(unlist(attr(e, "id")))
  if (length(id) == 1L && !is.na(id) && nzchar(id)) id else NA_character_
}

# the ids a report's entries take out: `!unset {id}` with no row of the id
# after it
.dcard_gone_ids <- function(own) {
  if (!.dcard_is_rows(own)) return(character())
  gone <- character()
  for (e in own) {
    if (.dcard_is_row(e)) {
      gone <- setdiff(gone, .dcard_id(e))
    } else if (!is.na(id <- .dcard_unset_id(e))) {
      gone <- union(gone, id)
    }
  }
  gone
}

# The rows the step draws, in the order the report runs them: the
# template's rows, then the rows the report adds (its entries of an id no
# template row has).  Each a list: `cid` the card's id (`prefix` and its
# place), `id`, `tpl` the template's row (NULL: one the report added),
# `over` the report's entry of that id (NULL: none), `removed` (the
# report's `!unset {id}` takes the template's row out), `tpl_ids` the
# template's rows'.  Attribute "kept": the report's other entries that are
# no row, kept as written.
.dcard_rows <- function(tpl, own, prefix = "tpl_dc") {
  tpl <- .dcard_once(Filter(.dcard_is_row, tpl %||% list()))
  own <- if (.dcard_is_rows(own)) .dcard_once(own %||% list()) else list()
  tid <- vapply(tpl, .dcard_id, "")
  mine <- Filter(.dcard_is_row, own)
  oid <- vapply(mine, .dcard_id, "")
  gone <- intersect(.dcard_gone_ids(own), tid)
  rows <- c(
    lapply(seq_along(tpl), function(i) {
      k <- if (tid[i] %in% gone) NA_integer_ else match(tid[i], oid)
      list(id = tid[i], tpl = tpl[[i]], over = if (!is.na(k)) mine[[k]], raw = attr(tpl[[i]], "raw"),
           removed = tid[i] %in% gone)
    }),
    lapply(which(!oid %in% tid), function(k) {
      list(id = oid[k], tpl = NULL, over = mine[[k]], removed = FALSE)
    }))
  # (what the template writes that names a row the report renames reads the
  # new name, as tflspec resolves it: spec tflspec 1-10-17-3)
  now <- vapply(rows, .dcard_name, "")
  ren <- which(now != vapply(rows, function(r) r$id, ""))
  for (i in seq_along(rows)) {
    rows[[i]]$cid <- paste0(prefix, i)
    rows[[i]]$tpl_ids <- tid
    k <- setdiff(names(rows[[i]]$tpl), c("id", "label"))
    for (n in if (length(k)) ren) rows[[i]]$tpl[k] <- lapply(rows[[i]]$tpl[k], .dcard_follow, tid[n], now[n])
  }
  attr(rows, "kept") <- Filter(function(e) !.dcard_is_row(e) && !.dcard_unset_id(e) %in% tid, own)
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

# a value as one line of text (a template's value shown as a field's hint,
# a "{param}" as it is)
.dcard_text <- function(v) {
  if (is.null(v)) return(NULL)
  if (.is_unset(v)) return("!unset")
  if (is.atomic(v)) return(paste(as.character(v), collapse = ", "))
  if (is.list(v) && is.null(names(v)) && all(vapply(v, function(x) is.atomic(x) && length(x) == 1L, NA))) {
    return(paste(vapply(v, as.character, ""), collapse = ", "))
  }
  as.character(jsonlite::toJSON(.dcard_plain(v), auto_unbox = TRUE))
}
# ... a map or list with its R texts and "!unset"s as plain text
.dcard_plain <- function(v) {
  if (.is_unset(v)) return("!unset")
  if (is.list(v) && !is.object(v)) return(lapply(v, .dcard_plain))
  if (is.object(v) && is.atomic(v)) return(as.vector(unclass(v)))
  v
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
  identical(as.character(ua), as.character(ub)) && identical(names(ua), names(ub))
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
  if (tpl && !is.null(v) && !.is_unset(v) && .dcard_same(v, row$tpl[[key]])) v <- NULL
  k <- .dcard_at(own, row$id)
  e <- if (is.na(k)) list(id = row$id) else own[[k]]
  if (.dcard_same(e[[key]], v)) return(NULL)
  e[key] <- list(v)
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

# ... with a template's row removed: the report's entries of its id out,
# `!unset {id}` in (before the rows the report adds)
.dcard_remove <- function(own, row) {
  if (!.dcard_is_rows(own) || is.null(row$tpl)) return(NULL)
  own <- Filter(function(e) {
    !identical(if (.dcard_is_row(e)) .dcard_id(e) else .dcard_unset_id(e), row$id)
  }, own %||% list())
  added <- vapply(own, function(r) .dcard_is_row(r) && !.dcard_id(r) %in% row$tpl_ids, NA)
  at <- which(added)[1L]
  e <- list(structure(tflspec::tfl_unset(), id = row$id))
  if (is.na(at)) c(own, e) else append(own, e, after = at - 1L)
}

# ... with a removed row back: the `!unset {id}` entries out (NULL: none)
.dcard_restore <- function(own, id) {
  if (!.dcard_is_rows(own)) return(NULL)
  k <- vapply(own %||% list(), function(e) identical(.dcard_unset_id(e), id), NA)
  if (any(k)) own[!k]
}

# What still reads the rows `gone` that report `o` removes (`part` "data"
# or "analysis"), as tflspec's Check finds it on the report as its
# template folds it: a list by id of list(data = the data rows' ids,
# analysis = the analyses' ids, content, header: TRUE / FALSE)
.dcard_users <- function(o, study, template, gone, part = "data") {
  ns <- function(f) get0(f, envir = asNamespace("tflspec"), inherits = FALSE)
  fold <- ns(".report_fold_series_tpl")
  dangling <- ns(".tpl_dangling_rows")
  if (!length(gone) || !is.function(fold) || !is.function(dangling)) return(list())
  res <- tryCatch(fold(o, study), error = function(e) NULL)
  if (is.null(res)) return(list())
  # (a removed row is a name no data row has, as a renamed row's old one is:
  # every reading of it is then found)
  if (identical(part, "data")) {
    attr(res, "renamed") <- c(attr(res, "renamed"), stats::setNames(gone, gone))
  }
  datasets <- tryCatch(ns(".obj_study_datasets")(study), error = function(e) character())
  found <- tryCatch(dangling(res, o$id, template, datasets = datasets), error = function(e) NULL)
  header <- if (identical(part, "analysis")) {
    check <- ns(".check_header_n_rows")
    tryCatch(check(tflspec::tfl_resolve_output(o, study), o$id, template = template),
             error = function(e) NULL)
  }
  items <- strsplit(substring(as.character(found$item), nchar(template) + 3L), ": ", fixed = TRUE)
  stats::setNames(lapply(gone, function(id) {
    name <- gsub(".", "[.]", id, fixed = TRUE)
    keys <- if (identical(part, "data")) "data|subjects_in|from|join|denominator" else "analysis_id"
    k <- grepl(sprintf("`(%s): %s`|`%s` is read here", keys, name, name), as.character(found$message))
    who <- function(kind) {
      unique(as.character(unlist(lapply(items[k], function(x) if (identical(x[1L], kind)) x[2L]))))
    }
    list(data = who("data"), analysis = who("analysis"), content = length(who("content")) > 0L,
         header = any(grepl(sprintf("(^|[^A-Za-z0-9_.])%s($|[^A-Za-z0-9_])", name),
                            as.character(header$message))))
  }), gone)
}

# How the rows are named to a reader, by id (the name in the report, or the
# template's id): a row's label, else what `name_of(method)` says; NA: none
.dcard_names <- function(rows, name_of = NULL) {
  one <- function(v) {
    v <- as.character(unlist(v))[1L]
    if (length(v) == 1L && !is.na(v) && nzchar(v)) v else NA_character_
  }
  say <- vapply(rows, function(r) {
    l <- one(.dcard_value(r, "label"))
    m <- if (is.function(name_of)) one(.dcard_value(r, "method")) else NA_character_
    if (is.na(l) && !is.na(m)) one(name_of(m)) else l
  }, "")
  c(stats::setNames(say, vapply(rows, .dcard_name, "")),
    stats::setNames(say, vapply(rows, function(r) r$id, "")))
}

# ... what the report loses without the row (.dcard_users()): a sentence a
# case (NULL: nothing reads it).  `named`: list(data =, analysis =), each
# .dcard_names()
.dcard_users_text <- function(u, lang = "en", named = list()) {
  t <- function(x) tr(x, lang)
  items <- function(ids, part) {
    paste(vapply(ids, function(i) {
      say <- unname(named[[part]][i])
      if (length(say) == 1L && !is.na(say)) sprintf(t("%1$s (%2$s)"), say, i) else sprintf(t("%1$s"), i)
    }, ""), collapse = t(", "))
  }
  n <- length(u$data)
  m <- length(u$analysis)
  say <- c(
    if (n == 1L) sprintf(t("The data row that uses it, %s, cannot be made either."), items(u$data, "data")),
    if (n > 1L) sprintf(t("The data rows that use it, %s, cannot be made either."), items(u$data, "data")),
    if (m == 1L) sprintf(t("The analysis that uses it, %s, cannot be made either."),
                         items(u$analysis, "analysis")),
    if (m > 1L) sprintf(t("The analyses that use it, %s, cannot be made either."),
                        items(u$analysis, "analysis")),
    if (isTRUE(u$content)) t("The report's content that uses it cannot be made either."),
    if (isTRUE(u$header)) t("The column header's N cannot be printed."))
  if (length(say)) say
}

# A removed row: one grey line in its place -- its name (`title`), where it
# is from, what the report loses (`users`, .dcard_users_text()), and
# "Restore" (`restore`)
.dcard_gone <- function(cid, title, users = NULL, template = NULL, restore = TRUE, lang = "en") {
  t <- function(x) tr(x, lang)
  shiny::div(
    class = "rp-card rp-card-gone", id = cid,
    shiny::div(
      class = "rp-card-head",
      shiny::tags$span(class = "rp-card-title", title),
      from_badge(paste0("template:", template %||% ""), lang),
      shiny::tags$span(class = "rp-gone-say", t("removed in this report")),
      if (restore) shiny::tags$button(
        type = "button", id = paste0(cid, "__restore"),
        class = "btn btn-sm btn-outline-secondary py-0 ms-auto action-button", t("Restore")),
      lapply(users, function(x) shiny::div(class = "rp-gone-users w-100", x))))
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
  full <- function(x) normalizePath(x, winslash = "/", mustWork = FALSE)
  root <- if (length(study$dir)) paste0(full(study$dir), "/")
  under <- function(x) {
    x <- full(x)
    if (length(root) && startsWith(x, root)) substring(x, nchar(root) + 1L)
  }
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

# ... and that said to a reader: "= <argument> (template argument)", then
# its value `v` when it is one short value (yes or no in words; a table or a
# long one is named only).  NULL: `raw` is no argument's
.dcard_param_say <- function(raw, v, lang = "en") {
  x <- as.character(unlist(raw))
  a <- if (length(x) == 1L && !is.na(x)) sub("^[{]([A-Za-z][A-Za-z0-9_.]*)[}]$", "\\1", x)
  if (is.null(a) || identical(a, x)) return(NULL)
  t <- function(x) tr(x, lang)
  now <- if (is.atomic(v) && !identical(.dcard_text(v), x)) {
    if (is.logical(v) && length(v) == 1L && !is.na(v)) t(if (v) "Yes" else "No") else .dcard_text(v)
  }
  if (length(now) != 1L || !nzchar(now) || nchar(now) > 40L) return(sprintf(t("= %s (template argument)"), a))
  sprintf(t("= %s (template argument): %s"), a, now)
}

# What the choices of row `i`'s fields are made from (.choice_values()'s
# ctx): the study's datasets and populations, the rows above it
# (objects(data)), the columns of a dataset or of a row (by the dataset it
# reads, row by row; `cols(dataset)` its columns), and the row's values
# (`fill`: a "{param}" value filled, .tpl_fill_one()).
.dcard_sources <- function(rows, i, datasets = character(), populations = character(),
                           cols = function(ds) NULL, fill = function(x) x, data = NULL) {
  # (`data`: the data rows, for a row that is none of them -- an analysis
  # reads any of them; NULL: `rows` are the data rows, a row reads those above)
  above <- if (is.null(data)) seq_len(i - 1L) else seq_along(data)
  drows <- data %||% rows
  ids <- vapply(drows, .dcard_name, "")
  was <- vapply(drows, function(r) r$id, "")
  here <- ids[above][!vapply(drows[above], function(r) isTRUE(r$removed), NA)]
  from_of <- function(what) {
    for (n in seq_along(rows)) {
      # (a template's row still named by the id it had)
      k <- match(what, ids, nomatch = match(what, was))
      if (is.na(k)) break
      f <- fill(.dcard_value(drows[[k]], "from"))
      if (is.null(f) || is.na(f) || identical(f, what)) return(NULL)
      what <- f
    }
    what
  }
  args <- lapply(stats::setNames(nm = unique(c(names(rows[[i]]$tpl), names(rows[[i]]$over)))),
                 function(k) .dcard_value(rows[[i]], k))
  if (!is.null(args$from)) args$from <- fill(args$from)
  list(study_data = datasets, populations = populations,
       objects = list(data = here),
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
  for (r in Filter(function(r) !isTRUE(r$removed), rows)) {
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
                        kind = NA_character_, places = list(), param_ui = NULL, ask = character(),
                        ro = FALSE, own_word = "This table", name_of = identity) {
  t <- function(x) tr(x, lang)
  tpl <- !is.null(r$tpl)
  if (tpl) kind <- .dcard_tpl_kind(r, defs)
  has <- function(k) !is.null(.dcard_value(r, k))
  # (read only: what the report writes is open and above the fold; its id
  # is in the head, not a field)
  mine <- if (ro) setdiff(names(r$over), c("id", "new_id")) else character()
  keys <- defs$name[vapply(defs$name, function(k) {
    if (ro && k %in% c("id", "new_id")) return(FALSE)
    need <- as.character(unlist(.arg_def(defs, k)$only_with))
    kk <- .dcard_kind_of(defs, k)
    # (`new_id` on a row it does not go with: shown, to be taken out)
    (!identical(k, "new_id") || (!tpl && has(k))) && all(vapply(need, has, NA)) && (is.na(kind) || is.na(kk) || identical(kk, kind) || has(k)) &&
      # (read only: a key somebody writes)
      (!ro || k %in% mine || !.dcard_empty(r$tpl[[k]]))
  }, NA)]
  # (read only: no fold; the report's own first)
  if (ro) keys <- c(intersect(keys, mine), setdiff(keys, mine))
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
    tpl_hint <- if (tpl) .dcard_text(r$tpl[[k]])
    hint <- tpl_hint %||% .def_blank(d)
    v <- if (identical(k, "id")) .dcard_name(r) else r$over[[k]]
    help <- (if (identical(lang, "ja")) .dcard_one(d$help_ja)) %||%
      t(.dcard_one(d$help_en) %||% .dcard_one(d$description) %||% "")
    head <- function() shiny::div(class = "rp-field-head", shiny::tags$label(
      class = "rp-field-label", builder_label(.def_label(d), k, "arg", lang),
      from_badge("template", lang), help_tip(help)))
    # (read only: what the template writes of a table is its text -- an empty
    # table would say there is none)
    if (ro && is.null(v) && !is.null(tpl_hint) &&
          field_look(d, k, v, field_ctx("card", lang = lang, type = d$type, sources = sources)) %in% c("table", "map", "logical")) {
      say <- .dcard_param_say(r$raw[[k]], r$tpl[[k]], lang)
      return(shiny::div(class = "rp-dc-made", head(), shiny::div(
        class = "rp-field-hint rp-dc-tpl", say %||% shiny::code(.dcard_text(r$tpl[[k]] %||% r$raw[[k]])))))
    }
    put_ui <- if (length(put)) shiny::div(class = "rp-dc-args ps-3", lapply(put, param_ui, label = NULL))
    if (length(put) && is.null(r$over[[k]])) {
      # (the text, once its "{name}"s are filled)
      filled <- !is.null(tpl_hint) && !identical(tpl_hint, .dcard_text(r$raw[[k]]))
      return(shiny::div(
        class = "rp-dc-made", `data-made` = paste0(r$cid, "__", k),
        head(),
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
    if (!is.null(a) && k %in% mine) {
      f <- htmltools::tagAppendChild(f, shiny::div(
        class = "rp-field-hint rp-dc-tpl",
        sprintf(t("The template's value: %s"),
                sub("^= ", "", .dcard_param_say(r$raw[[k]], r$tpl[[k]], lang) %||% .dcard_text(r$raw[[k]])))))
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
  up <- keys[ro | tier %in% c("required", "key") | keys %in% mine |
               vapply(keys, function(k) any(places[[k]] %in% ask), NA)]
  low <- setdiff(keys, up)
  set <- low[vapply(low, has, NA)]
  fn <- if (ro) "analysis" else "data_row"
  # (read only: the controls cannot be used; keys the definitions lack -- a
  # method's own arguments -- as written)
  shown <- if (ro) function(k) shiny::div(class = "rp-ro", inert = NA, field(k)) else field
  extra <- if (ro) setdiff(unique(c(names(r$tpl), names(r$over))), c(defs$name, "id", "new_id"))
  extra <- lapply(extra, function(k) {
    v <- if (k %in% names(r$over)) r$over[[k]] else r$raw[[k]] %||% r$tpl[[k]]
    shiny::div(class = "rp-ro-extra small", shiny::code(paste0(k, ": ", .dcard_text(v))))
  })
  builder_card(r$cid, fn, label = .dcard_name(r), lang = lang, switchable = FALSE,
               from = if (tpl) paste0("template:", template %||% "") else "own",
               own_label = if (ro && !tpl) "added",
               badges = if (ro && tpl && length(mine)) from_badge("own", lang, own = own_word),
               title = if (ro) .dcard_title(r, name_of, lang),
               open = !ro || !tpl || length(mine) > 0L,
               tools = if (ro) character() else if (tpl) "drop" else "remove",
               revert = !ro && tpl && length(setdiff(names(r$over), "id")) > 0L,
               tag = if (!is.na(kind)) .dcard_kind_words[[kind]] %||% kind,
               body = shiny::tagList(
                 lapply(up, shown),
                 if (length(set)) shiny::div(class = "small text-muted rp-dc-set",
                                             sprintf(t("Set in More settings: %s"), paste(set, collapse = ", "))),
                 extra,
                 if (length(low)) arg_more(r$cid, fn, schema = .dcard_schema(defs), lang = lang,
                                           rest = low, fields = lapply(low, shown))))
}

# An analysis row's head: what it does -- its label, else its method's word
# (`name_of(method)`) -- and its id beside it
.dcard_title <- function(r, name_of = identity, lang = "en") {
  say <- as.character(unlist(.dcard_value(r, "label")))[1L]
  if (length(say) != 1L || is.na(say) || !nzchar(say)) {
    m <- as.character(unlist(.dcard_value(r, "method")))[1L]
    say <- if (length(m) == 1L && !is.na(m)) name_of(m)
  }
  builder_label(if (!is.null(say)) list(en = say, ja = say), r$id, "arg", lang)
}

# The step's cards, a row each (.dcard_rows()), and "+ Add a data row" --
# one a kind of row where the definitions say kinds (tpl_dc_add__<kind>);
# the report's entries that are no row shown as written.  `sources_of(i)`:
# row i's .dcard_sources(); `kind_of(i)`: a row the report added, its kind
# (.dcard_kind()); `drawn`: the arguments the template's cards draw;
# `places`, `param_ui`, `ask`: .dcard_card()'s, `places` every row's;
# `users`: .dcard_users() of the removed rows.  `ro`: the analysis rows,
# read only -- closed but for those the report writes, no adding or
# restoring; `own_word`, `name_of`: the mark of the report's own and a
# method's word.  NULL without the definitions.
.dcard_ui <- function(rows, defs, sources_of, lang = "en", template = NULL, drawn = character(),
                      kind_of = function(i) NA_character_, places = list(), param_ui = NULL,
                      ask = character(), users = list(), ro = FALSE, own_word = "This table",
                      name_of = identity, written = NULL, named = list()) {
  if (!is.data.frame(defs) || !nrow(defs)) return(NULL)
  t <- function(x) tr(x, lang)
  kept <- attr(rows, "kept")
  kinds <- .dcard_kinds(defs)
  add <- paste0("+ ", t("Add a data row"))
  part <- if (ro) "analysis" else "data"
  # (the badges of row `r` say the file: its template's, the report's own)
  tips <- function(r) {
    if (is.null(written)) return(NULL)
    c(template = .written_say(written$row(part, r$id), lang),
      own = .written_say(written$report(written$id), lang))
  }
  shiny::div(
    class = if (ro) "rp-dc rp-an mb-2" else "rp-dc mb-2",
    lapply(seq_along(rows), function(i) {
      r <- rows[[i]]
      if (isTRUE(r$removed)) {
        title <- if (ro) .dcard_title(r, name_of, lang) else
          builder_label(.dcard_name(r), "data_row", "fn", lang)
        return(.with_badge_files(tips(r), .dcard_gone(
          r$cid, title, .dcard_users_text(users[[r$id]], lang, named), template,
          restore = !ro, lang = lang)))
      }
      .with_badge_files(tips(r), .dcard_card(
        rows[[i]], defs, sources_of(i), lang, template, drawn = drawn,
        kind = if (is.null(rows[[i]]$tpl)) kind_of(i) else NA_character_,
        places = places[[rows[[i]]$cid]], param_ui = param_ui, ask = ask, ro = ro,
        own_word = own_word, name_of = name_of))
    }),
    if (length(kept)) shiny::div(
      class = "small text-muted",
      t(if (ro) "The report's analysis: entries kept as written:" else
        "The report's data: entries kept as written:"),
      shiny::tags$pre(class = "small mb-1", yaml::as.yaml(kept))),
    if (ro) NULL else if (!length(kinds)) .btn("tpl_dc_add", add, class = "btn-sm btn-outline-primary") else
      shiny::div(class = "d-flex flex-wrap gap-1", lapply(kinds, function(k) {
        .btn(paste0("tpl_dc_add__", k), paste0(add, ": ", t(.dcard_kind_words[[k]] %||% k)),
             class = "btn-sm btn-outline-primary")
      })))
}

# a kind of row's words on its "Add" button (a kind not listed: its name)
.dcard_kind_words <- list(subject = "Subject-level row", records = "Record-level row")
