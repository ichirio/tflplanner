# A condition written as a map, `where: {AESER: Y, AESEV: [A, B]}` (variable:
# value, a list of values is "one of", `~` is blank): as the YAML reader gives
# it, a named list of texts, numbers, lists of them and NULL.  tflspec turns it
# into R (.where_to_r()) and R back into one (.where_to_map()); the app keeps
# the form a condition was written in (SR1535, 3-6-3-3):
#   was a map, rows still fit one           -> a map
#   was a map, rows no longer fit one       -> !r
#   there was no condition, rows fit one    -> a map
#   was !r / text / a list of conditions    -> as it was (!r)

# a map as the reader gives it: every entry named, not an R text or a call
.is_where_map <- function(x) {
  is.list(x) && length(x) > 0L && !inherits(x, c("tfl_r", "tfl_call", "tfl_unset", "tfl_item")) &&
    !is.null(names(x)) && all(!is.na(names(x)) & nzchar(names(x)))
}

# The R text of a condition's value: an R text as it is, a map by tflspec, a
# list of conditions each by itself (joined `(a) & (b)`); NULL for none
.where_value_r <- function(w, place = NULL) {
  if (is.null(w) || !length(w)) return(NULL)
  if (inherits(w, "tfl_r") || (is.character(w) && is.null(names(w)))) {
    x <- as.character(unclass(w))
    return(if (length(x) == 1L) x else paste(x, collapse = " & "))
  }
  if (.is_where_map(w)) return(tflspec::.where_to_r(w, place))
  if (is.list(w)) {
    parts <- Filter(Negate(is.null), lapply(w, .where_value_r, place = place))
    if (!length(parts)) return(NULL)
    return(if (length(parts) == 1L) parts[[1L]] else paste0("(", unlist(parts), ")", collapse = " & "))
  }
  .arg_to_r(w)
}

# The condition to write for the rows the picking field returned (`e`, its R;
# `old`, the value the condition had: a map, an R text (tfl_r / character), a
# list, NULL for none): the map when it was one or there was none and the R fits
# one, else the R as `!r`.  NULL for no condition.
.where_value_write <- function(e, old = NULL) {
  if (length(e) != 1L || is.na(e) || !nzchar(trimws(e))) return(NULL)
  e <- trimws(e)
  if (is.null(old) || .is_where_map(old)) {
    m <- tflspec::.where_to_map(e)
    if (!is.null(m)) return(m)
  }
  tflspec::tfl_r(e)
}

# The arguments of an item that hold a condition
.where_args <- c("where", "subject_where", "blq")

# A condition value as the field shows it: R text for a map or a list of
# conditions, an R text as it is; any other value as .arg_to_r() writes it
.cond_field_text <- function(v) {
  if (is.null(v)) return(NULL)
  if (inherits(v, "tfl_r")) return(as.character(unclass(v)))
  if (.is_where_map(v) || (is.list(v) && is.null(names(v)) && length(v) && any(vapply(v, .is_where_map, NA)))) {
    return(.where_value_r(v))
  }
  .arg_to_r(v)
}

# The condition a card's field gave back (`new`, a tfl_r of the typed R) in
# the form it is written in (`old`, the value it had): the old value itself
# where the R says the same (a map stays a map, an !r an !r, a list a list),
# else .where_value_write()'s
.where_keep_form <- function(new, old = NULL) {
  if (!inherits(new, "tfl_r")) return(new)
  txt <- as.character(unclass(new))
  if (!is.null(old) && !inherits(old, "tfl_unset")) {
    was <- tryCatch(.where_value_r(old), error = function(e) NULL)
    if (!is.null(was) && .cond_same(txt, was)) return(old)
  }
  w <- .where_value_write(txt, if (inherits(old, "tfl_unset")) NULL else old)
  if (is.null(w)) new else w
}

# An item's arguments with each condition in its form (see above): `old` the
# item's arguments as they are now
.where_keep_forms <- function(args, old = NULL) {
  for (a in intersect(names(args), .where_args)) args[a] <- list(.where_keep_form(args[[a]], old[[a]]))
  args
}

# A whole part written anew (data.yml: populations, records, groups): the
# conditions as the file held them before (tflspec::.where_keep_forms(): an
# unchanged one keeps its form, an old `!r` stays), and a condition that is R
# text now by the rule of one condition (.where_value_write()): the old map
# when the R still fits one, a new condition that fits one as a map, anything
# else `!r`.  `new`: the study's part as a list, `old_lines`: the file's text
# before (NULL: nothing to keep).
.where_part_forms <- function(new, old_lines) {
  if (is.null(new) || !length(old_lines)) return(new)
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  writeLines(old_lines, f, useBytes = TRUE)
  old <- tryCatch(tflspec::.yaml_read_file(f), error = function(e) NULL)
  if (!is.list(old)) return(new)
  for (k in intersect(c("populations", "records", "groups"), names(new))) {
    new[[k]] <- .where_rows_forms(new[[k]], old[[k]])
  }
  new
}

# A list of rows with conditions (populations, records, groups, a report's
# data rows) written anew: `new` against the rows `old` held (matched by
# `id`, else by place when the lists are as long): .where_keep_forms(), then
# a condition that is R text by .where_value_write().
.where_rows_forms <- function(new, old) {
  ids <- c("id", "population_id", "record_id", "group_id")
  rows <- tryCatch(tflspec::.where_keep_forms(new, old), error = function(e) new)
  if (!is.list(rows) || !is.null(names(rows))) return(rows)
  for (i in seq_along(rows)) {
    r <- rows[[i]]
    if (!is.list(r)) next
    id <- unlist(r[intersect(ids, names(r))], use.names = FALSE)[1L]
    before <- NULL
    if (!is.null(id)) {
      for (o in old %||% list()) {
        oid <- unlist(o[intersect(ids, names(o))], use.names = FALSE)[1L]
        if (!is.null(oid) && identical(as.character(oid), as.character(id))) { before <- o; break }
      }
    } else if (length(old) == length(rows)) before <- old[[i]]
    for (a in intersect(.where_args, names(r))) {
      v <- r[[a]]
      if (!inherits(v, "tfl_r")) next
      r[[a]] <- .where_value_write(as.character(unclass(v)), before[[a]])
    }
    rows[[i]] <- r
  }
  rows
}

# The data rows of a report's file as it was (the file's text, as
# .yaml_read_file() reads it: a map is a map); NULL when it has none.
.where_old_rows <- function(lines) {
  if (!length(lines)) return(NULL)
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  writeLines(lines, f, useBytes = TRUE)
  y <- tflspec::.yaml_read_file(f)
  if (is.list(y$data) && is.null(names(y$data))) y$data
}

# The comment lines of a file's text before (`old`) put back into the text
# written anew (`new`): each block of comment lines stands above the line it
# stood above, when that line is in `new` once, as it was.  A block whose line
# is gone or not unique is left out; a comment at the end stays at the end.
.keep_comment_lines <- function(new, old) {
  if (!length(old) || !length(new)) return(new)
  is_c <- grepl("^\\s*#", old)
  if (!any(is_c)) return(new)
  have <- function(x) vapply(x, function(l) sum(new == l), 1L)
  out <- new
  add <- list()
  i <- 1L
  while (i <= length(old)) {
    if (!is_c[i]) { i <- i + 1L; next }
    j <- i
    while (j < length(old) && is_c[j + 1L]) j <- j + 1L
    blk <- old[i:j]
    nxt <- if (j < length(old)) old[j + 1L] else NA_character_
    if (is.na(nxt)) {
      add[[length(add) + 1L]] <- list(at = length(new) + 1L, lines = blk)
    } else if (nzchar(trimws(nxt)) && sum(new == nxt) == 1L && !any(blk %in% new)) {
      add[[length(add) + 1L]] <- list(at = which(new == nxt), lines = blk)
    }
    i <- j + 1L
  }
  if (!length(add)) return(new)
  for (a in add[order(-vapply(add, `[[`, 1L, "at"))]) {
    out <- append(out, a$lines, after = a$at - 1L)
  }
  out
}
