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
  # (a data row's condition holds the form it was read in beside its R: tflspec's .where_in())
  if (!is.null(attr(old, "tfl_where_form"))) old <- attr(old, "tfl_where_form")$form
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
.cond_field_text <- function(v, cond = TRUE) {
  if (is.null(v)) return(NULL)
  if (inherits(v, "tfl_r")) return(as.character(unclass(v)))
  # (only an argument that is a condition: any other named list is a value, a call's list, say)
  if (cond && (.is_where_map(v) || (is.list(v) && is.null(names(v)) && length(v) && any(vapply(v, .is_where_map, NA))))) {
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

# An item's arguments with each condition the card gave as typed R written by
# the rule of one condition (.where_value_write(), `old` the value the item
# had); a value that is not typed R (a map, a list, `!unset`) as it is
.where_args_written <- function(args, old = NULL) {
  for (a in intersect(names(args), .where_args)) {
    v <- args[[a]]
    if (!inherits(v, "tfl_r")) next
    args[a] <- list(.where_keep_form(v, old[[a]]))
  }
  args
}

# data.yml's populations, records and groups the sheets give back, each
# condition that is R text written by the rule of one condition against the
# row of the same id the study had (`old`: the study's part): a map where it
# was one or is new and fits, an old `!r` stays; rows of other ids and
# conditions that are no typed R as they are
.where_part_rule <- function(new, old) {
  if (!is.list(new) || !is.list(old)) return(new)
  ids <- c("id", "population_id", "record_id", "group_id")
  key <- function(r) as.character(unlist(r[intersect(ids, names(r))], use.names = FALSE)[1L])
  for (k in intersect(c("populations", "records", "groups"), names(new))) {
    rows <- new[[k]]
    if (!is.list(rows) || !is.null(names(rows))) next
    before <- old[[k]]
    for (i in seq_along(rows)) {
      r <- rows[[i]]
      if (!is.list(r)) next
      id <- key(r)
      was <- NULL
      for (o in before %||% list()) if (is.list(o) && identical(key(o), id)) { was <- o; break }
      # (a row renamed meanwhile: the row in its place, when the rows are as many)
      if (is.null(was) && length(before) == length(rows) && is.list(before[[i]])) was <- before[[i]]
      # (a condition that keeps the records it kept is the value it was, whatever form: R/where_map.R)
      for (a in intersect(.where_args, names(r))) {
        v <- r[[a]]
        if (!inherits(v, "tfl_r")) next
        r[a] <- list(.where_keep_form(v, was[[a]]))
      }
      rows[[i]] <- r
    }
    new[[k]] <- rows
  }
  new
}

# A condition as the records it keeps, as text to compare (any form: a map, an
# R text, a list of conditions; NULL, NA, blank: none).  A condition that fits
# a map is its map, the names and the values of a list in order (the order of
# the terms and of the values keeps the same records), a blank apart from "";
# any other the parsed R as it is written, so that what keeps other records
# -- `!=` against `!(x %in% )`, `== ""` against a blank beside it, `c("Y", NA)`
# against `c("Y", NA, "")` -- is never taken for the same.
.cond_key <- function(x) {
  txt <- tryCatch(.where_value_r(x), error = function(e) NULL)
  if (is.null(txt) || is.na(txt) || !nzchar(trimws(txt))) return("")
  txt <- trimws(txt)
  m <- tryCatch(tflspec::.where_to_map(txt), error = function(e) NULL)
  if (.is_where_map(m)) {
    val <- function(v) {
      v <- if (is.list(v)) v else as.list(v)
      one <- vapply(v, function(z) if (is.null(z)) "\001blank" else paste0("v:", as.character(z)), "")
      paste(sort(unique(one)), collapse = "\002")
    }
    nm <- names(m)
    o <- order(nm)
    return(paste0("map:", paste(nm[o], vapply(m[o], val, ""), sep = "=", collapse = "\003")))
  }
  e <- tryCatch(parse(text = txt, keep.source = FALSE), error = function(e) NULL)
  if (length(e) != 1L) return(paste0("text:", txt))
  paste0("r:", paste(deparse(e[[1L]]), collapse = " "))
}

# Do two conditions keep the same records?  Any doubt: no
.cond_same <- function(a, b) {
  if (length(a) == 1L && is.atomic(a) && is.na(a)) a <- NULL
  if (length(b) == 1L && is.atomic(b) && is.na(b)) b <- NULL
  if (is.null(a) || is.null(b)) return(is.null(a) && is.null(b))
  identical(.cond_key(a), .cond_key(b))
}
