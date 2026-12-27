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
