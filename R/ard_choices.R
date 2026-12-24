# Column choices for the ARD forms: the columns a summary can have as rows
# or be split by, shown with their labels.

# Choices shown as "NAME \u2014 label" when the column has a label.
.labelled <- function(nm, cols) {
  nm <- as.character(nm)
  shown <- vapply(nm, function(n) {
    l <- attr(cols[[n]], "label", exact = TRUE)
    if (is.null(l) || !nzchar(l)) n else paste0(n, " \u2014 ", l)
  }, "", USE.NAMES = FALSE)
  stats::setNames(nm, shown)
}

# Columns a summary table can have as rows, shown with how they are
# summarized: "AGE \u2014 Age (numbers)".  Not identifiers, flags, dates.
.row_choices <- function(cols, words = c(continuous = "numbers",
                                          categorical = "counts")) {
  if (!length(cols)) return(character())
  ok <- vapply(names(cols), function(nm) {
    !grepl("^(STUDYID|USUBJID|SUBJID|SITEID)$|FL$", nm) &&
      !.date_like(nm, cols[[nm]]) && !is.na(.column_kind(cols[[nm]]))
  }, NA)
  nm <- names(cols)[ok]
  ch <- .labelled(nm, cols)
  kind <- vapply(nm, function(n) .column_kind(cols[[n]]), "", USE.NAMES = FALSE)
  names(ch) <- paste0(names(ch), " (",
                      words[kind],
                      ")")
  ch
}

# A date, a time, or their imputation flag, whatever its type: named so
# (ADaM / SDTM: ...DTC, ...DT, ...DTM, ...TM, ...DTF, ...TMF, ...DY) or
# holding ISO 8601 dates as text.
.date_like <- function(nm, v) {
  if (inherits(v, c("Date", "POSIXt", "difftime"))) return(TRUE)
  if (grepl("(DTC|DTM|DT|TM|DTF|TMF)$", nm)) return(TRUE)
  if (is.character(v)) {
    x <- utils::head(v[!is.na(v) & nzchar(v)], 20L)
    if (length(x) && all(grepl("^[0-9]{4}-[0-9]{2}(-[0-9]{2})?", x))) return(TRUE)
  }
  FALSE
}

# Columns a figure can be split by: named like a treatment (TRT..., ARM...),
# text or a factor, with few values -- not a date or a time (TRTSDT).
.group_choices <- function(cols, max_levels = 12L) {
  if (!length(cols)) return(character())
  ok <- vapply(names(cols), function(nm) {
    v <- cols[[nm]]
    grepl("^TRT|ARM", nm) && !.date_like(nm, v) &&
      (is.character(v) || is.factor(v)) &&
      length(unique(stats::na.omit(v))) <= max_levels
  }, NA)
  .labelled(names(cols)[ok], cols)
}
