# A code list's display attributes -- `colour`, `fill`, `shape`, `linetype`
# of a value, which a figure draws its groups by (2-3-3, 2-3-3-1).  No
# screen edits them: the app keeps them as the files have them.  Which they
# are is tflspec's one list; here is how the app's rows carry them.
#
# - In a sheet's rows they are optional columns, there only when a row has a
#   value: a study without them has the sheets and the files it always had.
# - In the study's lists (study$codelists: codes and labels) they are its
#   attribute "display", by list and code.

# The optional columns of a sheet (none: character())
.sheet_optional <- function(sheet) as.character(.tflspec_fn(".ard_spec_optional")[[sheet]])

# Of these rows of `sheet`, the optional columns with a value in some row
.sheet_optional_used <- function(d, sheet) {
  cols <- intersect(.sheet_optional(sheet), names(d))
  cols[vapply(cols, function(k) any(!is.na(d[[k]]) & nzchar(trimws(as.character(d[[k]])))), NA)]
}

# Rows of `sheet` without the optional columns no row has a value in
.sheet_optional_drop <- function(d, sheet) {
  gone <- setdiff(intersect(.sheet_optional(sheet), names(d)), .sheet_optional_used(d, sheet))
  if (length(gone)) d[setdiff(names(d), gone)] else d
}

# Several frames of rows of `sheet`, each with every optional column one of
# them has (blank where it had none), last and in one order
.sheet_optional_even <- function(parts, sheet) {
  cols <- intersect(.sheet_optional(sheet), unlist(lapply(parts, names)))
  if (!length(cols)) return(parts)
  lapply(parts, function(d) {
    for (k in setdiff(cols, names(d))) d[[k]] <- rep(NA_character_, nrow(d))
    d[c(setdiff(names(d), cols), cols)]
  })
}

# Rows of `sheet` one under the other
.sheet_rbind <- function(sheet, ...) {
  .sheet_optional_drop(do.call(rbind, .sheet_optional_even(list(...), sheet)), sheet)
}

# A code list's rows `rows` with the columns `cols` they do not say (none
# of these names) as `old` has them for the same value of the same variable
.codelist_carry <- function(rows, old, cols) {
  key <- function(d) paste(d$variable, d$value, sep = "\r")
  for (k in setdiff(intersect(cols, names(old)), names(rows))) {
    rows[[k]] <- old[[k]][match(key(rows), key(old))]
  }
  rows
}

# The list `name` of the study's lists `cl` as rows: value, label (NA: the
# list has none), and the display attributes some value of it has
.study_codelist_rows <- function(cl, name) {
  x <- cl[[name]]
  codes <- .scl_codes(x)
  d <- data.frame(value = codes, stringsAsFactors = FALSE)
  d$label <- if (is.null(names(x))) rep(NA_character_, length(x)) else as.character(unname(x))
  shown <- attr(cl, "display")[[name]]
  for (k in .sheet_optional("codelists")) {
    d[[k]] <- vapply(codes, function(v) as.character(shown[[v]][[k]] %||% NA_character_)[1L], "", USE.NAMES = FALSE)
  }
  .sheet_optional_drop(d, "codelists")
}

# ... with the code as the label of a list that has none
.study_codelist_shown <- function(cl, name) {
  d <- .study_codelist_rows(cl, name)
  if (is.null(names(cl[[name]]))) d$label <- d$value
  d
}

# What tflspec's check says of an attribute it cannot read, its sentences
# word for word with %s for the names and values: .error_view() and the
# review say each in the app's language (inst/i18n/strings/codelists.csv)
.codelist_display_texts <- c(
  "code list %s, value \"%s\": `color` is not a key of a code list's value: write `colour`.",
  paste0("code list %s, value \"%s\": %s \"%s\" is not a colour. Write an R colour name (grey50, steelblue) ",
         "or \"#RRGGBB\", in quotes."),
  "code list %s, value \"%s\": shape \"%s\" is not a point shape. Write a number from 0 to 25 or one of: %s.",
  paste0("code list %s, value \"%s\": linetype \"%s\" is not a line type. Write one of: %s; ",
         "or a dash pattern such as \"44\"."))
