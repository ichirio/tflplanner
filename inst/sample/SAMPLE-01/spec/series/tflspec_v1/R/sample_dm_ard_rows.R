#' The ARD of a demographics table from a definition table (a sample analysis function)
#'
#' A sample of a series function and its definition (tflspec_v1/R/): any R
#' function of the series becomes a card once its roxygen has a
#' `@section tflspec:` (its dictionary entry, below).  It is an analysis function: it
#' returns ARD rows only, one definition row (an analysis variable) at a
#' time, each tagged with its row's `analysis_id`.  tflspec_v1's
#' templates build this with cards (t_summary's analysis rows), the template to use; this
#' sample shows how a company defines a function of its own, and may be
#' deleted from its copy of the series.
#'
#' @param data The subjects (one row a subject).
#' @param by The column variable(s), unquoted.
#' @param defs The definition table, one row an analysis variable: a data
#'   frame or a list of rows, with
#'   `analysis_id` (empty: the variable's name), `variable`, `type`
#'   (`continuous` or `categorical`), `statistics` (the statistics, `|`
#'   between them; empty: the type's default), `format`, `label` and
#'   `order` (the table's order; empty: as written).  `format` and `label`
#'   are the table's, not read here.
#' @param denominator The rows a categorical percentage divides by.
#' @param overall Whether the whole (no groups) is analysed too: a Total
#'   column.
#' @param missing Whether a categorical variable's missing values are a
#'   level of their own.
#' @param missing_text That level's text.
#' @return A cards ARD with an `analysis_id` column.
#' @section tflspec:
#' ```yaml
#' # label: the card's title in the card editor and the dictionary (en, ja).
#' label: {en: "Summary ARD from a definition table"}
#' # description: one line saying what the function does (the editor's
#' # help, the AI kit's dictionary).
#' description: "Each definition row's analysis (continuous or categorical), tagged with the row's analysis_id."
#' # args: an argument's type (the card's widget and the check).  The
#' # names and defaults come from the function's formals, the help from
#' # @param: write only what they cannot say.
#' args:
#'   defs: {type: "rows<analysis_id, variable, type, statistics, format, label, order>"}
#'   overall: {type: logical}
#'   missing: {type: logical}
#'   missing_text: {type: string}
#' ```
sample_dm_ard_rows <- function(data, by, defs, denominator = data, overall = FALSE,
                               missing = TRUE, missing_text = "Missing") {
  by <- all.vars(substitute(by))
  # (`overall`: a subject under several treatments would count once for each)
  if (isTRUE(overall) && "USUBJID" %in% names(data) && all(by %in% names(data))) {
    data <- values_one_group(data, "USUBJID", by, "sample_dm_ard_rows()", "a Total column")
  }
  # (the table as a report gives it: a list of rows, each a map)
  if (!is.data.frame(defs)) {
    cols <- c("analysis_id", "variable", "type", "statistics", "format", "label", "order")
    defs <- as.data.frame(lapply(stats::setNames(cols, cols), function(k) {
      vapply(defs, function(r) if (is.null(r[[k]])) NA_character_ else paste(unlist(r[[k]]), collapse = "|"), "")
    }), stringsAsFactors = FALSE)
  }
  given <- function(x) if (is.null(x) || is.na(x) || !nzchar(x)) NULL else x
  ord <- suppressWarnings(as.numeric(defs$order))
  if (any(!is.na(ord))) defs <- defs[order(ord, seq_len(nrow(defs)), na.last = TRUE), , drop = FALSE]
  blank <- function(d) dplyr::mutate(d, dplyr::across(dplyr::where(is.character), ~ dplyr::na_if(.x, "")))
  # (the Total column's subjects are those of the groups: a subject with no
  # group is in none of the columns, as t_summary's Total)
  grouped <- function(d) {
    if (!is.data.frame(d) || !all(by %in% names(d))) return(d)
    d[Reduce(`&`, lapply(by, function(k) !is.na(d[[k]]) & as.character(d[[k]]) != "")), , drop = FALSE]
  }
  # one definition row's ARD, by the groups `g`
  one <- function(i, g) {
    data <- if (length(g)) data else grouped(data)
    denominator <- if (length(g)) denominator else grouped(denominator)
    v <- defs$variable[i]
    stats <- given(defs$statistics[i])
    stats <- if (is.null(stats)) NULL else strsplit(stats, "|", fixed = TRUE)[[1L]]
    if (identical(defs$type[i], "continuous")) {
      return(cards::ard_summary(data, by = dplyr::all_of(g), variables = dplyr::all_of(v),
                                statistic = ~ cards::continuous_summary_fns(
                                  if (is.null(stats)) c("N", "mean", "sd", "median", "min", "max") else stats)))
    }
    # (as the cards' program: the missing level first, only where a value is
    # missing, SR1378; then blanks as NA and the variable's unused levels
    # dropped)
    d <- data
    if (isTRUE(missing)) {
      # (only a missing value of a row in a group counts: a subject no group
      # has is not the table's)
      d[[v]] <- missing_level(d[[v]], missing_text, if (length(by)) do.call(in_group, unname(as.list(d[by]))))
    }
    d <- blank(d)
    # (the missing row's own level of a factor stays, with 0: SR1378)
    if (is.factor(d[[v]])) d[[v]] <- drop_unused_levels(d[[v]], if (isTRUE(missing)) missing_text)
    cards::ard_tabulate(d, by = dplyr::all_of(g), variables = dplyr::all_of(v),
                        denominator = denominator, statistic = ~ if (is.null(stats)) c("n", "N", "p") else stats)
  }
  # the groups across, and with `overall` the whole (a Total column)
  groups <- c(list(by), if (isTRUE(overall)) list(character()))
  out <- list()
  for (g in groups) {
    for (i in seq_len(nrow(defs))) {
      a <- one(i, g)
      # each row's ARD tagged with its analysis_id (tag_ard() keeps it)
      id <- given(defs$analysis_id[i])
      a$analysis_id <- if (is.null(id)) defs$variable[i] else id
      out[[length(out) + 1L]] <- a
    }
  }
  dplyr::bind_rows(out)
}
