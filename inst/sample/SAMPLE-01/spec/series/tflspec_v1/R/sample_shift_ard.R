#' The ARD of a shift table from its conditions (a sample analysis function)
#'
#' A sample of a series function and its definition (tflspec_v1/R/): any R
#' function of the series becomes a card once its roxygen has a
#' `@section tflspec:` (its dictionary entry, below).  It is an analysis
#' function: it returns ARD rows only, one condition (one analysis) at a
#' time, each tagged with its condition's `analysis_id`.  A condition is a
#' parameter's value and, if given, an R condition on the records (a
#' visit), so one parameter may be two analyses.  tflspec_v1's templates
#' build this with cards (t_shift's analysis row, an analysis a
#' parameter), the template to use; this sample shows how a company defines
#' a function of its own, and may be deleted from its copy.
#'
#' It makes the calls t_shift's analysis makes, with the same
#' functions (cards' `ard_tabulate()`, the study helpers'
#' `missing_level()`), so the counts are the same: the cells (by the
#' groups, the parameter and the category after baseline), and with the
#' totals the Total row, the Total column and their corner.  The formats
#' are not its job: the analysis row's `formats:` formats its ARD, as it
#' does a card's.
#'
#' @param data The records, one a subject and parameter (the report's
#'   `rec_sub`).
#' @param by The column variable(s), unquoted.
#' @param defs The conditions, one row an analysis: a data frame or a list
#'   of rows, with `analysis_id` (empty: the parameter's value),
#'   `param` (a value of `param_var`), `where` (an R condition on the
#'   records, as text; empty for all of the parameter's), `label` and
#'   `order` (the analyses' order; empty: as written).  `label` is the
#'   table's, not read here.
#' @param param_var The parameter's variable (`"PARAMCD"`).
#' @param baseline_var,post_var The category at baseline (the rows) and
#'   after it (the columns under each group).  (A row's keys `post:` and
#'   `conditions:` are the ARD spec's own: the arguments take other names.)
#' @param statistics The statistics of a count.
#' @param denominator The subjects a percentage divides by.
#' @param missing Whether a subject with no category at baseline is a row
#'   of its own (a row's `missing_row:` is the ARD spec's own: the argument
#'   takes another name).
#' @param missing_text That row's label.
#' @param baseline_total,post_total Whether a Total row (all the categories
#'   at baseline) and a Total column (all those after it) are counted.
#' @param overall Whether the whole (no groups) is analysed too: the Total
#'   group column, of the subjects of the groups (a subject with no group is
#'   in none).
#' @return A cards ARD with an `analysis_id` column.
#' @section tflspec:
#' ```yaml
#' # label: the card's title in the card editor and the dictionary (en, ja).
#' label: {en: "Shift ARD from conditions"}
#' # description: one line saying what the function does (the editor's
#' # help, the AI kit's dictionary).
#' description: "Each condition's shift counts (a parameter, and a condition on the records), tagged with the condition's analysis_id."
#' # args: an argument's type (the card's widget and the check).  The
#' # names and defaults come from the function's formals, the help from
#' # @param: write only what they cannot say.
#' args:
#'   defs: {type: "rows<analysis_id, param, where, label, order>"}
#'   param_var: {type: column}
#'   baseline_var: {type: column}
#'   post_var: {type: column}
#'   statistics: {type: "list<string>"}
#'   missing: {type: logical}
#'   missing_text: {type: string}
#'   baseline_total: {type: logical}
#'   post_total: {type: logical}
#'   overall: {type: logical}
#' ```
sample_shift_ard <- function(data, by, defs, param_var = "PARAMCD",
                             baseline_var = "BNRIND", post_var = "ANRIND",
                             statistics = c("n", "N", "p"), denominator = data,
                             missing = TRUE, missing_text = "Missing",
                             baseline_total = TRUE, post_total = FALSE, overall = FALSE) {
  by <- all.vars(substitute(by))
  # (`overall`: a subject under several treatments would count once for each)
  if (isTRUE(overall) && "USUBJID" %in% names(data) && all(by %in% names(data))) {
    data <- values_one_group(data, "USUBJID", by, "sample_shift_ard()", "a Total column")
  }
  # (the conditions as a report gives them: a list of rows, each a map)
  if (!is.data.frame(defs)) {
    cols <- c("analysis_id", "param", "where", "label", "order")
    defs <- as.data.frame(lapply(stats::setNames(cols, cols), function(k) {
      vapply(defs, function(r) if (is.null(r[[k]])) NA_character_ else as.character(r[[k]]), "")
    }), stringsAsFactors = FALSE)
  }
  given <- function(x) if (is.null(x) || is.na(x) || !nzchar(x)) NULL else x
  ord <- suppressWarnings(as.numeric(defs$order))
  if (any(!is.na(ord))) {
    defs <- defs[order(ord, seq_len(nrow(defs)), na.last = TRUE), , drop = FALSE]
  }
  # (as t_shift's program: the missing level at baseline first)
  grp <- if (length(by)) do.call(in_group, unname(as.list(data[by])))
  if (isTRUE(missing)) data[[baseline_var]] <- missing_level(data[[baseline_var]], missing_text, grp)
  # (and the missing category after baseline, a column of its own, only when
  # a record lacks it: SR1376, as t_shift's SHIFT row makes it)
  if (anyNA(data[[post_var]])) data[[post_var]] <- missing_level(data[[post_var]], missing_text, grp)
  # the calls: the cells, and with the totals the Total row, the Total
  # column and their corner (the variables and the groups of each)
  calls <- list(list(by = c(by, param_var, post_var), variables = baseline_var))
  if (isTRUE(baseline_total)) calls <- c(calls, list(list(by = c(by, param_var), variables = post_var)))
  if (isTRUE(post_total)) calls <- c(calls, list(list(by = c(by, param_var), variables = baseline_var)))
  if (isTRUE(baseline_total) && isTRUE(post_total)) {
    calls <- c(calls, list(list(by = by, variables = param_var)))
  }
  # one condition's records
  records <- function(i, data) {
    d <- data[as.character(data[[param_var]]) %in% defs$param[i], , drop = FALSE]
    w <- given(defs$where[i])
    if (!is.null(w)) d <- d[with(d, eval(str2lang(w))) %in% TRUE, , drop = FALSE]
    d
  }
  # (the categories as factors over all the records, as t_shift's one call
  # has them: a combination no record of a condition has is a count of 0,
  # not a missing cell; the parameter's own values are not, a condition
  # counts its parameter only)
  lv <- function(x) factor(x, levels = if (is.factor(x)) levels(x) else sort(unique(as.character(x[!is.na(x)]))))
  data <- dplyr::mutate(data, dplyr::across(dplyr::any_of(c(by, baseline_var, post_var)), lv))
  grouped <- function(d) {
    if (!is.data.frame(d) || !all(by %in% names(d))) return(d)
    d[Reduce(`&`, lapply(by, function(k) !is.na(d[[k]]))), , drop = FALSE]
  }
  out <- list()
  for (cl in calls) {
    # (blanks as NA and the call's variable's unused levels dropped, over all
    # the records, as the program of t_shift's calls does)
    dl <- dplyr::mutate(data, dplyr::across(dplyr::where(is.character), ~ dplyr::na_if(.x, "")),
                        dplyr::across(dplyr::any_of(cl$variables) & dplyr::where(is.factor),
                                      ~ drop_unused_levels(.x, if (isTRUE(missing)) missing_text)))
    # the call, and with `overall` again without the groups, on the subjects of the groups
    for (whole in c(FALSE, if (isTRUE(overall)) TRUE)) {
      by_cl <- if (whole) setdiff(cl$by, by) else cl$by
      for (i in seq_len(nrow(defs))) {
        d <- records(i, if (whole) grouped(dl) else dl)
        a <- cards::ard_tabulate(d, by = dplyr::all_of(by_cl), variables = dplyr::all_of(cl$variables),
                                 denominator = if (whole) grouped(denominator) else denominator,
                                 statistic = ~ statistics)
        # each condition's ARD tagged with its analysis_id (tag_ard() keeps it)
        id <- given(defs$analysis_id[i])
        a$analysis_id <- if (is.null(id)) defs$param[i] else id
        out[[length(out) + 1L]] <- a
      }
    }
  }
  dplyr::bind_rows(out)
}
