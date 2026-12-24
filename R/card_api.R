# A card's arguments as R functions: one check of a value against the
# argument's definition (the field of the builder and set_card_arg() call the
# same), set one argument of a card, add a card.  The writes are the
# builder's (R/builder_content_code.R).

# Why a value does not fit the argument `arg` of the card function `fn`, or
# NULL: tflspec's one check by the definition's type (number, integer,
# logical, enum -- nothing else is judged; R code, !unset and a blank are
# never a problem).  A range of the definition, if one comes, is one more
# line here.  The text carries what the argument takes (attributes `kinds`,
# `enum`, `value`).
.card_value_problem <- function(fn, arg, value, defs = spec_card_defs(fn)) {
  d <- defs$args[[arg]]
  if (is.null(d)) return(NULL)
  tflspec::.arg_type_problem(value, d$def_type %||% d$type, arg)
}

# The problem as the field says it, in the app's language: what the field
# takes, and the value typed
.card_problem_text <- function(p, t = identity) {
  words <- c(
    if ("number" %in% attr(p, "kinds")) t("a number"),
    if ("integer" %in% attr(p, "kinds")) t("a whole number"),
    if ("logical" %in% attr(p, "kinds")) t("TRUE or FALSE"),
    if (length(attr(p, "enum"))) sprintf(t("one of %s"), paste(attr(p, "enum"), collapse = ", ")))
  w <- paste(words, collapse = " / ")
  # (a number field the browser cannot read: the text is not known)
  if (is.null(attr(p, "value"))) sprintf(t("Takes %s."), w) else
    sprintf(t("Takes %s, not \"%s\"."), w, attr(p, "value"))
}

#' Set an argument of a card, or add a card
#'
#' The same as the card of a table in the report tab: `set_card_arg()` sets
#' one argument of a card (a call of the report's table plan, `plan_cells`
#' ...), `add_card()` adds a card.  A value the argument's definition does
#' not accept (a word that is not one of its choices, text for a number) is
#' an error that says what the argument takes; R code ([tflspec::tfl_r()]),
#' `NULL`, `NA` and a blank are never one.  The edit is in the planner as it
#' is open; [save_study()] writes it.
#'
#' @param x A `tflplanner`.
#' @param output_id A report.
#' @param fn The card's function (`"plan_cells"` ...).
#' @param arg The argument.
#' @param value The value; `NULL`, `NA` or `""` takes the argument away (the
#'   function's default).
#' @param k Which call of `fn`, where the plan has more than one.  `add_card()`
#'   writes the first call: a function the plan has already takes the
#'   arguments given.
#' @param args For `add_card()`: a named list of arguments.
#' @return The `tflplanner`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' s <- create_sample_study(run = FALSE)
#' p <- add_card(s$planner, "T-14-1-1", "plan_paginate_rows", list(max_rows = 40L))
#' p <- set_card_arg(p, "T-14-1-1", "plan_paginate_rows", "max_rows", 30)
#' }
#' options(old)
#' @export
set_card_arg <- function(x, output_id, fn, arg, value, k = 1L) {
  defs <- .card_defs_checked(fn)
  if (!arg %in% defs$formals) {
    stop("`", fn, "` has no argument `", arg, "`: ", paste(defs$formals, collapse = ", "), ".",
         call. = FALSE)
  }
  blank <- is.null(value) || (length(value) == 1L && (is.na(value) || !nzchar(trimws(as.character(value)))))
  if (!blank) {
    p <- .card_value_problem(fn, arg, value, defs)
    if (!is.null(p)) stop(as.character(p), call. = FALSE)
  }
  its <- builder_items(x, output_id)
  it <- .builder_item_at(its, if (k > 1L) paste0(fn, "#", k) else fn)
  args <- if (is.null(it)) list() else it$args
  if (blank) {
    args[[arg]] <- NULL
  } else {
    ty <- defs$args[[arg]]$type
    # (text typed in a field is read as the argument's type; a whole number
    # for an integer argument is an integer)
    args[arg] <- list(if (inherits(value, c("tfl_r", "tfl_unset"))) value
                      else if (is.character(value)) .coerce_value(value, ty)
                      else if (is.numeric(value) && identical(ty, "integer") && value == round(value)) as.integer(value)
                      else value)
  }
  .builder_item_write(x, output_id, fn, args, k)
}

#' @rdname set_card_arg
#' @export
add_card <- function(x, output_id, fn, args = list()) {
  defs <- .card_defs_checked(fn)
  if (!is.list(args) || (length(args) && is.null(names(args)))) {
    stop("`args` is a named list.", call. = FALSE)
  }
  bad <- setdiff(names(args), defs$formals)
  if (length(bad)) {
    stop("`", fn, "` has no argument `", bad[1L], "`: ", paste(defs$formals, collapse = ", "), ".",
         call. = FALSE)
  }
  for (a in names(args)) {
    p <- .card_value_problem(fn, a, args[[a]], defs)
    if (!is.null(p)) stop(as.character(p), call. = FALSE)
  }
  # (the card's first call, as the screen's switch writes it: a function the
  # plan has already takes these arguments)
  .builder_item_write(x, output_id, fn, args, 1L)
}

# The card function's definitions, or the error of a name that is not one
.card_defs_checked <- function(fn) {
  if (!is.character(fn) || length(fn) != 1L || is.na(fn) || is.null(.schema_of(fn))) {
    stop("`", as.character(fn)[1L], "` is not a card function of the table plan.", call. = FALSE)
  }
  spec_card_defs(fn)
}
