# A card's arguments as R functions: one check of a value against the
# argument's definition (the field of the builder and set_card_arg() call the
# same), set one argument of a card, add a card.  The writes are the
# builder's (R/builder_content_code.R), a figure's its screen's
# (R/fig_cards.R).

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
#' The same as the cards of a table or a figure in the report tab:
#' `set_card_arg()` sets one argument of a card (a call of a table's plan,
#' `plan_cells` ...; a function a report adds to its figure, `geom_vline`
#' ...), `add_card()` adds a card.  A value the argument's definition does
#' not accept (a word that is not one of its choices, text for a number) is
#' an error that says what the argument takes; R code ([tflspec::tfl_r()]),
#' `NULL`, `NA` and a blank are never one.  The edit is in the planner as it
#' is open; [save_study()] writes it.
#'
#' A figure's cards are the report's own, after its template's.  A new one
#' starts as on the screen (`geom_vline` dashed), and is refused while it
#' lacks what it needs (the line's place).  The arrangement of a figure's
#' plots is set by `set_card_arg()` with `fn = "wrap_plots"`.
#'
#' @param x A `tflplanner`.
#' @param output_id A report.
#' @param fn The card's function (`"plan_cells"`, `"geom_vline"` ...).
#' @param arg The argument.
#' @param value The value; `NULL`, `NA` or `""` takes the argument away (the
#'   function's default; for the arrangement's `plots`, the template's).
#' @param k Which call of `fn`, where there is more than one: of a table's
#'   plan, or of the report's own cards on a figure's plot.  On a table,
#'   `add_card()` writes the first call: a function the plan has already takes
#'   the arguments given.  On a figure it adds one more card.
#' @param plot For a figure whose template has several named plots: the one
#'   the card is on (`NULL`: the first).
#' @param args For `add_card()`: a named list of arguments.
#' @return The `tflplanner`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' s <- create_sample_study(run = FALSE)
#' p <- add_card(s$planner, "14.1.2", "plan_paginate_rows", list(max_rows = 40L))
#' p <- set_card_arg(p, "14.1.2", "plan_paginate_rows", "max_rows", 30)
#' }
#' options(old)
#' @export
set_card_arg <- function(x, output_id, fn, arg, value, k = 1L, plot = NULL) {
  if (.card_of_figure(x, output_id)) return(.fig_set_card(x, output_id, fn, arg, value, k, plot))
  .card_no_plot(plot)
  defs <- .card_defs_checked(fn)
  .card_arg_checked(fn, arg, value, defs)
  its <- builder_items(x, output_id)
  it <- .builder_item_at(its, if (k > 1L) paste0(fn, "#", k) else fn)
  args <- if (is.null(it)) list() else it$args
  if (.card_blank(value)) {
    args[[arg]] <- NULL
  } else {
    args[arg] <- list(.card_typed(value, defs$args[[arg]]$type))
  }
  .builder_item_write(x, output_id, fn, args, k)
}

#' @rdname set_card_arg
#' @export
add_card <- function(x, output_id, fn, args = list(), plot = NULL) {
  if (!is.list(args) || (length(args) && is.null(names(args)))) {
    stop("`args` is a named list.", call. = FALSE)
  }
  if (.card_of_figure(x, output_id)) return(.fig_add_card(x, output_id, fn, args, plot))
  .card_no_plot(plot)
  defs <- .card_defs_checked(fn)
  for (a in names(args)) .card_arg_checked(fn, a, args[[a]], defs)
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

# An argument the function has, and a value its definition accepts
.card_arg_checked <- function(fn, arg, value, defs) {
  if (!arg %in% defs$formals) {
    stop("`", fn, "` has no argument `", arg, "`: ", paste(defs$formals, collapse = ", "), ".",
         call. = FALSE)
  }
  if (!.card_blank(value)) {
    p <- .card_value_problem(fn, arg, value, defs)
    if (!is.null(p)) stop(as.character(p), call. = FALSE)
  }
}

.card_blank <- function(value) {
  is.null(value) || (length(value) == 1L && (is.na(value) || !nzchar(trimws(as.character(value)))))
}

# Text typed in a field is read as the argument's type; a whole number for an
# integer argument is an integer
.card_typed <- function(value, type) {
  if (inherits(value, c("tfl_r", "tfl_unset"))) value
  else if (is.character(value)) .coerce_value(value, type)
  else if (is.numeric(value) && identical(type, "integer") && value == round(value)) as.integer(value)
  else value
}

.card_no_plot <- function(plot) {
  if (!is.null(plot)) stop("`plot` is for a figure's report.", call. = FALSE)
}

# ---- a figure's cards ------------------------------------------------------------

.card_of_figure <- function(x, output_id) {
  is.null(.part_of(output_id)) && identical(report_info(x, output_id)$type, "figure")
}

# `edit(content, base)` written into a figure's report, as its screen writes
# it (the study's series copies read as the app reads them)
.fig_card_write <- function(x, output_id, plot, edit) {
  dir <- .tpl_study_dir()
  on.exit(.tpl_study_dir(dir))
  .tpl_study_dir(x$spec$study$dir)
  o <- x$spec$outputs[[output_id]]
  tpl <- .tpl_of(x, output_id)
  base <- if (!is.null(tpl)) .fig_base(o, x$spec$study, plot)
  if (is.null(base)) {
    why <- if (is.null(tpl)) "it names no template" else
      if (inherits(o$content, "tfl_r")) "its content is its own R code" else {
        o$content <- NULL
        # safe: why the template cannot be read is the reason given
        tryCatch({
          .resolved_last(o, x$spec$study)
          "its template does not give a plot's items (a function draws it)"
        }, error = conditionMessage)
      }
    stop("The figure ", output_id, " takes no cards: ", why, ".", call. = FALSE)
  }
  if (!is.null(plot) && !identical(plot, base$plot)) {
    stop("This figure has no plot `", plot[1L], "`: ",
         if (length(base$plots)) paste0("its plots are ", paste(base$plots, collapse = ", ")) else
           "its one plot has no name, leave `plot` out", ".", call. = FALSE)
  }
  o$content <- edit(o$content, base)
  .write_report_population(x, output_id, output = o)
}

.fig_defs_checked <- function(fn) {
  if (!is.character(fn) || length(fn) != 1L || !isTRUE(.fig_kind(fn) %in% .fig_kinds)) {
    stop("`", as.character(fn)[1L], "` is not a card function of a figure (the arrangement of the plots, ",
         .fig_layout_fn, ", is set by set_card_arg()).", call. = FALSE)
  }
  spec_card_defs(fn)
}

# The arguments a card is written with: `changed` (by name; a blank takes one
# away) put on the item's as the screen's fields read back would be
.fig_card_args <- function(item, fn, changed, defs) {
  read <- item$args %||% list()
  for (a in intersect(defs$formals, names(changed))) {
    v <- changed[[a]]
    read[[a]] <- if (!.card_blank(v)) if (length(v) == 1L) .card_typed(v, defs$args[[a]]$type) else v
  }
  spec_card_args(read, item, fn, defs)
}

# a card that lacks what it needs is not written, as on the screen
.fig_card_complete <- function(fn, args) {
  miss <- .fig_missing(fn, args)
  if (!is.null(miss)) stop("`", fn, "`: ", sub("^Not written yet: ", "", miss), call. = FALSE)
}

.fig_add_card <- function(x, output_id, fn, args, plot) {
  defs <- .fig_defs_checked(fn)
  for (a in names(args)) .card_arg_checked(fn, a, args[[a]], defs)
  .fig_card_write(x, output_id, plot, function(content, base) {
    items <- .fig_items(content, base)
    args <- .fig_card_args(list(args = .fig_starter[[fn]] %||% list()), fn, args, defs)
    .fig_card_complete(fn, args)
    id <- .fig_new_id(fn, c(base$ids, .fig_ids(items)))
    .fig_with(content, base, .fig_put(items, id, fn, args))
  })
}

.fig_set_card <- function(x, output_id, fn, arg, value, k, plot) {
  layout <- identical(fn, .fig_layout_fn)
  defs <- if (layout) .card_defs_checked(fn) else .fig_defs_checked(fn)
  .card_arg_checked(fn, arg, value, defs)
  changed <- stats::setNames(list(value), arg)
  .fig_card_write(x, output_id, plot, function(content, base) {
    if (layout) {
      # (it is the whole figure's)
      if (!is.null(plot)) stop("`", fn, "` arranges the plots: leave `plot` out.", call. = FALSE)
      if (is.null(base$layout)) stop("This figure has one plot: no arrangement to set.", call. = FALSE)
      if (arg == "plots" && !all(unlist(value) %in% base$plots)) {
        stop("`plots` takes the figure's plots: ", paste(base$plots, collapse = ", "), ".", call. = FALSE)
      }
      args <- .fig_card_args(.fig_layout_item(content, base$layout), fn, changed, defs)
      return(.fig_layout_with(content, base$layout, args))
    }
    items <- .fig_items(content, base)
    own <- sort(c(.fig_over(items, base), .fig_added(items, base)))
    own <- own[vapply(items[own], function(it) identical(it$fn, fn), NA)]
    if (!isTRUE(k %in% seq_along(own))) {
      stop("The report has ", length(own), " `", fn, "` card(s) of its own on this figure: add one with add_card().",
           call. = FALSE)
    }
    it <- items[[own[[k]]]]
    args <- .fig_card_args(it, fn, changed, defs)
    .fig_card_complete(fn, args)
    .fig_with(content, base, .fig_put(items, it$id, fn, args))
  })
}
