# The open report's scope for its cards (tflspec#1096): a function of its
# template's series (its own R/, read by tflspec) has a card as tflspec's
# functions have, its arguments, help and defaults.  tflspec looks such a
# function up only in a report's scope (its code-context entry
# `series_fns`, set by its internal .with_series_fns()); a call with no
# scope sees tflspec's own dictionary only, as before.
#
#   .cards_scope()                   the scope now: tflspec's `series_fns`
#                                    of the open report, NULL for none
#   .cards_scope_set(output, dir)    set it from a report (the screen, when
#                                    another report is opened)
#   .in_cards_scope(expr)            `expr` (a call of tflspec's schema for
#                                    a card) in that scope
#   .cards_scope_key(fn)             what the arg defs' cache keeps a
#                                    function of the scope by
#
# The screen keeps one open report, as it keeps one open study
# (.tpl_study_dir()).

.cards_ctx <- new.env(parent = emptyenv())

.cards_scope <- function() .cards_ctx$scope

# Sets the scope from a report: `output` its SPEC as read (a list with
# `template: name: <series>/<template>`) or a resolved one,
# `study_dir` the study whose copy of the series is read (NULL: the
# series folders).  No report, a report of no template, a series with no
# functions, or a tflspec without them: no scope.  Gives it invisibly.
.cards_scope_set <- function(output = NULL, study_dir = NULL) {
  f <- get0(".series_fns_for", envir = asNamespace("tflspec"), mode = "function",
            inherits = FALSE)
  fns <- if (!is.null(output) && is.function(f)) {
    tryCatch(f(output, study_dir), error = function(e) NULL)
  }
  if (!identical(fns, .cards_ctx$scope)) {
    .cards_ctx$n <- (.cards_ctx$n %||% 0L) + 1L
    .cards_ctx$scope <- fns
  }
  invisible(fns)
}

# `expr` evaluated with tflspec's `series_fns` the scope's (`fns`), and
# back after; with no scope, as it is
.in_cards_scope <- function(expr, fns = .cards_scope()) {
  f <- get0(".with_series_fns_value", envir = asNamespace("tflspec"), mode = "function",
            inherits = FALSE)
  if (is.null(fns) || !is.function(f)) return(expr)
  f(fns, expr)
}

# Whether `fn` (bare or `pkg::fn`) is a function of the scope
.cards_scope_has <- function(fn, fns = .cards_scope()) {
  if (is.null(fns) || !is.character(fn) || length(fn) != 1L || is.na(fn)) return(FALSE)
  own <- c(sub("^.*::", "", names(fns)), attr(fns, "undefined"))
  fn %in% names(fns) || sub("^.*::", "", fn) %in% own
}

# The key the arg defs' cache keeps a function of the scope by (the
# scope's number, a new one each time it changes); NULL for any other
# function (tflspec's: the same in every scope)
.cards_scope_key <- function(fn) {
  if (.cards_scope_has(fn)) paste0("scope", .cards_ctx$n)
}
