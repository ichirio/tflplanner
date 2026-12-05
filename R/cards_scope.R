# The open report's scope for its cards (tflspec#1096): a function of its
# template's series (its own R/, read by tflspec) has a card as tflspec's
# functions have, its arguments, help and defaults.  tflspec sees such a
# function only in a report's scope, tflspec::tfl_with_series_fns(); a
# call out of it sees tflspec's own dictionary only, as before.
#
#   .cards_scope()                   the scope's own function entries (by
#                                    bare name), NULL for none
#   .cards_scope_set(output, study)  set it from a report (the screen, when
#                                    another report is opened)
#   .in_cards_scope(expr)            `expr` (a call of tflspec's schema for
#                                    a card) in that scope
#   .cards_scope_key(fn)             what the arg defs' cache keeps a
#                                    function of the scope by
#
# The screen keeps one open report, as it keeps one open study
# (.tpl_study_dir()).

.cards_ctx <- new.env(parent = emptyenv())

# whether tflspec has the scope (tflspec#1096)
.cards_scope_ok <- function() "tfl_with_series_fns" %in% getNamespaceExports("tflspec")

.cards_scope <- function() .cards_ctx$own

# Sets the scope from a report: `output` its SPEC (a tfl_output, or a list
# with `template: name: <series>/<template>`), `study` the study (its spec
# or its folder) whose copy of the series is read; NULL: the series
# folders.  A report given with its study's spec is resolved once here, so
# each call in its scope reads its series no more (the resolved report
# keeps its functions).  No report, a report of no template, a series with
# no functions, or a tflspec without the scope: none.  Gives the scope's
# own entries invisibly.
.cards_scope_set <- function(output = NULL, study = NULL) {
  out <- NULL
  own <- NULL
  if (!is.null(output) && .cards_scope_ok()) {
    if (inherits(output, "tfl_output") && inherits(study, "tfl_study_spec")) {
      r <- tryCatch(suppressWarnings(suppressMessages(tflspec::tfl_resolve_output(output, study))),
                    error = function(e) NULL)
      if (!is.null(r)) output <- r
    }
    # (the scope's own entries: those tfl_schema() lists in it only)
    base <- names(tflspec::tfl_schema())
    all <- tryCatch(tflspec::tfl_with_series_fns(output, tflspec::tfl_schema(), study = study),
                    error = function(e) NULL)
    own <- all[setdiff(names(all), base)]
    if (length(own)) out <- list(output = output, study = study) else own <- NULL
  }
  if (!identical(own, .cards_ctx$own)) {
    .cards_ctx$n <- (.cards_ctx$n %||% 0L) + 1L
  }
  .cards_ctx$own <- own
  .cards_ctx$scope <- out
  invisible(own)
}

# `expr` evaluated in the scope (tflspec::tfl_with_series_fns()); with no
# scope, as it is
.in_cards_scope <- function(expr) {
  sc <- .cards_ctx$scope
  if (is.null(sc)) return(expr)
  tflspec::tfl_with_series_fns(sc$output, expr, study = sc$study)
}

# The key the arg defs' cache keeps a function of the scope by (the
# scope's number, a new one each time its functions change); NULL for any
# other function (tflspec's: the same in every scope)
.cards_scope_key <- function(fn) {
  own <- .cards_ctx$own
  if (is.null(own) || !is.character(fn) || length(fn) != 1L || is.na(fn)) return(NULL)
  if (sub("^.*::", "", fn) %in% names(own)) paste0("scope", .cards_ctx$n)
}
