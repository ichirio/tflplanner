# The app's values (`rv` of R/srv_study.R), and a save that changes nothing
# the screens show (tflplanner#749).

# shiny's reactiveValues(), but the planner and the study (`quiet`) are kept
# beside it, each with a number that is what its readers wait on: set as
# usual (rv$p <- ), whoever read it runs again when it is another one, as
# with reactiveValues(); set by .set_quiet(), nobody does.
.app_values <- function(..., quiet = c("p", "study")) {
  v <- list(...)
  held <- new.env(parent = emptyenv())
  for (k in quiet) assign(k, v[[k]], envir = held)
  own <- v[setdiff(names(v), quiet)]
  own[paste0(".ver_", quiet)] <- 0L
  structure(list(values = do.call(shiny::reactiveValues, own), held = held), class = "tfl_app_values")
}

#' @export
`$.tfl_app_values` <- function(x, name) {
  x <- unclass(x)
  if (!exists(name, envir = x$held, inherits = FALSE)) return(x$values[[name]])
  x$values[[paste0(".ver_", name)]]
  get(name, envir = x$held, inherits = FALSE)
}

#' @export
`[[.tfl_app_values` <- function(x, name) `$.tfl_app_values`(x, name)

#' @export
`$<-.tfl_app_values` <- function(x, name, value) {
  u <- unclass(x)
  if (!exists(name, envir = u$held, inherits = FALSE)) {
    v <- u$values
    v[[name]] <- value
    return(x)
  }
  if (identical(get(name, envir = u$held, inherits = FALSE), value)) return(x)
  assign(name, value, envir = u$held)
  v <- u$values
  k <- paste0(".ver_", name)
  v[[k]] <- shiny::isolate(v[[k]]) + 1L
  x
}

#' @export
`[[<-.tfl_app_values` <- function(x, name, value) `$<-.tfl_app_values`(x, name, value)

.set_quiet <- function(rv, name, value) {
  held <- unclass(rv)$held
  if (!exists(name, envir = held, inherits = FALSE)) stop("not a quiet value: ", name, call. = FALSE)
  assign(name, value, envir = held)
  invisible()
}

# Whether a save gave back what the screens already show: `mine`, the
# planner it was given, and `saved`, the one it made, are the same but for
# the spec's own records -- its files' text and the sheets they were written
# from follow an edit only when it is saved; compared as the screens read
# them (.spec_now()), without the save's stamps.  FALSE when anything else
# is new: widths filled in, another's edits merged, a change made outside
# in a part of the spec that no sheet holds.
# (`now`: .spec_now(mine), made before the save -- the screens had it then,
# the save makes its own)
.save_shows_nothing_new <- function(mine, saved, now = .spec_now(mine)) {
  if (!.same_planner(mine, saved)) return(FALSE)
  # (kept rows another session's save brought: the grids draw them)
  if (!identical(mine$kept, saved$kept)) return(FALSE)
  if (is.null(mine$spec) || is.null(saved$spec)) return(identical(mine$spec, saved$spec))
  # (a report whose file is new: some screens read the spec as it is, and
  # had none of it)
  if (!setequal(names(mine$spec$where), names(saved$spec$where))) return(FALSE)
  stamps <- c("created", "updated", "tflplanner")
  view <- function(sp) {
    sp$base <- sp$meta <- sp$origin <- NULL
    if (is.list(sp$study$study)) sp$study$study <- sp$study$study[setdiff(names(sp$study$study), stamps)]
    # (a report with no content: none, or an empty list read back)
    sp$outputs <- lapply(sp$outputs, function(o) {
      if (is.list(o) && !length(o$content)) o["content"] <- list(NULL)
      o
    })
    f <- .study_file()
    if (is.character(sp$text[[f]])) {
      sp$text[[f]] <- grep(paste0("^(", paste(stamps, collapse = "|"), "):"), sp$text[[f]], value = TRUE, invert = TRUE)
    }
    if (length(names(sp$text))) sp$text <- sp$text[order(names(sp$text))]
    sp
  }
  identical(view(now), view(saved$spec))
}

# Whether two studies are the same but for their planner, the save's list
# of files and its stamps: what the screens read of `rv$study`
.same_study <- function(a, b) {
  view <- function(s) {
    s <- unclass(s)
    s <- s[setdiff(names(s), c("planner", "planner_saved", "files", "setup_note", "ard_no_ard", "ard_problem"))]
    s$meta <- s$meta[setdiff(names(s$meta), c("created", "updated", "saved", "tflplanner"))]
    s[order(names(s))]
  }
  identical(view(a), view(b))
}
