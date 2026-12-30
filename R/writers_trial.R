# A TRIAL, never merged: who writes the planner's tables.  One line a writer
# and R process, on stderr: WTRIAL|<what>|<form>|<functions, the writer first>
.wt <- new.env(parent = emptyenv())
.wt_forms <- c("sheets", "ard", "lf", "outputs", "study", "fig")
.wt_stack <- function(n = 7L) {
  cl <- vapply(sys.calls(), function(k) if (is.name(k[[1L]])) as.character(k[[1L]]) else "", "")
  cl <- rev(cl[cl %in% names(asNamespace("tflplanner")) & !startsWith(cl, ".wt") & !grepl("<-", cl)])
  cl <- cl[c(TRUE, cl[-1L] != cl[-length(cl)])[seq_along(cl)]]
  paste(utils::head(cl, n), collapse = "<")
}
.wt_say <- function(...) {
  l <- paste("WTRIAL", ..., sep = "|")
  if (!is.null(.wt[[l]])) return(invisible())
  .wt[[l]] <- TRUE
  f <- Sys.getenv("WTRIAL_FILE")
  if (nzchar(f)) cat(l, "\n", file = paste0(f, ".", Sys.getpid()), append = TRUE, sep = "")
}
.wt_parts <- function(a, b) {
  if (!is.list(a) || !is.list(b)) return("")
  k <- union(names(a), names(b))
  paste(k[!vapply(k, function(i) identical(a[[i]], b[[i]]), NA)], collapse = "+")
}
.wt_put <- function(x, name, value) {
  old <- .subset2(x, name)
  if (name %in% .wt_forms && !identical(old, value)) {
    .wt_say(if (is.null(.subset2(x, "spec"))) "nospec" else "write", paste0(name, ":", .wt_parts(value, old)), .wt_stack())
  }
  cl <- oldClass(x)
  class(x) <- NULL
  x[[name]] <- value
  class(x) <- cl
  x
}
#' @export
`$<-.tflplanner` <- function(x, name, value) .wt_put(x, name, value)
#' @export
`[[<-.tflplanner` <- function(x, i, value) {
  if (is.character(i) && length(i) == 1L) return(.wt_put(x, i, value))
  NextMethod()
}
.wt_sync <- function(body, base, same_meta) {
  d <- setdiff(names(body), "spec")
  d <- d[!vapply(d, function(k) identical(body[[k]], base[[k]]), NA)]
  if (length(d)) for (k in d) .wt_say("ahead", paste0(k, ":", .wt_parts(body[[k]], base[[k]])), .wt_stack(9L))
}
