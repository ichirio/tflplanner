# A memo for one call that writes the AI's requests (tfl_ai_write_requests())
#
# Each request's prompt is made with the same parts: the series' templates
# and their arguments, the schema of an answer, the ARD's fields.  Within
# one call nothing these are read from changes (the call writes only its
# requests), so each is made once and kept until the call returns; outside
# such a call nothing is kept.  A value made with a warning is not kept, so
# each make still says it.

.ai_call_memo <- new.env(parent = emptyenv())
.ai_call_memo$depth <- 0L
.ai_call_memo$values <- list()

# opens the memo; the caller closes it on exit (an inner open keeps the
# outer's values)
.ai_call_memo_open <- function() {
  .ai_call_memo$depth <- .ai_call_memo$depth + 1L
  invisible()
}

.ai_call_memo_close <- function() {
  .ai_call_memo$depth <- max(0L, .ai_call_memo$depth - 1L)
  if (!.ai_call_memo$depth) .ai_call_memo$values <- list()
  invisible()
}

# `make()`, or its value from the memo under `what` and `args` while one is open
.ai_call_memoized <- function(what, args, make) {
  if (!.ai_call_memo$depth) return(make())
  key <- paste0(what, ":", rlang::hash(args))
  hit <- .ai_call_memo$values[[key]]
  if (!is.null(hit)) return(hit$value)
  warned <- FALSE
  value <- withCallingHandlers(make(), warning = function(w) warned <<- TRUE)
  if (!warned) .ai_call_memo$values[[key]] <- list(value = value)
  value
}
