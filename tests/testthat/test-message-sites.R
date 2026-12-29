# The sentences of the checks and the helpers go to the AI by the rule of
# R/ai_facts_rule.R (.ai_values_said()).  Every message call of theirs that
# pastes something in is listed, in fixtures/message-sites.csv, by its package,
# its function and what it pastes (not by its words): a new one is looked at --
# what of the data it may hold -- before it is listed

# What an argument of a message pastes in: not its words
pasted_in <- function(e) {
  if (missing(e) || is.null(e) || is.character(e) || is.numeric(e) || is.logical(e)) return(character())
  if (is.call(e) && is.symbol(e[[1L]]) && as.character(e[[1L]]) %in% c("paste", "paste0", "sprintf", "c")) {
    a <- as.list(e)[-1L]
    a <- a[!(names(a) %||% rep("", length(a))) %in% c("collapse", "sep")]
    return(unlist(lapply(a, pasted_in)))
  }
  paste(trimws(deparse(e, width.cutoff = 500L)), collapse = " ")
}

# The calls in a function's body of one of `names`, each list(name, call)
calls_of <- function(x, names) {
  out <- list()
  walk <- function(e) {
    if (is.call(e)) {
      h <- e[[1L]]
      f <- if (is.symbol(h)) as.character(h) else if (is.call(h) && as.character(h[[1L]])[1L] %in% c("::", ":::")) as.character(h[[3L]]) else ""
      if (f %in% names) out[[length(out) + 1L]] <<- list(name = f, call = e)
    }
    if (is.call(e) || is.pairlist(e)) for (i in seq_along(e)) if (!identical(e[[i]], quote(expr = ))) walk(e[[i]])
  }
  walk(x)
  out
}

# The message sites of the checks' functions of tflspec and tflplanner (those
# that make a check's row, or are named as a check or a rule) and of every
# helper of the written programs
message_sites <- function() {
  helpers <- new.env(parent = asNamespace("tflspec"))
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), helpers)
  envs <- list(tflspec = asNamespace("tflspec"), tflplanner = asNamespace("tflplanner"), helpers = helpers)
  rows <- c(".check_rows", ".check_say", ".rv")
  out <- list()
  for (p in names(envs)) {
    for (n in ls(envs[[p]], all.names = TRUE)) {
      f <- get(n, envs[[p]])
      if (!is.function(f)) next
      if (p != "helpers" && !grepl("check|rules?_|_rules?$|^[.]nc_|review", n) && !length(calls_of(body(f), rows))) next
      for (x in calls_of(body(f), c("stop", "warning", "message", ".ard_stop", rows))) {
        a <- as.list(x$call)[-1L]
        named <- names(a) %||% rep("", length(a))
        a <- switch(x$name, .check_rows = a[named == "message"], .check_say = utils::head(a, 2L), .rv = a[named == "args"],
                    a[!named %in% c("call.", "domain", "immediate.")])
        v <- paste(unlist(lapply(a, pasted_in)), collapse = " ; ")
        if (nzchar(v)) out[[length(out) + 1L]] <- data.frame(package = p, fun = n, pasted = v)
      }
    }
  }
  unique(do.call(rbind, out))
}

test_that("every message of a check or a helper that pastes something in is listed", {
  skip_on_covr()
  listed <- utils::read.csv(test_path("fixtures", "message-sites.csv"), colClasses = "character", encoding = "UTF-8")
  found <- message_sites()
  expect_gt(nrow(found), 100L)
  key <- function(d) paste(d$package, d$fun, d$pasted, sep = " | ")
  expect_identical(setdiff(key(found), key(listed)), character())
})
