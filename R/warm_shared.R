# ============================================================================
#  What the opening of any study reads that is the same for every study: the
#  packages the analyses call, tflspec's definitions of the functions, the
#  shipped series' templates.  Read while the study list is on the screen
#  (.srv_add_report()), a piece at a time, the page answering between; a
#  study opened before the end reads what is left itself.  Once an R process.
# ============================================================================

# A piece of work behind the screen, its name and seconds printed for a check:
# options(tflplanner.behind_trace = TRUE)
.behind_timed <- function(name, expr) {
  if (!isTRUE(getOption("tflplanner.behind_trace"))) return(expr)
  t0 <- proc.time()[["elapsed"]]
  on.exit(message(sprintf("[behind] %5.2f s  %s", proc.time()[["elapsed"]] - t0, name)))
  expr
}

# ... one that stops gives `stopped`, and the trace prints why: an error in a
# later() callback would end the app
.behind_one <- function(name, expr, stopped = NULL) {
  # safe: made ahead only: the tab that shows it makes it itself when it is
  # opened, and says there what stops
  tryCatch(.behind_timed(name, expr), error = function(e) {
    if (isTRUE(getOption("tflplanner.behind_trace"))) message("[behind] stopped  ", name, ": ", conditionMessage(e))
    stopped
  })
}

# `one` done for the first of `left`, for as long as `secs` says (one at least);
# those still to do
.for_a_while <- function(left, one, secs = 0.1) {
  end <- proc.time()[["elapsed"]] + secs
  while (length(left)) {
    one(left[[1L]])
    left <- left[-1L]
    if (proc.time()[["elapsed"]] >= end) break
  }
  left
}

# The packages and what they import, each after what it imports: loaded in
# this order one package is one short piece
.pkgs_leaf_first <- function(pkgs) {
  out <- character()
  seen <- character()
  add <- function(p) {
    if (p %in% seen || p %in% loadedNamespaces() || !nzchar(system.file(package = p))) return()
    seen <<- c(seen, p)
    d <- utils::packageDescription(p, fields = c("Depends", "Imports"))
    d <- unlist(strsplit(as.character(unlist(d[!is.na(d)])), ","))
    for (q in setdiff(trimws(sub("[(].*$", "", d)), c("R", ""))) add(q)
    out <<- c(out, p)
  }
  for (p in pkgs) add(p)
  out
}

.warm_shared_env <- new.env(parent = emptyenv())

# The pieces still to read: functions, by name
.warm_shared_left <- function() {
  if (is.null(.warm_shared_env$left)) {
    # (ggsurvfit's functions are among tflspec's definitions; it loads Matrix,
    # the longest piece: 1.3 to 2 s that cannot be cut)
    pkgs <- c("dplyr", "tidyr", "cards", "ggplot2", "ggsurvfit", "broom", "cardx", "broom.helpers", "haven")
    load <- lapply(stats::setNames(nm = .pkgs_leaf_first(pkgs)), function(p) {
      force(p)
      function() requireNamespace(p, quietly = TRUE)
    })
    .warm_shared_env$left <- c(load, list(
      schema = function() tflspec::tfl_schema(),
      functions = function() tflspec::tfl_fn_defs(),
      templates = function() {
        # (their names, then each one's head and argument definitions: a
        # study's own copy shares most arguments with them)
        f <- .tpl_warm_files(NULL)
        .warm_shared_env$left <- c(.warm_shared_env$left, lapply(stats::setNames(nm = names(f)), function(n) {
          force(n)
          function() .tpl_warm_one(NULL, n, f[[n]])
        }))
      }))
  }
  .warm_shared_env$left
}

# The next piece read; TRUE when none is left.  One that stops is left to who
# needs it, who says so.  `study`: one is open: the packages and the functions
# only, it reads the templates of its own copy
.warm_shared_one <- function(study = FALSE) {
  left <- .warm_shared_left()
  if (!length(left) || (study && (names(left)[1L] == "templates" || grepl("/", names(left)[1L], fixed = TRUE)))) return(TRUE)
  .warm_shared_env$left <- left[-1L]
  .behind_one(names(left)[1L], left[[1L]]())
  !length(.warm_shared_env$left)
}
