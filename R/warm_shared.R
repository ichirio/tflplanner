# ============================================================================
#  What the opening of any study reads that is the same for every study: the
#  packages the analyses call, tflspec's definitions of the functions, the
#  shipped series' templates.  Read while the study list is on the screen
#  (.srv_add_report()), a piece at a time, the page answering between; a
#  study opened before the end reads what is left itself.  Once an R process.
# ============================================================================

.warm_shared_env <- new.env(parent = emptyenv())

# The pieces still to read: functions, by name
.warm_shared_left <- function() {
  if (is.null(.warm_shared_env$left)) {
    # (those that take longest to load, each before what loads it)
    pkgs <- c("vctrs", "dplyr", "tidyr", "cards", "S7", "ggplot2", "survival", "ggsurvfit", "broom", "cardx",
              "broom.helpers", "haven")
    load <- lapply(stats::setNames(nm = pkgs), function(p) {
      force(p)
      function() requireNamespace(p, quietly = TRUE)
    })
    .warm_shared_env$left <- c(load, list(
      schema = function() tflspec::tfl_schema(),
      functions = function() tflspec::tfl_fn_defs(),
      templates = function() {
        # (their names, then each one's argument definitions: a study's own
        # copy shares most arguments with them)
        nm <- .tpl_series_templates()$name
        .warm_shared_env$left <- c(.warm_shared_env$left, lapply(stats::setNames(nm = nm), function(n) {
          force(n)
          function() .arg_defs(template = n)
        }))
      }))
  }
  .warm_shared_env$left
}

# The next piece read; TRUE when none is left.  One that stops is left to who
# needs it, who says so
.warm_shared_one <- function() {
  left <- .warm_shared_left()
  if (!length(left)) return(TRUE)
  .warm_shared_env$left <- left[-1L]
  # safe: read ahead only: who needs it reads it again and says what stops
  tryCatch(left[[1L]](), error = function(e) NULL)
  !length(.warm_shared_env$left)
}
