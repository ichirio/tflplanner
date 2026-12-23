# ============================================================================
#  What tflspec's check would stop on, in the study review (4-2-1-2)
# ----------------------------------------------------------------------------
#  tfl_check_spec() stops a report's code on a SPEC it cannot read: an
#  argument no function has, a column the data does not have.  The review
#  lists these errors with its own.  They take 0.3-0.8 s a report, so the
#  review's worker (R/review_bg.R) makes them after its review, a report at
#  a time -- the one shown first -- and gives the rows as they come; each
#  report's rows are kept with their key (tflspec::tfl_check_key()) and made
#  again only when the report, or what it reads of the study, has changed.
#
#    .check_bg_run()     the reports checked (in the worker)
#    .check_bg_put()     the rows so far, given to the app
#    .check_bg_take()    ... and taken by it: NULL while none are new
# ============================================================================

# The reports of the study sent, checked.  `kept`: the rows made so far
# (an environment, from one study sent to the next); `made`: when the data
# the review read were read, NA for a review without them -- the errors that
# need the data come with the review that has them (4-2-1-2-2).  Ends when
# `stop_now()`: a newer study is there, and goes on from what is kept.
.check_bg_run <- function(job, kept, made = NA, give, stop_now = function() FALSE,
                          every = 1) {
  .review_bg_in(job, {
    p <- job$study$planner
    sp <- tryCatch(.spec_now(p, job$study$meta), error = function(e) NULL)
    if (is.null(sp)) return(invisible(FALSE))
    if (!identical(kept$path, job$study$path)) {
      kept$path <- job$study$path
      kept$rows <- list()
      kept$key <- list()
    }
    data <- length(made) == 1L && !is.na(made)
    ids <- intersect(p$outputs$output_id, names(sp$outputs))
    outs <- sp$outputs[ids]
    keys <- tryCatch(tflspec::tfl_check_key(sp$study, output_id = ids, reports = outs),
                     error = function(e) NULL)
    # (no key: nothing kept is used)
    key <- lapply(stats::setNames(ids, ids), function(id) list(keys[[id]], made))
    if (is.null(keys)) kept$key <- list()
    # the study's own rows (its code lists, its data rows), under ".study"
    key$.study <- list(sp$study, made)
    kept$rows <- kept$rows[intersect(names(kept$rows), names(key))]
    kept$key <- kept$key[names(kept$rows)]
    todo <- names(key)[!vapply(names(key), function(id) identical(kept$key[[id]], key[[id]]), NA)]
    # the report shown, those checked before and changed since, the others
    # in the list's order
    todo <- unique(c(intersect(job$check$first, todo), intersect(todo, names(kept$rows)), todo))
    say <- function(left) {
      r <- .review_bind(unname(kept$rows))
      give(list(n = job$n, path = job$study$path, total = length(key), left = left,
                rows = .review_language(.review_off(r), job$lang)))
    }
    last <- Sys.time()
    # (the data read once: held from one report to the next, let go of at
    # the last)
    for (i in seq_along(todo)) {
      if (stop_now()) return(invisible(FALSE))
      id <- todo[i]
      own <- identical(id, ".study")
      r <- tryCatch(suppressMessages(suppressWarnings(
        tflspec::tfl_check_findings(sp$study, output_id = if (own) character() else id,
                                    data = data, study_wide = own, reports = outs,
                                    keep_data = data && i < length(todo)))),
        error = function(e) .rv_row("S01", output_id = if (own) NA_character_ else id,
                                    args = conditionMessage(e), level = "error", template = "%s"))
      # (what stops the code; the check's notes are the review's own rules')
      kept$rows[[id]] <- r[r$level %in% "error", , drop = FALSE]
      kept$key[[id]] <- key[[id]]
      if (difftime(Sys.time(), last, units = "secs") >= every) {
        say(length(todo) - i)
        last <- Sys.time()
      }
    }
    say(0L)
    invisible(TRUE)
  })
}

# (written whole, then put in place, as the review's)
.check_bg_put <- function(dir, x) {
  f <- file.path(dir, "check.rds")
  tmp <- file.path(dir, "check.tmp")
  saveRDS(x, tmp, compress = FALSE)
  if (!isTRUE(suppressWarnings(file.rename(tmp, f)))) {
    unlink(f)
    file.rename(tmp, f)
  }
  invisible(f)
}

# list(n, path, total, left, rows): the study's number, the reports to
# check, those still to come, the errors of those checked
.check_bg_take <- function(w) {
  f <- file.path(w$dir, "check.rds")
  if (!file.exists(f)) return(NULL)
  mine <- file.path(w$dir, "check-taken.rds")
  if (!isTRUE(suppressWarnings(file.rename(f, mine)))) return(NULL)
  on.exit(unlink(mine))
  tryCatch(readRDS(mine), error = function(e) NULL)
}
