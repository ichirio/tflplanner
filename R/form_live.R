# A form whose fields are applied as they are edited.  It has no Save of
# its own: an edit goes into the study in memory at once (the top-right
# indicator then says "Unsaved changes") and only the top-right Save writes
# the files -- as the template fields do.  Under the form, "Undo" puts back
# what the form wrote since it was opened.
#
# .form_live() keeps one form's state:
# - open(p): the form drawn, with `p` the study as it was.  The values the
#   page sends back first are the drawing's, not an edit: ready() is FALSE
#   until `settle` seconds after the drawing was sent
#   (session$userData$form_settle overrides it; 0 in the tests: ready once
#   the drawing is flushed), or until a field says another value than the
#   one it said first (field()): that is an edit, whenever it comes.
# - wait(): the same form drawn again: its values coming back are not an
#   edit either (ready() FALSE again for `settle` seconds).
# - wrote(p, before): a write of the form's, `p` the study after it and
#   `before` as it was: what others wrote in between is not the form's.
# - field(id, value): what a field says now (NULL: nothing), told as it
#   comes.  has(id): the field is on the page, so that nothing is its value:
#   it was emptied.  A field that has said nothing yet is not drawn, or
#   cannot show the value it stands for: its value is kept.
# - came(): the drawing's values are all back (the form says what the study
#   has), though it is not ready() yet.  early(): TRUE for such a form, and it
#   is ready from now on: asked where the form is left, so that an edit made
#   just after it was opened is written and does not go with the form.
# - changed(): the form has written since it was opened.
# - rebase(p): the study saved, or its changes discarded: Undo goes back to
#   `p` from now on (what the form wrote before is no longer its to undo).
# - revert(now): `now` with what the form's writes changed put back
#   (.form_restore()).
.form_live <- function(session, settle = 1.5) {
  e <- new.env(parent = emptyenv())
  e$open <- function(p) {
    e$p0 <- p
    e$mine <- NULL
    e$steps <- list()
    e$wait()
  }
  e$wait <- function() {
    e$s <- session$userData$form_settle %||% settle
    e$t0 <- Inf
    e$edited <- e$back <- FALSE
    session$onFlushed(function() e$t0 <- as.numeric(Sys.time()), once = TRUE)
    invisible()
  }
  e$ready <- function() !is.null(e$t0) && (e$edited || as.numeric(Sys.time()) - e$t0 >= e$s)
  e$came <- function() e$back <- TRUE
  e$early <- function() {
    if (is.null(e$t0) || !isTRUE(e$back) || e$ready()) return(FALSE)
    e$edited <- TRUE
  }
  e$wrote <- function(p, before = e$mine %||% e$p0) {
    # (writes one after another are one step)
    n <- length(e$steps)
    if (n && identical(e$steps[[n]]$after, before)) e$steps[[n]]$after <- p else
      e$steps <- c(e$steps, list(list(before = before, after = p)))
    e$mine <- p
  }
  e$said <- new.env(parent = emptyenv())
  # (the observer of the fields runs once more when the form is ready: what
  # was set before that is taken in then)
  e$again <- function() if (!is.null(e$t0) && !e$ready()) shiny::invalidateLater(max(100, e$s * 1000))
  e$field <- function(id, value) {
    first <- e$said[[id]]
    if (!is.null(first)) {
      if (!identical(first[[1L]], value)) e$edited <- TRUE
    } else if (!is.null(value)) e$said[[id]] <- list(value)
  }
  e$has <- function(id) !is.null(e$said[[id]])
  e$changed <- function() !is.null(e$mine)
  e$rebase <- function(p) {
    if (!is.null(e$p0)) {
      e$p0 <- p
      e$mine <- NULL
      e$steps <- list()
    }
    invisible()
  }
  e$revert <- function(now) {
    for (x in rev(e$steps)) now <- .form_restore(now, x$before, x$after)
    now
  }
  e$close <- function() {
    e$p0 <- e$mine <- e$t0 <- NULL
    e$steps <- list()
  }
  e
}

# The study `now` with the parts the form changed (from `p0`, as it was
# opened, to `mine`, its last write) put back as they were in `p0`: a part
# is an element of the study (`ard`, `spec` ...) or one of its elements
# (`ard$analyses`), so what else changed meanwhile stays; of a sheet, only
# the rows the form changed (.form_rows_back()).
.form_restore <- function(now, p0, mine) {
  if (is.null(mine) || is.null(p0)) return(now)
  # (nothing changed since: the study as it was, so it is unsaved no more)
  if (identical(now, mine)) return(p0)
  is_list <- function(x) is.list(x) && !is.data.frame(x)
  was <- now
  # (the reports' SPEC objects: report by report, below)
  spec <- !is.null(p0$spec) && !is.null(mine$spec) && !is.null(now$spec) && !identical(p0$spec, mine$spec)
  for (a in setdiff(union(names(p0), names(mine)), if (spec) "spec")) {
    x0 <- p0[[a]]
    x1 <- mine[[a]]
    if (identical(x0, x1)) next
    if (is_list(x0) && is_list(x1)) {
      for (b in union(names(x0), names(x1))) {
        if (identical(x0[[b]], x1[[b]])) next
        now[[a]][[b]] <- if (!is.null(x0[[b]])) .form_rows_back(now[[a]][[b]], x0[[b]], x1[[b]])
      }
    } else if (is.null(x0)) {
      now[[a]] <- NULL
    } else {
      now[[a]] <- if (identical(a, "outputs")) .form_list_back(now[[a]], x0, x1) else
        .form_rows_back(now[[a]], x0, x1)
    }
  }
  if (spec) .form_spec_back(was, now, p0$spec$outputs, mine$spec$outputs) else now
}

# ... with the reports' SPEC objects: a report nobody changed since the form
# wrote it is again the object it was (`o0`, before the form; `o1`, as the
# form wrote it); in one changed elsewhere meanwhile, only the rows' changed
# keys go back.  `was`: the study before the Undo, `back`: with its rows back.
.form_spec_back <- function(was, back, o0, o1) {
  x <- was
  for (id in intersect(names(o0), names(o1))) {
    if (identical(o0[[id]], o1[[id]]) || !identical(was$spec$outputs[[id]], o1[[id]])) next
    if (.has_own_file(x, id)) x <- .spec_set_report(x, id, o0[[id]])
  }
  back$spec <- x$spec
  same <- unlist(lapply(.ard_item_sheets(), function(s) .ard_changed_reports(x$ard[[s]], back$ard[[s]])))
  if (length(same)) .ard_on_object(x, back) else .rest_of(x, was, back, .ard_item_sheets())
}

# The report list `now` with the cells the form changed (from `x0` to `x1`)
# put back as in `x0`: a report's line has things of every screen (its label,
# section, set, a code step ...), so the rest of the line, the other reports,
# those new or gone since and the order stay as they are now.
.form_list_back <- function(now, x0, x1) {
  if (!is.data.frame(now) || !is.data.frame(x0) || !is.data.frame(x1)) return(x0)
  for (id in intersect(intersect(x0$output_id, x1$output_id), now$output_id)) {
    i <- match(id, now$output_id)
    i0 <- match(id, x0$output_id)
    for (k in setdiff(intersect(names(x1), names(now)), "output_id")) {
      v0 <- if (k %in% names(x0)) x0[[k]][i0] else x1[[k]][NA_integer_]
      if (!identical(v0, x1[[k]][match(id, x1$output_id)])) now[[k]][i] <- v0
    }
  }
  # (a column the form was the first to write, with nothing in it now)
  for (k in setdiff(names(x1), names(x0))) if (all(is.na(now[[k]]))) now[[k]] <- NULL
  now
}

# A sheet `now` with the rows the form changed (from `x0` to `x1`) put back
# as in `x0`, the other rows as they are now.  The rows are found as the form
# wrote them, else by their report and ID; when one is found neither way, the
# rows of the reports the form changed go back, the other reports' stay; what
# is no sheet of reports is `x0` whole.
.form_rows_back <- function(now, x0, x1) {
  if (!is.data.frame(now) || !is.data.frame(x0) || !is.data.frame(x1)) return(x0)
  whole <- function() .form_reports_back(now, x0, x1)
  # (a column the form was the first to write)
  was0 <- x0
  for (k in setdiff(names(x1), names(x0))) x0[[k]] <- rep(x1[[k]][NA_integer_], nrow(x0))
  if (!identical(names(now), names(x1)) || !identical(names(x0), names(x1))) {
    x0 <- was0
    return(whole())
  }
  row_key <- function(d) {
    vapply(seq_len(nrow(d)), function(i) paste(deparse(unname(as.list(d[i, , drop = FALSE]))), collapse = ""), "")
  }
  k0 <- row_key(x0)
  k1 <- row_key(x1)
  if (anyDuplicated(k0) || anyDuplicated(k1)) return(whole())
  old <- which(!k0 %in% k1)
  new <- which(!k1 %in% k0)
  id <- intersect(c("output_id", "analysis_id", "data_id"), names(now))
  by_id <- function(d) do.call(paste, c(unname(as.list(d[id])), sep = "\r"))
  at <- match(k1[new], row_key(now))
  miss <- is.na(at)
  if (any(miss) && length(id)) at[miss] <- match(by_id(x1[new[miss], , drop = FALSE]), by_id(now))
  if (anyNA(at) || anyDuplicated(at)) return(whole())
  if (length(old) == length(new)) {
    now[at, ] <- x0[old, , drop = FALSE]
    return(now)
  }
  # (a row the form added goes; one it took away comes back where it was)
  keep <- now[setdiff(seq_len(nrow(now)), at), , drop = FALSE]
  if (length(old)) {
    after <- min(nrow(keep), min(old) - 1L)
    keep <- rbind(keep[seq_len(after), , drop = FALSE], x0[old, , drop = FALSE],
                  keep[seq_len(nrow(keep) - after) + after, , drop = FALSE])
  }
  rownames(keep) <- NULL
  keep
}

# ... report by report: the reports whose rows the form changed have those of
# `x0` again, where they stand now
.form_reports_back <- function(now, x0, x1) {
  if (!all(vapply(list(now, x0, x1), function(d) "output_id" %in% names(d), NA))) return(x0)
  ids <- .ard_changed_reports(x0, x1)
  cols <- union(names(x0), names(now))
  x0 <- .ard_with_cols(x0, cols)
  now <- .ard_with_cols(now, cols)
  for (id in ids) {
    mine <- which(now$output_id %in% id)
    n <- if (length(mine)) sum(!now$output_id[seq_len(mine[1L] - 1L)] %in% id) else nrow(now)
    keep <- now[!now$output_id %in% id, , drop = FALSE]
    now <- rbind(keep[seq_len(n), , drop = FALSE], x0[x0$output_id %in% id, , drop = FALSE],
                 keep[seq_len(nrow(keep) - n) + n, , drop = FALSE])
  }
  rownames(now) <- NULL
  now
}
