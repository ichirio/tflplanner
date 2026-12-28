# The study's TOC (spec/toc.yml) written: what changed alone.  The planner's
# report list holds the reports with a SPEC and the keys the screen shows;
# the file can say more -- a report planned, with no SPEC file yet, a key
# written by hand, a comment.  Those stay as the file has them.

# The spec `sp` with the TOC `toc`: the object, and the file's text with the
# lines of what is another now (.yaml_lines_changed(); a merge that cannot be
# done writes the new lines whole, the save's comment backup says so)
.spec_put_toc <- function(sp, toc) {
  rel <- tflspec::.study_path("toc")
  sp$study$toc <- toc
  x <- .yaml_lines_changed(.study_part_lines(sp$study, "toc"), sp$text[[rel]])
  attr(x, "unmerged") <- NULL
  sp$text[[rel]] <- x
  sp
}

.toc_ids <- function(entries) {
  vapply(entries %||% list(), function(e) as.character(e$id %||% NA)[1L], "")
}

# `x` with the keys that differ from `was` to `now` as `now` has them
.keys_changed <- function(x, was, now, not = character()) {
  for (k in setdiff(union(names(was), names(now)), not)) {
    if (!identical(was[[k]], now[[k]])) x[[k]] <- now[[k]]
  }
  x
}

# The TOC `mine` with what changed from `was` to `now` (the list on the
# screen, before and after): a report's changed keys, its reports added and
# taken away, their order when that changed.  An entry only `mine` has stays
# after the one it follows.
.toc_take <- function(mine, was, now) {
  if (is.null(mine) || is.null(was) || is.null(now)) return(now)
  out <- .keys_changed(mine, was, now, "outputs")
  # (a study with no report yet: its TOC has no `outputs`)
  e <- lapply(list(mine = mine, was = was, now = now), function(x) x$outputs %||% list())
  id <- lapply(e, .toc_ids)
  if (anyNA(unlist(id)) || any(vapply(id, anyDuplicated, 0L) > 0L)) return(now)
  e <- Map(stats::setNames, e, id)
  gone <- setdiff(id$was, id$now)
  # (each of `more` after the one before it in `all`)
  after <- function(ids, more, all) {
    for (i in more) {
      before <- intersect(rev(all[seq_len(match(i, all) - 1L)]), ids)
      ids <- append(ids, i, if (length(before)) match(before[1L], ids) else 0L)
    }
    ids
  }
  both <- intersect(id$was, id$now)
  ids <- if (identical(both, intersect(id$now, id$was))) {
    kept <- setdiff(id$mine, gone)
    after(kept, setdiff(id$now, kept), id$now)
  } else {
    after(id$now, setdiff(id$mine, c(id$now, gone)), id$mine)
  }
  out$outputs <- unname(lapply(ids, function(i) {
    if (is.null(e$mine[[i]])) return(e$now[[i]])
    .keys_changed(e$mine[[i]], e$was[[i]], e$now[[i]])
  }))
  out
}
