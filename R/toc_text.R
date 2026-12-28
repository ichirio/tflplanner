# The study's TOC (spec/toc.yml) written: what changed alone.  The planner's
# report list holds the reports with a SPEC and the keys the screen shows;
# the file can say more -- a report planned, with no SPEC file yet, a key
# written by hand, a comment.  Those stay as the file has them.

# The spec `sp` with the TOC `toc`: the object, and the file's text with the
# lines of what is another now (.yaml_lines_changed(); a merge that cannot be
# done writes the new lines whole, the save's comment backup says so)
# (`renamed`, c(<old id> = <new id>): that entry's lines are its own still)
.spec_put_toc <- function(sp, toc, renamed = NULL) {
  rel <- tflspec::.study_path("toc")
  sp$study$toc <- toc
  new <- .study_part_lines(sp$study, "toc")
  old <- sp$text[[rel]]
  for (from in names(renamed)) old <- .toc_text_renamed(old, from, renamed[[from]], new)
  x <- .yaml_lines_changed(new, old)
  attr(x, "unmerged") <- NULL
  sp$text[[rel]] <- x
  sp
}

# A TOC's lines with the entry `from` named `to`: its `id:` line is the
# writer's of `to` (in `new`), its other lines and the note on it its own
.toc_text_renamed <- function(lines, from, to, new) {
  at <- function(x, id) {
    i <- grep("^ *(- +)?id:", x)
    i[vapply(i, function(k) identical(as.character(.yaml_strict(sub("^ *(- +)?", "", x[k]))$id), id), NA)]
  }
  i <- at(lines, from)
  n <- at(new, to)
  if (length(i) != 1L || length(n) != 1L) return(lines)
  before <- sub("^( *(- +)?).*$", "\\1", lines[i])
  note <- regmatches(lines[i], regexpr("[[:space:]]+#.*$", lines[i]))
  lines[i] <- paste0(before, sub("^ *(- +)?", "", new[n]), note)
  lines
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

# an entry's lines with its `- ` as spaces, and back
.toc_undash <- function(x, indent) {
  i <- grep("^ *- ", x)[1L]
  x[i] <- paste0(strrep(" ", indent), substring(x[i], indent + 1L))
  x
}
.toc_dash <- function(x, indent) {
  i <- which(nzchar(trimws(x)) & !grepl("^[[:space:]]*#", x))[1L]
  x[i] <- paste0(strrep(" ", indent - 2L), "- ", substring(x[i], indent + 1L))
  x
}

# A changed key's lines (`new`) with the comment at the end of its old line
.toc_with_note <- function(new, old, was) {
  if (length(new) != 1L || length(old) != 1L || !grepl("[[:space:]]#", old)) return(new)
  bare <- sub("[[:space:]]+#.*$", "", old)
  v <- tryCatch(.yaml_strict(trimws(bare))[[1L]], error = function(e) NULL)
  if (identical(v, was)) paste0(new, substring(old, nchar(bare) + 1L)) else new
}

# One entry's old lines with its changed keys' lines (`chunks`, the
# writer's), the keys gone left out and the new ones at its end
.toc_item <- function(lines, was, chunks, now, indent) {
  mine <- .yaml_key_chunks(.toc_undash(lines, indent), indent)
  if (!setequal(names(mine), names(was)) || !all(names(now) %in% names(chunks))) .yaml_unmerged("an entry's keys are not one line each")
  # (the blank and comment lines after the last key: the entry's end)
  last <- mine[[length(mine)]]
  n <- max(which(nzchar(trimws(last)) & !grepl("^[[:space:]]*#", last)))
  end <- last[-seq_len(n)]
  mine[[length(mine)]] <- last[seq_len(n)]
  above <- function(x) x[seq_len(which(!grepl("^[[:space:]]*#", x))[1L] - 1L)]
  keep <- lapply(intersect(names(mine), names(now)), function(k) {
    if (identical(was[[k]], now[[k]])) return(mine[[k]])
    up <- above(mine[[k]])
    c(up, .toc_with_note(chunks[[k]], mine[[k]][setdiff(seq_along(mine[[k]]), seq_along(up))], was[[k]]))
  })
  more <- chunks[setdiff(names(now), names(mine))]
  .toc_dash(c(unlist(keep), unlist(more, use.names = FALSE), end), indent)
}
