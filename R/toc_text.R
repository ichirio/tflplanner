# The study's TOC (spec/toc.yml) written: what changed alone.  The planner's
# report list holds the reports with a SPEC and the keys the screen shows;
# the file can say more -- a report planned, with no SPEC file yet, a key
# written by hand, a comment.  Those stay as the file has them.

# The spec `sp` with the TOC `toc`: the object, and the file's text with the
# lines of what is another now (.toc_text_kept())
# (`renamed`, c(<old id> = <new id>): that entry's lines are its own still)
.spec_put_toc <- function(sp, toc, renamed = NULL) {
  rel <- tflspec::.study_path("toc")
  sp$study$toc <- toc
  new <- .study_part_lines(sp$study, "toc")
  for (from in names(renamed)) sp$text[[rel]] <- .toc_text_renamed(sp$text[[rel]], from, renamed[[from]], new)
  sp$text[[rel]] <- .toc_text_kept(new, sp$text[[rel]])
  sp
}

# A TOC's lines with the entry `from` named `to`: its `id:` line is the
# writer's of `to` (in `new`), its other lines are its own
.toc_text_renamed <- function(lines, from, to, new) {
  old <- .toc_parts(lines)
  new <- .toc_parts(new)
  if (is.null(old) || is.null(new)) return(lines)
  k <- match(from, .toc_ids(.toc_parse(lines)$outputs))
  n <- match(to, .toc_ids(.toc_parse(c("outputs:", unlist(new$items)))$outputs))
  if (is.na(k) || is.na(n)) return(lines)
  id_at <- function(x, indent) which(startsWith(x, paste0(strrep(" ", indent), "id:")))[1L]
  mine <- .toc_undash(old$items[[k]], old$indent)
  its <- .toc_undash(new$items[[n]], new$indent)
  i <- id_at(mine, old$indent)
  if (is.na(i)) return(lines)
  line <- paste0(strrep(" ", old$indent), trimws(its[id_at(its, new$indent)]))
  mine[i] <- .toc_with_note(line, mine[i], from)
  old$items[[k]] <- .toc_dash(mine, old$indent)
  c(old$head, unlist(old$items), old$tail)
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

# The text `new` (the writer's) with every line of `old` whose value is the
# same: an entry not changed is its old lines, a changed one its old lines
# but for the changed keys, and the comments stay.  `new` as it is where the
# old text has another build than a list of entries, each with its keys on
# lines of their own.
.toc_text_kept <- function(new, old) {
  # (a file that says no version is not written anew for it)
  if (length(old) && !any(startsWith(old, "spec_version:"))) new <- new[!startsWith(new, "spec_version:")]
  if (!length(old) || identical(new, old)) return(new)
  out <- tryCatch(.toc_text_parts_kept(new, old), error = function(e) NULL)
  if (is.null(out) || !.toc_same(.toc_parse(out), .toc_parse(new))) new else out
}
.toc_parse <- function(lines) {
  yaml::yaml.load(paste(lines, collapse = "\n"), handlers = list(r = function(x) x))
}
.toc_same <- function(a, b) {
  by_key <- function(x) if (is.list(x) && !is.null(names(x))) x[order(names(x))] else x
  norm <- function(x) {
    x <- by_key(x)
    x$outputs <- lapply(x$outputs, by_key)
    x
  }
  identical(norm(a), norm(b))
}

# A TOC's text in parts: `head` (to the line `outputs:`), `items` (an entry's
# lines each, the comment lines just above it with it), `tail`, `indent` (its
# keys' spaces); NULL when it is not built so
.toc_parts <- function(lines) {
  at <- grep("^outputs:[[:space:]]*(#.*)?$", lines)
  if (length(at) != 1L) return(NULL)
  n <- length(lines)
  end <- which(seq_len(n) > at & grepl("^[^[:space:]#-]", lines))[1L]
  end <- if (is.na(end)) n else end - 1L
  dash <- which(seq_len(n) > at & seq_len(n) <= end & grepl("^ *- ", lines))
  if (!length(dash)) return(NULL)
  ind <- nchar(sub("^( *)- .*$", "\\1", lines[dash[1L]]))
  dash <- dash[startsWith(lines[dash], paste0(strrep(" ", ind), "- "))]
  from <- vapply(dash, function(i) {
    while (i - 1L > at && grepl("^[[:space:]]*#", lines[i - 1L])) i <- i - 1L
    as.integer(i)
  }, 0L)
  to <- c(from[-1L] - 1L, end)
  list(head = lines[seq_len(from[1L] - 1L)],
       items = Map(function(a, b) lines[a:b], from, to),
       tail = if (end < n) lines[(end + 1L):n], indent = ind + 2L)
}

.toc_text_parts_kept <- function(new, old) {
  po <- .toc_parts(old)
  pn <- .toc_parts(new)
  if (is.null(po) || is.null(pn)) return(NULL)
  vo <- .toc_parse(old)
  vn <- .toc_parse(new)
  if (!.toc_same(vo[setdiff(names(vo), "outputs")], vn[setdiff(names(vn), "outputs")])) return(NULL)
  io <- .toc_ids(vo$outputs)
  if (length(io) != length(po$items) || length(vn$outputs) != length(pn$items)) return(NULL)
  shift <- function(x) {
    ifelse(nzchar(x), paste0(strrep(" ", po$indent), substring(x, pn$indent + 1L)), x)
  }
  items <- lapply(seq_along(pn$items), function(n) {
    e <- vn$outputs[[n]]
    k <- match(as.character(e$id), io)
    if (is.na(k)) return(.toc_dash(shift(.toc_undash(pn$items[[n]], pn$indent)), po$indent))
    if (identical(vo$outputs[[k]], e)) return(po$items[[k]])
    .toc_item(po$items[[k]], vo$outputs[[k]], lapply(
      .yaml_key_chunks(.toc_undash(pn$items[[n]], pn$indent), pn$indent), shift), e, po$indent)
  })
  c(po$head, unlist(items), po$tail)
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
  v <- tryCatch(.toc_parse(trimws(bare))[[1L]], error = function(e) NULL)
  if (identical(v, was)) paste0(new, substring(old, nchar(bare) + 1L)) else new
}

# One entry's old lines with its changed keys' lines (`chunks`, the
# writer's), the keys gone left out and the new ones at its end
.toc_item <- function(lines, was, chunks, now, indent) {
  mine <- .yaml_key_chunks(.toc_undash(lines, indent), indent)
  if (!setequal(names(mine), names(was)) || !all(names(now) %in% names(chunks))) stop("not one key a line")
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
