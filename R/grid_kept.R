# Rows a person typed that the SPEC has no place for, `p$kept` (a data.frame a
# sheet, the grid's columns): the lines of a header or footer switched off, and
# a row without its ID, line number or other key yet.  The state file holds
# them with the study; no program, no check and no file of the SPEC has them.
# A row the object holds is never here too.
#
# The `note` of a row the object does hold has no place either (but the report
# sheet's, the report's `note:`): it is kept as a note row -- the row's report,
# its key columns and the note, every other cell blank -- and drawn in its row.
#
# .kept_rows() reads, .kept_set() writes: nothing else touches p$kept.

.kept_bands <- c("header", "footer")

# what tells a sheet's rows of one report apart (the other sheets: one row)
.note_keys <- list(variables = "variable", cells = c("variable", "context", "row", "when"),
                   digits = c("variable", "statistic"), columns = "column",
                   cell_styles = c("cols", "header", "where"), col_header = c("line", "cols"),
                   header = "line", footer = "line", titles = "line", footnotes = "line",
                   tokens = "name")

# a row's report and key, and which of the rows with that key it is
.note_id <- function(sheet, d) {
  s <- do.call(paste, c(unname(lapply(d[c("output_id", .note_keys[[sheet]])],
                                      function(v) ifelse(is.na(v), "", v))), sep = "\r"))
  paste(s, stats::ave(seq_along(s), s, FUN = seq_along), sep = "\r")
}

# rows of a note row's shape: a note and a key, nothing else
.note_shaped <- function(sheet, d) {
  rest <- setdiff(names(d), c("output_id", "note", .note_keys[[sheet]]))
  !is.na(d$note) & rowSums(!is.na(d[rest])) == 0L
}

# which of the kept rows are notes of the rows `d` the objects hold (a note
# whose row is not there, and a row a person is typing, are rows of the grid)
.kept_is_note <- function(sheet, kept, d) {
  .note_shaped(sheet, kept) & .note_id(sheet, kept) %in% .note_id(sheet, d)
}

# `d` (rows of the objects) with the notes of the note rows `notes`
.note_fill <- function(sheet, d, notes) {
  if (!nrow(d) || !nrow(notes)) return(d)
  i <- match(.note_id(sheet, d), .note_id(sheet, notes))
  d$note[!is.na(i)] <- notes$note[i[!is.na(i)]]
  d
}

# the note rows of the rows `d`
.note_rows <- function(sheet, d) {
  d <- d[!is.na(d$note), , drop = FALSE]
  d[setdiff(names(d), c("output_id", "note", .note_keys[[sheet]]))] <- rep(list(rep(NA_character_, nrow(d))),
                                                                          ncol(d) - length(c("output_id", "note", .note_keys[[sheet]])))
  rownames(d) <- NULL
  d
}

# `id`: "" every report's, NA the rows of no report
.kept_of <- function(d, id) {
  if (identical(id, "")) rep(TRUE, nrow(d)) else d$output_id %in% id
}

.kept_rows <- function(p, sheet, id = "") {
  d <- .kept_now(p, sheet)
  d[.kept_of(d, id), , drop = FALSE]
}

# The sheet's kept rows without a line the object holds (a header or footer
# that is on again, by whatever way: the files read anew too)
.kept_now <- function(p, sheet) {
  d <- p$kept[[sheet]] %||% .empty_sheet(sheet)
  if (!sheet %in% .kept_bands || !nrow(d) || is.null(p$spec)) return(d)
  held <- !is.na(d$line) & d$output_id %in% names(p$spec$outputs) & !.note_shaped(sheet, d)
  for (i in which(held)) held[i] <- !.kept_band_off(p$spec, d$output_id[i], sheet)
  d[!held, , drop = FALSE]
}

# `rows` in the place of `id`'s (NULL or none: they leave)
.kept_set <- function(p, sheet, id, rows) {
  d <- .kept_now(p, sheet)
  rest <- d[!.kept_of(d, id), , drop = FALSE]
  new <- if (NROW(rows)) rbind(rest, rows[names(d)]) else rest
  rownames(new) <- NULL
  kept <- as.list(p$kept)
  kept[[sheet]] <- if (nrow(new)) new
  p$kept <- if (length(kept)) kept
  p
}

.kept_band_off <- function(sp, id, band) .pgs_unset(sp$outputs[[id]]$page[[band]])

# A report's header or footer switched off or on by a person (`old`, `page`:
# its own page before and after, flat): off, its lines are kept; on again,
# they go back.  list(p, page)
.kept_switch <- function(p, sp, id, old, page) {
  for (band in .kept_bands) {
    was <- .pgs_unset(old[[band]])
    off <- .pgs_unset(page[[band]])
    if (off && !was) {
      lines <- .grid_lines_frame(sp, id, band)
      attr(lines, "keys") <- NULL
      p <- .kept_set(p, band, id, .note_fill(band, lines, .kept_rows(p, band, id)))
    }
    if (was && !off) {
      lines <- .kept_rows(p, band, id)
      lines <- lines[!is.na(lines$line), , drop = FALSE]
      # (lines the object is given at the same time are the object's)
      if (nrow(lines) && is.null(page[[band]])) {
        page <- .grid_lines_put(page, band, character(), .empty_sheet(band), lines)
      }
      p <- .kept_set(p, band, id, .note_rows(band, lines))
    }
  }
  list(p = p, page = page)
}

# A report renamed (`copy`: copied; `to` NULL: taken away): its kept rows with it
.kept_follow <- function(p, from, to = NULL, copy = FALSE) {
  for (sheet in names(p$kept)) {
    d <- .kept_rows(p, sheet, from)
    if (!nrow(d)) next
    if (!copy) p <- .kept_set(p, sheet, from, NULL)
    if (!is.null(to)) {
      d$output_id <- to
      p <- .kept_set(p, sheet, to, d)
    }
  }
  p
}

# A planner read from the files (`p`) with the kept rows of the one it takes
# the place of (`old`): those of a report that is not there any more go, and
# the header's and footer's lines whose file has lines
.kept_carry <- function(p, old) {
  gone <- setdiff(output_ids(old), output_ids(p))
  for (sheet in names(old$kept)) {
    rows <- .kept_rows(old, sheet)
    p <- .kept_set(p, sheet, "", rows[!rows$output_id %in% gone, , drop = FALSE])
    p <- .kept_set(p, sheet, "", .kept_rows(p, sheet))
  }
  p
}

# The planner `p` with the kept rows `was` had for the reports `ids`: reading
# the files drops those of a header or footer they gave lines to, and of a
# report they no longer have -- a change left out brings them back
.kept_back <- function(p, was, ids) {
  for (sheet in names(was$kept)) {
    for (id in ids) p <- .kept_set(p, sheet, id, .kept_rows(was, sheet, id))
  }
  p
}

# Two saves' kept rows, by report and sheet: what this session did not change
# since `base` is `theirs`, what it did is its own.  A report's header or footer
# the merged SPEC has on holds its own lines: the kept ones leave (`sp`: the
# merged spec)
.kept_merge <- function(base, mine, theirs, sp) {
  out <- mine
  for (sheet in unique(c(names(base$kept), names(mine$kept), names(theirs$kept)))) {
    ids <- unique(c(.kept_rows(base, sheet)$output_id, .kept_rows(theirs, sheet)$output_id,
                    .kept_rows(mine, sheet)$output_id))
    for (id in ids) {
      same <- function(a, b) identical(unname(as.matrix(.kept_rows(a, sheet, id))),
                                       unname(as.matrix(.kept_rows(b, sheet, id))))
      if (same(mine, base)) out <- .kept_set(out, sheet, id, .kept_rows(theirs, sheet, id))
      if (sheet %in% .kept_bands && !is.na(id) && !.kept_band_off(sp, id, sheet)) {
        d <- .kept_rows(out, sheet, id)
        out <- .kept_set(out, sheet, id, d[is.na(d$line), , drop = FALSE])
      }
    }
  }
  out
}
