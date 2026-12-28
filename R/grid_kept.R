# Rows a person typed that the SPEC has no place for, `p$kept` (a data.frame a
# sheet, the grid's columns): the lines of a header or footer switched off, and
# a row without its ID, line number or other key yet.  The state file holds
# them with the study; no program, no check and no file of the SPEC has them.
# A row the object holds is never here too.
#
# .kept_rows() reads, .kept_set() writes: nothing else touches p$kept.

.kept_bands <- c("header", "footer")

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
  held <- !is.na(d$line) & d$output_id %in% names(p$spec$outputs)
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
      p <- .kept_set(p, band, id, lines)
    }
    if (was && !off) {
      lines <- .kept_rows(p, band, id)
      lines <- lines[!is.na(lines$line), , drop = FALSE]
      # (lines the object is given at the same time are the object's)
      if (nrow(lines) && is.null(page[[band]])) {
        page <- .grid_lines_put(page, band, character(), .empty_sheet(band), lines)
      }
      p <- .kept_set(p, band, id, NULL)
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
  gone <- setdiff(old$outputs$output_id, p$outputs$output_id)
  for (sheet in names(old$kept)) {
    rows <- .kept_rows(old, sheet)
    p <- .kept_set(p, sheet, "", rows[!rows$output_id %in% gone, , drop = FALSE])
    p <- .kept_set(p, sheet, "", .kept_rows(p, sheet))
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
