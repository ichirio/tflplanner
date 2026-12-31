# A report's code list that is one of the study's lists (tflspec#977, A7):
# `SEX: {list: SEX}` in the report's file -- all the codes of the study's
# list SEX (spec/defaults.yml `codelists:`), in its order -- or `SEX: {list:
# SEX, codes: [M, F]}`, those codes in that order.  On the codelists sheet
# each of its rows has the reference in its `list` cell (`SEX`, `SEX: M |
# F`), and its rows are the study's codes and labels, which tflspec writes
# and does not read back.  Here those rows are derived: shown read only,
# never edited, and made again from the study's lists whenever these change
# (.spec_codelist_refs()), so the programs written from the rows (the ARD,
# the listings, the ARD's hash) never use a list the study no longer has.

# The variables of a report's rows that are references (a `list` cell)
.cl_ref_vars <- function(rows) {
  if (is.null(rows) || !nrow(rows) || !"list" %in% names(rows)) return(character())
  lc <- as.character(rows$list)
  unique(rows$variable[!is.na(lc) & nzchar(trimws(lc))])
}

# The planner with every reference's rows made again from the report's object
# and the study's lists (p$spec$study$codelists): the view's, and the base's
# (the view the spec was last in step with), so that a change of the study's
# lists alone is no edit of a report.  Those rows alone: the report's other
# rows may hold what was typed and the object cannot, and stay.  The one place
# that does it: on open and reload (.spec_attach()), and wherever the study's
# lists change in memory.
.spec_codelist_refs <- function(p) {
  if (is.null(p$spec) || is.null(sheet_rows(p, "codelists", ""))) return(p)
  for (id in names(p$spec$outputs)) {
    o <- p$spec$outputs[[id]]
    refs <- names(o$codelists)[vapply(o$codelists, tflspec::.cl_is_ref, NA)]
    if (!length(refs)) next
    outs <- stats::setNames(list(o), id)
    v <- .planner_from_spec(.spec_study_lean(p$spec$study, outs), outs)
    new <- sheet_rows(v, "codelists", id)
    p <- .put_ref_rows(p, id, new, refs)
    if (!is.null(p$spec$base)) p$spec$base <- .put_ref_rows(p$spec$base, id, new, refs)
  }
  p
}

# `x` with the report `id`'s rows of the variables `refs` taken from `new`,
# each where the variable's first row was (at the end when it had none)
.put_ref_rows <- function(x, id, new, refs) {
  old <- sheet_rows(x, "codelists", id)
  for (k in setdiff(names(old), names(new))) new[[k]] <- rep(NA_character_, nrow(new))
  parts <- lapply(union(old$variable, refs), function(v) {
    d <- if (v %in% refs) new else old
    d[d$variable %in% v, names(old), drop = FALSE]
  })
  rows <- do.call(rbind, c(list(old[0L, , drop = FALSE]), parts))
  rownames(rows) <- NULL
  rownames(old) <- NULL
  if (identical(rows, old)) x else set_sheet_rows(x, "codelists", id, rows)
}

# A grid's rows of a report's code lists (`d`) with what the grid cannot
# change put back as the report has it (`old`, the same report's rows the
# grid showed): a reference's rows (its variable's rows, all of them, where
# the grid had the first; at the end when the grid had none) and the `list`
# column of the other rows (blank: a report's own list is made one of the
# study's in its file).  attr "kept": the variables an edit of the grid
# did not change, for the message.
.cl_refs_keep <- function(d, old) {
  refs <- .cl_ref_vars(old)
  if (!"list" %in% names(d)) d$list <- rep(NA_character_, nrow(d))
  own <- !d$variable %in% refs
  typed <- own & !is.na(d$list) & nzchar(trimws(as.character(d$list)))
  kept <- unique(d$variable[typed])
  d$list[own] <- NA_character_
  cols <- intersect(names(d), names(old))
  same <- function(a, b) {
    a <- a[cols]
    b <- b[cols]
    a[] <- lapply(a, function(v) {
      v <- trimws(as.character(v))
      v[!is.na(v) & !nzchar(v)] <- NA_character_
      v
    })
    b[] <- lapply(b, function(v) {
      v <- trimws(as.character(v))
      v[!is.na(v) & !nzchar(v)] <- NA_character_
      v
    })
    rownames(a) <- NULL
    rownames(b) <- NULL
    identical(a, b)
  }
  ref_rows <- lapply(stats::setNames(refs, refs), function(v) {
    mine <- old[old$variable %in% v, , drop = FALSE]
    for (cn in setdiff(names(d), names(mine))) mine[[cn]] <- rep(NA_character_, nrow(mine))
    mine[names(d)]
  })
  for (v in refs) if (!same(d[d$variable %in% v, , drop = FALSE], ref_rows[[v]])) kept <- c(kept, v)
  # the grid's rows in its order, a study's list where the grid had its
  # first row (at the end when the grid had none)
  parts <- list()
  placed <- character()
  for (i in seq_len(nrow(d))) {
    v <- d$variable[i]
    if (own[i]) {
      parts[[length(parts) + 1L]] <- d[i, , drop = FALSE]
    } else if (!v %in% placed) {
      parts[[length(parts) + 1L]] <- ref_rows[[v]]
      placed <- c(placed, v)
    }
  }
  parts <- c(parts, ref_rows[setdiff(refs, placed)])
  out <- do.call(rbind, c(list(d[0L, , drop = FALSE]), unname(parts)))
  rownames(out) <- NULL
  attr(out, "kept") <- unique(kept)
  out
}

# What the grids say when an edit of a study's list was not taken in:
# which variables, and where to change them (the study's file, or the
# report's file -- `output_id`)
.cl_refs_kept_text <- function(vars, t, output_id) {
  sprintf(t("%s not changed: it is the study's list, read only here. Change it in spec/defaults.yml (codelists:) or in the report's file (spec/outputs/%s.yml)."),
          paste(vars, collapse = ", "), output_id)
}

# The name of the study's list a `list` cell refers to ("SEX: M | F": SEX)
.cl_ref_name <- function(cell) tflspec::.cl_ref_from_cell(cell)$list

# One line of a reference for the refs line over the grid: the variable
# <- the study's list (and the codes picked, when it takes some)
.cl_ref_line <- function(variable, cell, t) {
  ref <- tflspec::.cl_ref_from_cell(cell)
  if (length(ref$codes)) {
    sprintf(t("%s \u2190 study list %s (%s)"), variable, ref$list,
            paste(unlist(ref$codes), collapse = ", "))
  } else {
    sprintf(t("%s \u2190 study list %s"), variable, ref$list)
  }
}
