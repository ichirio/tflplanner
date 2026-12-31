# A report's code lists in its SPEC object (tflplanner#1513, step 6): the
# facts live there alone -- `codelists:`, a variable's rows of {value, label,
# under} in their order, or the study's list by reference ({list, codes}) --
# and the codelists sheet of the view is made from the object (tflspec's
# sheets), read only.  The one writer of them is .spec_put_codelists().

# Rows of the codelists sheet (variable, value, label, order, under, list) as
# the object's `codelists:` has them: by variable in the order the variables
# first stand, a variable's values by `order` (blank last, then as they came)
# -- the order of the object is the position.  A variable whose rows all
# carry one `list` cell is a reference to the study's list ({list, codes}),
# its rows the study's, not the report's.
.codelists_to_object <- function(rows) {
  if (is.null(rows) || !nrow(rows)) return(list())
  rows <- rows[!is.na(rows$variable) & nzchar(trimws(rows$variable)), , drop = FALSE]
  cell <- if ("list" %in% names(rows)) trimws(as.character(rows$list)) else rep(NA_character_, nrow(rows))
  cell[!is.na(cell) & !nzchar(cell)] <- NA_character_
  out <- list()
  for (v in unique(rows$variable)) {
    k <- which(rows$variable == v)
    cells <- unique(cell[k])
    if (length(cells) == 1L && !is.na(cells)) {
      out[[v]] <- tflspec::.cl_ref_from_cell(cells, paste("variable", v))
      next
    }
    k <- k[!is.na(rows$value[k])]
    if (!length(k)) next
    # (an order that is no number -- text typed into the grid, a blank -- sorts last: no warning wanted)
    o <- suppressWarnings(as.numeric(if ("order" %in% names(rows)) rows$order[k] else NA))  # safe: a typed non-number is wanted as NA
    k <- k[order(is.na(o), o, seq_along(k))]
    out[[v]] <- lapply(k, function(i) {
      it <- list(value = as.character(rows$value[i]))
      lab <- if ("label" %in% names(rows)) rows$label[i] else NA
      un <- if ("under" %in% names(rows)) rows$under[i] else NA
      if (!is.na(lab) && nzchar(as.character(lab))) it$label <- as.character(lab)
      if (!is.na(un) && nzchar(as.character(un))) it$under <- as.character(un)
      c(it, .tflspec_fn(".cl_display_cells")(rows, i))
    })
  }
  out
}

# The lists `new` made from rows, with what those rows do not say kept from the
# object's lists `old`: a value's (and a reference's) other keys, matched by
# variable and value, and `label` / `under` when the rows have no such column
# (`said`: the columns they have).  A figure's `colour`, `fill`, `shape` and
# `linetype` are always the rows' to say: the column is there when a value has
# one (.sheet_optional()).  A value or a list taken away goes with its keys.
.codelists_keep_keys <- function(new, old, said) {
  written <- c("value", intersect(c("label", "under"), said), .sheet_optional("codelists"))
  keep <- function(x, was) c(x, was[setdiff(names(was), c(written, names(x)))])
  for (v in names(new)) {
    x <- new[[v]]
    was <- old[[v]]
    if (tflspec::.cl_is_ref(x)) {
      if (tflspec::.cl_is_ref(was) && identical(was$list, x$list)) {
        new[[v]] <- c(x, was[setdiff(names(was), c("list", "codes", names(x)))])
      }
      next
    }
    values <- vapply(was, function(i) if (is.list(i)) as.character(i$value %||% NA) else NA_character_, "")
    new[[v]] <- lapply(x, function(it) {
      k <- match(it$value, values)
      if (is.na(k)) it else keep(it, was[[k]])
    })
  }
  new
}

# The report `id`'s code lists written into its object: `rows` are all of
# them, as the sheet has them (the lists the report had and `rows` does not
# have are gone; a key the rows do not say stays, .codelists_keep_keys()).  A
# row with no variable or value yet is none of the SPEC: a screen keeps it
# (.cl_open_rows()).
.spec_put_codelists <- function(p, id, rows) {
  .stop_part(id)
  p <- .spec_ensure(p)
  o <- .spec_output(p, id)
  if (is.null(o)) stop("The spec has no report ", id, ".", call. = FALSE)
  # (a cell cleared in a grid comes as "": no variable, no value)
  for (k in c("variable", "value")) rows[[k]][which(!nzchar(trimws(rows[[k]])))] <- NA
  cl <- .codelists_keep_keys(.codelists_to_object(rows), o$codelists, names(rows))
  o$codelists <- if (length(cl)) cl else NULL
  .spec_set_output(p, id, o, changes_only = TRUE)
}

# The rows of a report's code lists typed on the screen that have no variable
# or no value yet are the session's (`rv$cl_open`), never the SPEC's: a grid
# shows them after the report's own (.cl_grid_rows()) until they are whole.
.cl_grid_rows <- function(rv, id) {
  d <- sheet_rows(rv$p, "codelists", id)
  d$note <- NULL
  if (!identical(rv$cl_open$of, c(rv$study$path, id))) return(d)
  # (last until it is whole: the place it had is the next row's now)
  .sheet_rbind("codelists", d, transform(rv$cl_open$rows, order = NA_character_))
}
# All the rows `rows` of the grids taken in: the whole ones given back, the others kept
.cl_take_rows <- function(rv, id, rows) {
  for (k in c("variable", "value")) rows[[k]][which(!nzchar(trimws(rows[[k]])))] <- NA
  open <- is.na(rows$variable) | is.na(rows$value)
  rv$cl_open <- if (any(open)) list(of = c(rv$study$path, id), rows = cbind(output_id = id, rows[open, , drop = FALSE]))
  rows[!open, , drop = FALSE]
}
