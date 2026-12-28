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
      ref <- .cl_ref_parse(cells)
      out[[v]] <- if (length(ref$codes)) list(list = ref$list, codes = as.list(ref$codes)) else list(list = ref$list)
      next
    }
    k <- k[!is.na(rows$value[k])]
    # (an order that is no number -- text typed into the grid, a blank -- sorts last: no warning wanted)
    o <- suppressWarnings(as.numeric(if ("order" %in% names(rows)) rows$order[k] else NA))
    k <- k[order(is.na(o), o, seq_along(k))]
    out[[v]] <- lapply(k, function(i) {
      it <- list(value = as.character(rows$value[i]))
      lab <- if ("label" %in% names(rows)) rows$label[i] else NA
      un <- if ("under" %in% names(rows)) rows$under[i] else NA
      if (!is.na(lab) && nzchar(as.character(lab))) it$label <- as.character(lab)
      if (!is.na(un) && nzchar(as.character(un))) it$under <- as.character(un)
      it
    })
  }
  out
}

# The report `id`'s code lists written into its object: `rows` are all of
# them, as the sheet has them (the lists the report had and `rows` does not
# have are gone).
.spec_put_codelists <- function(p, id, rows) {
  .stop_part(id)
  p <- .spec_ensure(p)
  o <- .spec_output(p, id)
  if (is.null(o)) stop("The spec has no report ", id, ".", call. = FALSE)
  cl <- .codelists_to_object(rows)
  o$codelists <- if (length(cl)) cl else NULL
  .spec_set_output(p, id, o)
}
