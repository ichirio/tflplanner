# The planner's rows (p$sheets, p$ard, p$lf, p$fig_designs, p$outputs,
# p$study, p$setup) given from the study's object (p$spec) alone, when asked
# (tflplanner#1513).  The conversion is .planner_from_spec(), kept by the
# report's object.
#
# What is kept and by what.  A report's rows: its object, its TOC entry, the
# whole of the study's object but the other TOC entries (defaults, code
# lists, tokens, data: more than one report uses, so never too little), and
# the study's copy of its series as files, sizes and times (templates, styles,
# methods: all the conversion reads from disk).  The study's own rows: the
# same without a report.  A study's columns that the reports open (conditions,
# ards, the optional sheet columns) are put together when the rows are asked
# for, never kept.

.rv_kept <- new.env(parent = emptyenv())
.rv_kept$reports <- list()   # by study folder and report, the last made last
.rv_kept$studies <- list()   # by study folder

# At least this many reports are kept, and every report of the study at hand
.rv_keep <- 200L

# The reports in the planner's order: the TOC's, then those it has not
.rv_ids <- function(p) {
  ids <- names(p$spec$outputs)
  toc <- names(.toc_entries(p))
  ids[order(match(ids, toc, nomatch = length(toc) + 1L))]
}

# What every kept row depends on beside the report
.rv_key <- function(p) {
  study <- p$spec$study
  study$toc$outputs <- NULL
  list(study = study, series = .series_copy_state(study$dir))
}
.rv_at <- function(p, id = "") paste(p$spec$study$dir %||% "", id, sep = "\r")

# The study's own rows: `sheets` and `ard` whole (of a sheet of reports, the
# rows of no report), `lf`, `study`, `setup`
.rv_study <- function(p) {
  key <- .rv_key(p)
  hit <- .rv_kept$studies[[.rv_at(p)]]
  if (!is.null(hit) && identical(hit$key, key)) return(hit$rows)
  st <- p$spec$study
  # (the defaults' page gives the report sheet's study row; their content and
  # the styles' give reports' rows only)
  if (!is.null(st$defaults)) st$defaults["content"] <- list(NULL)
  st$styles <- lapply(st$styles, function(l) { l["content"] <- list(NULL); l })
  v <- .planner_from_spec(st, list())
  rows <- v[c("sheets", "ard", "lf", "study", "setup")]
  .rv_kept$studies[[.rv_at(p)]] <- NULL
  .rv_kept$studies <- utils::tail(c(.rv_kept$studies, stats::setNames(list(list(key = key, rows = rows)),
                                                                          .rv_at(p))), 4L)
  rows
}

# A report's rows out of the view made of it alone (only sheets with some)
.rv_piece <- function(v, id) {
  part <- function(x) {
    x <- lapply(Filter(function(d) "output_id" %in% names(d), x), function(d) {
      d <- d[!is.na(d$output_id) & d$output_id == id, , drop = FALSE]
      rownames(d) <- NULL
      d
    })
    Filter(nrow, x)
  }
  sheets <- part(v$sheets)
  for (s in names(sheets)) sheets[[s]] <- .sheet_optional_drop(sheets[[s]], s)
  list(sheets = sheets, ard = part(v$ard), lf = part(v$lf), fig = .fig_list(v, id), outputs = v$outputs)
}

# The rows of the reports `ids`, by id: the kept ones, the others converted
# now, each alone -- the columns a report opens (conditions, ards) are its
# own then
.rv_reports <- function(p, ids) {
  ids <- ids[ids %in% names(p$spec$outputs)]
  if (!length(ids)) return(list())
  shared <- .rv_key(p)
  toc <- .toc_entries(p)
  keys <- lapply(stats::setNames(nm = ids), function(id) list(p$spec$outputs[[id]], toc[[id]], shared))
  at <- stats::setNames(.rv_at(p, ids), ids)
  kept <- lapply(stats::setNames(nm = ids), function(id) .rv_kept$reports[[at[[id]]]])
  old <- ids[!vapply(ids, function(id) identical(kept[[id]]$key, keys[[id]]), NA)]
  for (id in old) {
    outs <- p$spec$outputs[id]
    v <- .planner_from_spec(.spec_study_lean(p$spec$study, outs), outs)
    kept[[id]] <- list(key = keys[[id]], rows = .rv_piece(v, id))
  }
  if (length(old)) {
    .rv_kept$reports[at[old]] <- NULL
    .rv_kept$reports[at[old]] <- unname(kept[old])
    .rv_kept$reports <- utils::tail(.rv_kept$reports, max(.rv_keep, length(p$spec$outputs)))
  }
  lapply(kept, `[[`, "rows")
}

# Frames one under the other, by column: `empty` gives the first columns, a
# column a frame has not is blank there.  (rbind() of a frame a report a
# sheet is much slower.)
.rv_bind <- function(empty, frames) {
  frames <- c(list(empty), frames[!vapply(frames, is.null, NA)])
  cols <- unique(unlist(lapply(frames, names), use.names = FALSE))
  out <- lapply(stats::setNames(nm = cols), function(k) {
    unlist(lapply(frames, function(d) d[[k]] %||% rep(NA_character_, nrow(d))), use.names = FALSE)
  })
  structure(out, class = "data.frame", row.names = .set_row_names(sum(vapply(frames, nrow, 1L))))
}

# One sheet of `part` ("sheets", "ard", "lf") of the study and the reports
# `one` (.rv_reports()).  A sheet with no output_id is the study's.  The
# study's rows stand before the reports', on the report sheet after them.
.rv_sheet <- function(study, one, part, s) {
  base <- study[[part]][[s]]
  if (!"output_id" %in% names(base)) return(base)
  own <- lapply(one, function(x) x[[part]][[s]])
  if (identical(part, "sheets")) own <- .sheet_optional_even(c(list(base), Filter(Negate(is.null), own)), s)[-1L]
  none <- base[0L, , drop = FALSE]
  if (identical(part, "sheets") && identical(s, "report")) {
    .rv_bind(none, c(own, list(base)))
  } else .rv_bind(none, c(list(base), own))
}

# The view of the whole study, as the planner holds it
.rows_view <- function(p) {
  study <- .rv_study(p)
  one <- .rv_reports(p, .rv_ids(p))
  part <- function(k) lapply(stats::setNames(nm = names(study[[k]])), function(s) .rv_sheet(study, one, k, s))
  figs <- Filter(Negate(is.null), lapply(one, `[[`, "fig"))
  list(sheets = part("sheets"), ard = part("ard"), lf = part("lf"),
       fig_designs = if (length(figs)) figs,
       outputs = .rv_bind(.empty_outputs(), lapply(one, `[[`, "outputs")),
       study = study$study, setup = study$setup)
}

# A sheet for a reader.  `id` NULL: whole; NA: the study's own rows; a
# report's id: its rows, no other report converted.
.rv_of <- function(p, part, s, id) {
  study <- .rv_study(p)
  if (is.null(id)) return(.rv_sheet(study, .rv_reports(p, .rv_ids(p)), part, s))
  base <- study[[part]][[s]]
  if (!"output_id" %in% names(base)) return(base)
  if (is.na(id)) return(base[is.na(base$output_id), , drop = FALSE])
  .rv_reports(p, id)[[id]][[part]][[s]] %||%
    (if (identical(part, "sheets")) .sheet_optional_drop(base[0L, , drop = FALSE], s) else base[0L, , drop = FALSE])
}
.sheet_of <- function(p, sheet, id = NULL) .rv_of(p, "sheets", sheet, id)
.ard_of <- function(p, sheet, id = NULL) .rv_of(p, "ard", sheet, id)
.lf_of <- function(p, sheet, id = NULL) .rv_of(p, "lf", sheet, id)

# A report's figure list (p$fig_designs[[id]])
.fig_of <- function(p, id) .rv_reports(p, id)[[id]]$fig

# The report list (p$outputs)
.outputs_of <- function(p) {
  .rv_bind(.empty_outputs(), lapply(.rv_reports(p, .rv_ids(p)), `[[`, "outputs"))
}
