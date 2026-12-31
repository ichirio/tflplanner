# The planner's rows (p$sheets, p$ard, p$lf, p$fig_designs, p$outputs,
# p$study, p$setup) given from the study's object (p$spec) alone, when asked
# (tflplanner#1513).  The conversion is tflspec's, as .planner_from_spec()
# has it, made group of sheets by group when first asked, and kept by the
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

# The groups of a report's rows (tfl_sheets_from_spec(groups = )).  "content",
# the table sheets, is slow (tflspec reads each table's items back)
.rv_groups <- c("content", "codelists", "report", "ard", "listing", "figures")

# The group of a sheet of `part` ("sheets", "ard", "lf")
.rv_group <- function(part, s) {
  if (part == "ard") return("ard")
  if (part == "lf") return("listing")
  if (s == "codelists") "codelists" else if (s %in% report_sheets()) "report" else "content"
}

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

# The sheets `names` of `from` as `read(d, s)` gives them, the rows of the
# report `id` alone: only the sheets with some.  (A sheet with no rows is not
# read at all: reading one costs what reading a full one does.)
.rv_part <- function(from, names, id, read) {
  x <- lapply(stats::setNames(nm = names), function(s) {
    if (!NROW(from[[s]])) return(NULL)
    d <- read(from[[s]], s)
    i <- which(d$output_id == id)
    if (length(i) == nrow(d)) return(d)
    if (!length(i)) return(NULL)
    d <- d[i, , drop = FALSE]
    rownames(d) <- NULL
    d
  })
  x[!vapply(x, is.null, NA)]
}

# A report's row of the report list and its report sheets' rows, as
# .planner_from_sheets() reads them (which makes an empty planner first, most
# of the time of a report)
.rv_report <- function(back, id, sheets) {
  d <- back$planner[back$planner$output_id %in% id, , drop = FALSE]
  for (cn in setdiff(names(.empty_outputs()), names(d))) d[[cn]] <- rep(NA_character_, nrow(d))
  d <- d[names(.empty_outputs())]
  rownames(d) <- NULL
  .renamed_outputs(list(sheets = sheets, outputs = d, setup = NA_character_))[c("sheets", "outputs")]
}

# The rows of one report (`outs`, its template's items filled in), by group:
# .planner_from_spec()'s, of the `groups` asked alone
.rv_convert <- function(study, outs, id, groups) {
  back <- withCallingHandlers(
    tflspec::tfl_sheets_from_spec(study, outs, groups = groups),
    warning = function(w) {
      if (grepl("not kept", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning")
    })
  sheets <- function(g) {
    names <- c(table_sheets(), report_sheets())
    x <- .rv_part(back$table, names[vapply(names, function(s) .rv_group("sheets", s) == g, NA)], id,
                  .normalize_sheet)
    for (s in names(x)) x[[s]] <- .sheet_optional_drop(x[[s]], s)
    x
  }
  lapply(stats::setNames(nm = groups), function(g) switch(g,
    content = , codelists = list(sheets = sheets(g)),
    report = .rv_report(back, id, sheets(g)),
    ard = list(ard = .rv_part(back$ard, names(.ard_sheets()), id, .normalize_ard_sheet)),
    listing = list(lf = .rv_part(back$listing, .lf_sheet_names, id, .normalize_lf_sheet)),
    figures = {
      # (a figure with nothing in its list has none)
      d <- back$figures[[id]]
      if (!is.null(d)) d <- .fig_norm(d)
      list(fig = if (length(Filter(length, d))) .fig_norm(unclass(d)))
    }))
}

# The `groups` of the reports `ids`, by id: the kept ones, the others
# converted now, each report alone -- the columns it opens (conditions, ards)
# are its own then.  A report's sheets of the groups are one list.
.rv_reports <- function(p, ids, groups = .rv_groups) {
  ids <- ids[ids %in% names(p$spec$outputs)]
  if (!length(ids)) return(list())
  shared <- .rv_key(p)
  toc <- .toc_entries(p)
  keys <- lapply(stats::setNames(nm = ids), function(id) list(p$spec$outputs[[id]], toc[[id]], shared))
  at <- stats::setNames(.rv_at(p, ids), ids)
  kept <- lapply(stats::setNames(nm = ids), function(id) {
    x <- .rv_kept$reports[[at[[id]]]]
    if (identical(x$key, keys[[id]])) x else list(key = keys[[id]])
  })
  old <- ids[!vapply(ids, function(id) all(groups %in% names(kept[[id]]$groups)), NA)]
  for (id in old) {
    study <- .spec_study_lean(p$spec$study, p$spec$outputs[id])
    if (is.null(kept[[id]]$full)) kept[[id]]$full <- .sheets_expand(study, p$spec$outputs[id])
    new <- setdiff(groups, names(kept[[id]]$groups))
    kept[[id]]$groups[new] <- .rv_convert(study, kept[[id]]$full, id, new)
  }
  if (length(old)) {
    .rv_kept$reports[at[old]] <- NULL
    .rv_kept$reports[at[old]] <- unname(kept[old])
    .rv_kept$reports <- utils::tail(.rv_kept$reports, max(.rv_keep, length(p$spec$outputs)))
  }
  lapply(kept, function(x) {
    g <- unname(x$groups[groups])
    part <- function(k) unlist(lapply(g, `[[`, k), recursive = FALSE)
    list(sheets = part("sheets"), ard = part("ard"), lf = part("lf"),
         fig = x$groups$figures$fig, outputs = x$groups$report$outputs)
  })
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

# The view of the whole study, as the planner holds it.  `groups`: the
# reports' rows of these groups alone
.rows_view <- function(p, groups = .rv_groups) {
  study <- .rv_study(p)
  one <- .rv_reports(p, .rv_ids(p), groups)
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
  group <- .rv_group(part, s)
  if (is.null(id)) return(.rv_sheet(study, .rv_reports(p, .rv_ids(p), group), part, s))
  base <- study[[part]][[s]]
  if (!"output_id" %in% names(base)) return(base)
  if (is.na(id)) return(base[is.na(base$output_id), , drop = FALSE])
  .rv_reports(p, id, group)[[id]][[part]][[s]] %||%
    (if (identical(part, "sheets")) .sheet_optional_drop(base[0L, , drop = FALSE], s) else base[0L, , drop = FALSE])
}
.sheet_of <- function(p, sheet, id = NULL) .rv_of(p, "sheets", sheet, id)
.ard_of <- function(p, sheet, id = NULL) .rv_of(p, "ard", sheet, id)
.lf_of <- function(p, sheet, id = NULL) .rv_of(p, "lf", sheet, id)

# A report's figure list (p$fig_designs[[id]])
.fig_of <- function(p, id) .rv_reports(p, id, "figures")[[id]]$fig

# The report list (p$outputs)
.outputs_of <- function(p) {
  .rv_bind(.empty_outputs(), lapply(.rv_reports(p, .rv_ids(p), "report"), `[[`, "outputs"))
}
