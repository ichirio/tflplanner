# The planner's rows (p$sheets, p$ard, p$lf, p$fig_designs, p$outputs, p$study).
# A planner holds none (tflplanner#1513): they are made from the
# study's object (p$spec) when asked, by tflspec's conversion, a report and a
# group of sheets at a time, and nobody writes them.
#
# What is kept and by what.  A report's rows: its object, its TOC entry, the
# whole of the study's object but the other TOC entries and the stamps of a save
# (defaults, tokens, data: more than one report uses, so never too little), the
# study's code lists its rows were made of (.lists_of_key()), and the study's copy of its series as the spec records it (p$spec$copy:
# .view_of_copy() renews it).  The study's own rows: the same without a report.
# What the readers got of the last few specs is kept whole, so that asking again
# costs nothing.  The reports' rows are kept for the next R session too (.rv_file()).

.rv_kept <- new.env(parent = emptyenv())
.rv_kept$reports <- list()   # by study folder and report, the last made last
.rv_kept$studies <- list()   # by study folder
.rv_kept$made <- list()      # by spec, the last asked first
.rv_kept$files <- list()     # the files looked at in this session, by name: TRUE

# At least this many reports are kept, and every report of the study at hand
.rv_keep <- 200L

# ---------------------------------------------------------------- the planner

.rv_parts <- c("sheets", "ard", "lf", "fig_designs", "outputs", "study")

# (a report's data and analyses while .ard_edit() works on them: its draft's)
.planner_part <- function(x, name) {
  if (!name %in% .rv_parts) return(.subset2(x, name))
  if (name == "ard" && !is.null(d <- attr(x, "ard_draft"))) return(d$ard)
  m <- .rv_made(.subset2(x, "spec"))
  if (name == "sheets") return(structure(list(m), class = "tflplanner_sheets"))
  .rv_once(m, name, switch(name,
    ard = , lf = lapply(stats::setNames(nm = names(.rv_study(m)[[name]])), function(s) .rv_sheet(m, name, s)),
    outputs = .rv_bind(.empty_outputs(), lapply(.rv_reports(m, m$ids, "report"), `[[`, "outputs")),
    fig_designs = Filter(Negate(is.null), lapply(.rv_reports(m, m$ids, "figures"), `[[`, "fig")),
    .rv_study(m)[[name]]))
}

.planner_no_rows <- function() {
  .stop_said(paste0("The planner's rows are made from the study's definition and cannot be written. ",
                    "Use the package's functions (set_ard_rows(), set_card_arg(), set_page_line() ...), which change the definition."))
}

#' @export
`$.tflplanner` <- function(x, name) .planner_part(x, name)
#' @export
`[[.tflplanner` <- function(x, i, ...) if (is.character(i)) .planner_part(x, i) else .subset2(x, i)
#' @export
`$<-.tflplanner` <- function(x, name, value) if (name %in% .rv_parts) .planner_no_rows() else NextMethod()
#' @export
`[[<-.tflplanner` <- function(x, i, value) if (i %in% .rv_parts) .planner_no_rows() else NextMethod()

# p$sheets: a list of the sheets, each made when it is first asked for
.rv_sheet_names <- function() c(table_sheets(), report_sheets())
#' @export
names.tflplanner_sheets <- function(x) .rv_sheet_names()
#' @export
length.tflplanner_sheets <- function(x) length(.rv_sheet_names())
#' @export
`$.tflplanner_sheets` <- function(x, name) if (name %in% .rv_sheet_names()) .rv_sheet(.subset2(x, 1L), "sheets", name)
#' @export
`[[.tflplanner_sheets` <- function(x, i, ...) {
  s <- if (is.character(i)) i else .rv_sheet_names()[[i]]
  if (s %in% .rv_sheet_names()) .rv_sheet(.subset2(x, 1L), "sheets", s)
}
#' @export
`[.tflplanner_sheets` <- function(x, i) {
  s <- stats::setNames(nm = .rv_sheet_names())[i]
  lapply(s, function(k) x[[k]])
}
#' @export
as.list.tflplanner_sheets <- function(x, ...) x[TRUE]
#' @export
`$<-.tflplanner_sheets` <- function(x, name, value) .planner_no_rows()
#' @export
`[[<-.tflplanner_sheets` <- function(x, i, ..., value) .planner_no_rows()
#' @export
`[<-.tflplanner_sheets` <- function(x, i, ..., value) .planner_no_rows()

# ------------------------------------------------------------------ the maker

# The groups of a report's rows (tfl_sheets_from_spec(groups = )).  "content",
# the table sheets, is slow (tflspec reads each table's items back)
.rv_groups <- c("content", "codelists", "report", "ard", "listing", "figures")

# The group of a sheet of `part` ("sheets", "ard", "lf")
.rv_group <- function(part, s) {
  if (part == "ard") return("ard")
  if (part == "lf") return("listing")
  if (s == "codelists") "codelists" else if (s %in% report_sheets()) "report" else "content"
}

# What was made of a spec: an environment with the spec, its reports in the
# TOC's order (then those it has not), what every row depends on beside the
# report, and what readers asked for so far
.rv_made <- function(spec) {
  for (k in seq_along(.rv_kept$made)) {
    m <- .rv_kept$made[[k]]
    if (identical(m$spec, spec)) {
      if (k > 1L) .rv_kept$made <- c(list(m), .rv_kept$made[-k])
      return(m)
    }
  }
  m <- new.env(parent = emptyenv())
  m$spec <- spec
  m$rows <- list()
  m$toc <- .toc_entries(list(spec = spec))
  m$ids <- as.character(intersect(names(m$toc), names(spec$outputs)))
  study <- spec$study
  study$toc$outputs <- NULL
  study$study[c("created", "updated", "tflplanner", "packages")] <- NULL
  # (its code lists apart: a report's rows are held to those they were made of)
  m$lists <- study$codelists
  study["codelists"] <- NULL
  m$key <- list(study = study, copy = spec$copy)
  .rv_kept$made <- utils::head(c(list(m), .rv_kept$made), 4L)
  m
}
.rv_once <- function(m, k, value) {
  if (is.null(m$rows[[k]])) m$rows[[k]] <- value
  m$rows[[k]]
}
.rv_at <- function(m, id = "") paste(m$spec$study$dir %||% "", id, sep = "\r")

# The study's own rows: `sheets` and `ard` whole (of a sheet of reports, the
# rows of no report), `lf`, `study`, `setup`
.rv_study <- function(m) {
  if (!is.null(m$study)) return(m$study)
  hit <- .rv_kept$studies[[.rv_at(m)]]
  key <- list(m$key, m$lists)
  if (!identical(hit$key, key)) {
    hit <- .rv_tried(.rv_study_back(m$spec$study))
    # (its page alone cannot be made, no copy of its series there: the rest)
    if (is.null(hit$rows)) hit$rows <- .rv_tried(.rv_study_back(m$spec$study, setdiff(.rv_groups, "report")))$rows
    hit <- list(key = key, rows = .rv_study_rows(m$spec$study, hit$rows), said = hit$said)
    .rv_kept$studies[[.rv_at(m)]] <- NULL
    .rv_kept$studies <- utils::tail(c(.rv_kept$studies, stats::setNames(list(hit), .rv_at(m))), 4L)
  }
  m$said <- hit$said
  m$study <- hit$rows
}
.rv_study_back <- function(st, groups = .rv_groups) {
  # (the defaults' page gives the report sheet's study row; their content and
  # the styles' give reports' rows only)
  if (!is.null(st$defaults)) st$defaults["content"] <- list(NULL)
  st$styles <- lapply(st$styles, function(l) { l["content"] <- list(NULL); l })
  tflspec::tfl_sheets_from_spec(st, list(), groups = c(groups, "study"))
}
.rv_study_rows <- function(st, back) {
  # the study's keys: where its files go is the layout's unless study.yml says
  # it; its settings no sheet holds (the treatment variable, the missing SD)
  # as they are there
  keys <- c(unlist(.study_keys, use.names = FALSE), .study_own_settings)
  study <- stats::setNames(rep(NA_character_, length(keys)), keys)
  study[.study_keys$report] <- .study_folders()
  said <- back$table$study
  said <- said[said$key %in% keys & !is.na(said$value), , drop = FALSE]
  study[said$key] <- said$value
  for (k in .study_own_settings) {
    v <- st$study$settings[[k]]
    if (length(v) == 1L && !is.na(v) && (k %in% .study_settings_blank_ok || nzchar(as.character(v)))) study[[k]] <- as.character(v)
  }
  frames <- function(names, from, read) lapply(stats::setNames(nm = names), function(s) read(from[[s]], s))
  lf <- .empty_lf()
  given <- intersect(.lf_sheet_names, names(back$listing))
  lf[given] <- frames(given, back$listing, .normalize_lf_sheet)
  # (most have none: not read, as in .rv_split())
  list(sheets = frames(.rv_sheet_names(), back$table, function(d, s) .normalize_sheet(if (NROW(d)) d, s)),
       ard = frames(names(.ard_sheets()), back$ard, function(d, s) .normalize_ard_sheet(d %||% data.frame(), s)),
       lf = lf, study = study)
}

# What tflspec's conversion `expr` gives, and what it said: its warnings and its
# error.  Asking for rows never stops: a definition they cannot be made of has
# none, and what makes it so is said where it is read or written, .rv_check().
# (What the sheets cannot hold, "... is not kept", is no loss: a save writes the
# spec's own text)
.rv_tried <- function(expr) {
  said <- list()
  rows <- withCallingHandlers(
    # safe: said by .rv_check()
    tryCatch(expr, error = function(e) {
      said <<- c(said, list(e))
      NULL
    }),
    warning = function(w) {
      if (!grepl("not kept", conditionMessage(w), fixed = TRUE)) said <<- c(said, list(w))
      invokeRestart("muffleWarning")
    })
  list(rows = rows, said = said)
}

# Stops, or warns, with what tflspec says of the definition of the study's data
# and of the analyses (and figures) of the reports `ids`: a contradiction found
# as a file is read or an edit is made; `files`: with what it says of the
# definitions of their templates too, as files are read (a study's copy of an older
# version: the page offers to renew it).  The table sheets, slow, are not asked for
.rv_check <- function(p, ids = names(p$spec$outputs), files = FALSE) {
  dir <- p$spec$study$dir
  if (files) {
    def <- .tflspec_fn(".tpl_def")
    for (o in p$spec$outputs[ids]) if (.names_template(o, dir)) def(if (is.list(o$template)) o$template$name else o$template, dir)
  }
  m <- .rv_made(p$spec)
  .rv_study(m)
  fig <- ids[vapply(p$spec$outputs[ids], function(o) identical(o$kind, "figure"), NA)]
  .rv_reports(m, ids, "ard")
  .rv_reports(m, fig, "figures")
  said <- m$said
  for (k in .rv_at(m, ids)) said <- c(said, .rv_kept$reports[[k]]$said$ard, .rv_kept$reports[[k]]$said$figures)
  # (as they were said: the warnings, then the error)
  for (x in said[order(vapply(said, inherits, NA, "error"))]) rlang::cnd_signal(x)
  invisible(p)
}

# The sheets `names` of `from` as `read(d, s)` gives them, cut to the rows of
# each of the reports `ids`: by id, only the sheets with some.  (A sheet with no
# rows is not read at all: reading one costs what reading a full one does.)
.rv_split <- function(from, names, ids, read) {
  out <- lapply(stats::setNames(nm = ids), function(id) list())
  for (s in names) if (NROW(from[[s]])) {
    d <- read(from[[s]], s)
    at <- split(seq_len(nrow(d)), factor(d$output_id %||% rep(NA, nrow(d)), ids))
    for (id in ids[lengths(at) > 0L]) out[[id]][[s]] <- .rows_at(d, at[[id]])
  }
  out
}

# Each report's row of the report list and its report sheets' rows (`sheets`, by id)
.rv_report <- function(back, sheets) {
  all <- back$planner
  for (cn in setdiff(names(.empty_outputs()), names(all))) all[[cn]] <- rep(NA_character_, nrow(all))
  all <- all[names(.empty_outputs())]
  all$process_code <- .renamed_calls(all$process_code)
  Map(function(id, x) {
    for (cn in intersect(c("data_code", "content_code"), names(x$report))) {
      x$report[[cn]] <- .renamed_calls(x$report[[cn]])
    }
    list(sheets = x, outputs = .rows_at(all, which(all$output_id %in% id)))
  }, names(sheets), sheets)
}

# The rows of the `groups` of the reports `outs` (their templates' items filled
# in), by id and group
.rv_convert <- function(study, outs, groups) {
  back <- tflspec::tfl_sheets_from_spec(study, outs, groups = groups)
  ids <- names(outs)
  sheets <- function(g) {
    all <- .rv_sheet_names()
    lapply(.rv_split(back$table, all[vapply(all, function(s) .rv_group("sheets", s) == g, NA)], ids, .normalize_sheet),
           function(x) { for (s in names(x)) x[[s]] <- .sheet_optional_drop(x[[s]], s); x })
  }
  as <- function(k, x) lapply(x, function(v) stats::setNames(list(v), k))
  by <- lapply(stats::setNames(nm = groups), function(g) switch(g,
    content = , codelists = as("sheets", sheets(g)),
    report = .rv_report(back, sheets(g)),
    ard = as("ard", .rv_split(back$ard, names(.ard_sheets()), ids, .normalize_ard_sheet)),
    listing = as("lf", .rv_split(back$listing, .lf_sheet_names, ids, .normalize_lf_sheet)),
    figures = lapply(stats::setNames(nm = ids), function(id) {
      # (a figure with nothing in its list has none)
      d <- back$figures[[id]]
      if (!is.null(d)) d <- .fig_norm(d)
      list(fig = if (length(Filter(length, d))) .fig_norm(unclass(d)))
    })))
  lapply(stats::setNames(nm = ids), function(id) lapply(by, `[[`, id))
}

# The groups but the slow one, which the first screen asks of every report: all
# in one conversion (a fifth of the time of one report after the other).  NULL when
# tflspec says anything: each report is then converted alone, and it is known
# which one it is about.  A report's conditions and ards have columns of their
# own in an order of their own: its ARD rows are left to be made alone.
.rv_first <- setdiff(.rv_groups, "content")
.rv_together <- function(study, full, groups = .rv_first) {
  x <- .rv_tried(.rv_convert(study, full, groups))
  if (length(x$said)) return(NULL)
  lapply(x$rows, function(r) if (any(.ard_open_sheets %in% names(r$ard$ard))) r[names(r) != "ard"] else r)
}

# The `groups` of the reports `ids`, by id: the kept ones, the others
# converted now.  A report's sheets of the groups are one list.
.rv_reports <- function(m, ids, groups = .rv_groups) {
  outputs <- m$spec$outputs
  ids <- ids[ids %in% names(outputs)]
  if (!length(ids)) return(list())
  at <- stats::setNames(.rv_at(m, ids), ids)
  kept <- .rv_found(m, ids)
  without <- function(groups) ids[!vapply(ids, function(id) all(groups %in% names(kept[[id]]$groups)), NA)]
  old <- without(groups)
  if (length(old) && .rv_take_file(m)) {
    kept <- .rv_found(m, ids)
    old <- without(groups)
  }
  # (one that has some of them already is not made with others, .rv_together())
  first <- Filter(function(id) !any(.rv_first %in% names(kept[[id]]$groups)), without(intersect(groups, .rv_first)))
  slow <- if ("content" %in% groups) without("content")
  # (the files of the series are looked at once for all)
  if (length(old) > 1L && tflspec::.call_once_open()) on.exit(tflspec::.call_once_close(), add = TRUE)
  # (the study's code lists they are made of, kept with them)
  asked <- function(f) .tflspec_fn(".lists_asked")(f, outer = FALSE)
  note <- function(ids, lists) for (id in ids) kept[[id]]$lists <<- union(kept[[id]]$lists, lists)
  # (several made together: a list some of them refer to is theirs, any other is all's)
  note_together <- function(outs, lists) {
    refs <- lapply(outs, .list_refs)
    for (id in names(outs)) note(id, c(intersect(lists, refs[[id]]), setdiff(lists, unlist(refs))))
  }
  # the definitions of `some` with their templates' items filled in, each once
  full <- function(some, study) {
    new <- some[vapply(some, function(id) is.null(kept[[id]]$full), NA)]
    if (length(new)) {
      for (id in new) {
        x <- asked(function() .sheets_expand(study, outputs[id]))
        kept[[id]]$full <<- x$value
        note(id, x$asked)
      }
    }
    unlist(lapply(unname(kept[some]), `[[`, "full"), recursive = FALSE)
  }
  # (.spec_study_lean(): a template report's study is another)
  if (length(first) > 1L) for (some in split(first, vapply(outputs[first], function(o) is.null(o$template), NA))) {
    study <- .spec_study_lean(m$spec$study, outputs[some])
    outs <- full(some, study)
    x <- asked(function() .rv_together(study, outs))
    note_together(outs, x$asked)
    x <- x$value
    for (id in some) kept[[id]]$groups[names(x[[id]])] <- x[[id]]
  }
  # (the table sheets of many, as a check of the study asks: together too)
  if (length(slow) > 1L) for (some in split(slow, vapply(outputs[slow], function(o) is.null(o$template), NA))) {
    study <- .spec_study_lean(m$spec$study, outputs[some])
    outs <- full(some, study)
    x <- asked(function() .rv_together(study, outs, "content"))
    note_together(outs, x$asked)
    x <- x$value
    for (id in some) kept[[id]]$groups[names(x[[id]])] <- x[[id]]
  }
  for (id in without(groups)) {
    study <- .spec_study_lean(m$spec$study, outputs[id])
    full(id, study)
    for (g in setdiff(groups, names(kept[[id]]$groups))) {
      x <- asked(function() .rv_tried(.rv_convert(study, kept[[id]]$full, g)[[id]][[g]]))
      note(id, x$asked)
      x <- x$value
      # (a report whose row cannot be made is on the list all the same)
      if (is.null(x$rows) && g == "report") {
        x$rows$outputs <- .empty_outputs()[NA_integer_, ]
        x$rows$outputs[c("output_id", "description", "section")] <-
          list(id, m$toc[[id]]$label %||% outputs[[id]]$label %||% NA_character_, m$toc[[id]]$section %||% NA_character_)
      }
      kept[[id]]$groups[g] <- list(x$rows)
      kept[[id]]$said[g] <- list(x$said)
    }
  }
  if (length(old)) {
    for (id in old) kept[[id]]$lists_at <- .lists_of_key(m$lists, kept[[id]]$lists)
    .rv_kept$reports[at[old]] <- NULL
    .rv_kept$reports[at[old]] <- unname(kept[old])
    .rv_kept$reports <- utils::tail(.rv_kept$reports, max(.rv_keep, length(outputs)))
    if (length(old) > 1L) .rv_write_file(m)
  }
  lapply(kept, function(x) {
    # (a listing that names no analysis set keeps the subjects of the TOC's)
    if (identical(x$key[[1L]]$kind, "listing") && NROW(x$groups$report$outputs) && is.na(x$groups$report$outputs$population)) {
      x$groups$report$outputs$population <- as.character(x$key[[2L]]$population %||% NA)[1L]
    }
    g <- unname(x$groups[groups])
    part <- function(k) unlist(lapply(g, `[[`, k), recursive = FALSE)
    list(sheets = part("sheets"), ard = part("ard"), lf = part("lf"),
         fig = x$groups$figures$fig, outputs = x$groups$report$outputs)
  })
}

# The study's code lists the kept rows of the reports `ids` were made of.  (A reader
# of a whole sheet is not told them: of a sheet, a program takes its own reports' rows)
.rv_lists <- function(p, ids) {
  m <- .rv_made(p$spec)
  unique(unlist(lapply(.rv_found(m, intersect(ids, m$ids)), `[[`, "lists"), use.names = FALSE))
}

# What is kept of the reports `ids`, those of another definition without groups
.rv_found <- function(m, ids) lapply(stats::setNames(nm = ids), function(id) {
  x <- .rv_kept$reports[[.rv_at(m, id)]]
  key <- list(m$spec$outputs[[id]], m$toc[[id]], m$key)
  if (identical(x$key, key) && identical(x$lists_at, .lists_of_key(m$lists, x$lists))) x else
    list(key = key, lists = character())
})

# The reports' rows from one R session to the next: in a new one tflspec fills in
# the templates of every report anew, with the loading of ggplot2 five seconds for
# 37 reports on a screen.  One file for the study in use, in the home
# (cache/rows/), with what the rows are made with (.rv_maker()) and of (their
# keys): of another content it is not taken.  A cache: losing it costs time only.
# NULL: none for this planner, or a package without a build time
.rv_file <- function(m) {
  dir <- m$spec$study$dir
  if (is.null(dir) || !identical(dir, .code_context$root) || !all(nzchar(.code_hash_rec$builds))) return(NULL)
  file.path(tflplanner_home(), "cache", "rows", paste0(.code_hash_md5(dir), ".rds"))
}
# (the session's own ARD methods and statistics, not those .with_study_catalogs() sets
# for a check: the study's, which are in the key.  The company's series folder is there
# by its files, and a session that names its home later has another text here)
.rv_maker <- function() {
  env <- .maker_env()
  set <- .code_context$catalogs
  for (k in names(set)) env$options[[k]] <- set[[k]]
  env$options$tflspec.series_dir <- NULL
  env
}
# Is `x`, as read from the file, what .rv_write_file() writes for this definition and
# these packages?  The one place that says so: anything else is no file
.rv_file_good <- function(x, m) {
  named <- function(l) is.list(l) && length(l) && !is.null(names(l)) && all(nzchar(names(l))) && !anyDuplicated(names(l))
  named(x) && identical(x[["key"]], m$key) && identical(x[["env"]], .rv_maker()) && named(x[["reports"]]) &&
    all(vapply(x[["reports"]], function(r) {
      named(r) && is.list(r[["key"]]) && length(r[["key"]]) == 2L &&
        (is.null(r[["full"]]) || is.list(r[["full"]])) && named(r[["groups"]]) &&
        all(names(r[["groups"]]) %in% .rv_groups) && all(vapply(r[["groups"]], is.list, NA))
    }, NA))
}
# The file's rows among the kept ones, once a session: were there any?
.rv_take_file <- function(m) {
  f <- .rv_file(m)
  if (is.null(f) || isTRUE(.rv_kept$files[[f]])) return(FALSE)
  .rv_kept$files[[f]] <- TRUE
  # safe: a kept file that does not read is made anew
  x <- if (file.exists(f)) tryCatch(suppressWarnings(readRDS(f)), error = function(e) NULL)
  if (!.rv_file_good(x, m)) return(FALSE)
  at <- .rv_at(m, names(x$reports))
  .rv_kept$reports[at] <- lapply(x$reports, function(r) { r$key <- c(r$key, list(m$key)); r })
  TRUE
}
# Written when many were made, and at a save.  (A report tflspec says anything of
# is left out: what it says holds functions of the session)
.rv_write_file <- function(m) {
  f <- .rv_file(m)
  if (is.null(f)) return(invisible())
  x <- Filter(function(r) length(r$groups) && !length(unlist(r$said, recursive = FALSE)), .rv_found(m, m$ids))
  # (none made in this session: a file of these reports stays)
  if (!length(x)) return(invisible())
  x <- lapply(x, function(r) { r$key <- r$key[1:2]; r })
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile("rows-", tmpdir = dirname(f))
  # safe: a cache that cannot be written costs the next session's time only
  ok <- tryCatch({
    saveRDS(list(env = .rv_maker(), key = m$key, reports = x), tmp)
    .rename_retry(tmp, f)
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok) unlink(tmp)
  invisible()
}

# A study made with many reports at once: all their rows, for the first check of the
# next session (37 reports: four seconds of it).  A person's save does not wait for them
.rv_make_all <- function(study) {
  m <- .rv_made(study$planner$spec)
  invisible(.rv_reports(m, m$ids))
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
  # (the attributes in the order R's own edits of a frame leave them: the
  # records of programs are of its bytes, .code_hash_md5())
  structure(out, row.names = .set_row_names(sum(vapply(frames, nrow, 1L))), class = "data.frame")
}

# One sheet of `part` ("sheets", "ard", "lf"), whole.  A sheet with no output_id
# is the study's.  The study's rows stand before the reports', on the report
# sheet after them.
.rv_sheet <- function(m, part, s) .rv_once(m, paste(part, s), {
  base <- .rv_study(m)[[part]][[s]]
  if (!"output_id" %in% names(base)) base else {
    own <- lapply(.rv_reports(m, m$ids, .rv_group(part, s)), function(x) x[[part]][[s]])
    if (part == "sheets") own <- .sheet_optional_even(c(list(base), Filter(Negate(is.null), own)), s)[-1L]
    .rv_bind(base[0L, , drop = FALSE], if (part == "sheets" && s == "report") c(own, list(base)) else c(list(base), own))
  }
})

# A sheet for a reader.  `id` "": whole; NA: the study's own rows; a report's
# id: its rows, no other report converted.
.planner_rows <- function(p, part, s, id = "") {
  if (part == "ard" && !is.null(d <- attr(p, "ard_draft"))) {
    d <- d$ard[[s]]
    if (identical(id, "") || !"output_id" %in% names(d)) return(d)
    return(d[d$output_id %in% id, , drop = FALSE])
  }
  m <- .rv_made(p$spec)
  if (identical(id, "")) return(.rv_sheet(m, part, s))
  base <- .rv_study(m)[[part]][[s]]
  if (!"output_id" %in% names(base)) return(base)
  if (is.na(id)) return(base[is.na(base$output_id), , drop = FALSE])
  .rv_reports(m, id, .rv_group(part, s))[[id]][[part]][[s]] %||% {
    none <- base[0L, , drop = FALSE]
    if (part == "sheets") .sheet_optional_drop(none, s) else none
  }
}

# A sheet of `ard` that is the study's alone ("datasets", "populations", "study"):
# x$ard$<sheet> makes the analyses of every report first, seconds in a new R
# session.  `x`: a planner, or a list with its rows (rows an AI gave)
# safe: the one reader of these sheets
.study_rows <- function(x, s) if (inherits(x, "tflplanner")) .planner_rows(x, "ard", s) else x$ard[[s]]

# The reports as their rows are made of them: a template's items filled in
.rv_expanded <- function(p) {
  m <- .rv_made(p$spec)
  .rv_reports(m, m$ids, "codelists")
  lapply(stats::setNames(nm = m$ids), function(id) .rv_kept$reports[[.rv_at(m, id)]]$full[[id]])
}

# Two planners of the same definition (the study's copy of its series is a
# matter of its files: a save that writes an edit of it changes no definition)
.same_planner <- function(a, b) {
  x <- lapply(list(a, b), function(p) { m <- .rv_made(p$spec); list(m$key$study, m$lists, m$toc, m$spec$outputs) })
  identical(x[[1L]], x[[2L]])
}
