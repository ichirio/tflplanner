# The study's ARD definition, as the app keeps it.
#
# The engine -- the definition checked, turned into cards / cardx code, and
# run -- is tflspec's (tfl_ard_spec(), tfl_ard_code(), tfl_build_ard()).  What is
# here belongs to a study: editing its rows, saving its definition and
# programs in the study folder, running them there, and where each output's
# ARD stands.  The catalogs the engine checks against are the company
# standards' (sheets ard_methods and ard_statistics); every call to the
# engine passes them.

# the sheets of an ARD definition and their columns (tflspec's: the same as
# long as it is loaded, so made once -- a report written asks some 30 times)
.ard_sheets <- function() {
  if (is.null(.ard_sheets_made$cols)) .ard_sheets_made$cols <- lapply(tflspec::tfl_ard_spec_template(), names)
  .ard_sheets_made$cols
}
.ard_sheets_made <- new.env(parent = emptyenv())

# A part of the inputs the reports and their programs use (canon 12-09,
# 12-12): while a study is open (.use_study()), the study's copy of its
# series' part file (spec/series/<series>/<file>, copied with the series:
# tfl_copy_templates()); a part the copy has not is an error naming the
# file and how to copy it (tflspec 5-11-11 SR0422: there is no standard in
# tflspec to fall back to).  With no study open, the company standards'
# (company_standards()), as with a context whose study folder is gone (a
# study removed while it was open).  `part`: "ard_methods", "ard_statistics",
# "code_templates" or "settings" (the settings sheet of the copy's
# company_standards.xlsx, tflplanner's own workbook: tflplanner's built-in
# settings when it has none).
.study_part <- function(part, root = .code_context$root) {
  if (is.null(root) || !dir.exists(root)) return(company_standards()[[part]])
  f <- .study_part_file(root, part)
  if (is.null(f)) return(.builtin_standards()$settings)
  key <- paste(f, .md5_kept(f))
  hit <- .study_part_cache[[part]]
  if (!is.null(hit) && identical(hit$key, key)) return(hit$value)
  read <- switch(part, ard_methods = tflspec::tfl_read_ard_methods,
                 ard_statistics = tflspec::tfl_read_ard_statistics,
                 code_templates = tflspec::tfl_read_code_templates,
                 settings = function(f) read_standards(f)$settings)
  value <- read(f)
  assign(part, list(key = key, value = value), envir = .study_part_cache)
  value
}

.study_part_cache <- new.env(parent = emptyenv())

# tflspec's names of the part SPEC files (tflspec::.study_part_file())
.study_part_names <- c(ard_methods = "methods", ard_statistics = "statistics",
                       code_templates = "code_templates", setup_code = "setup_code")

# The study's copy of a part file (its series' copy: one series a study):
# a part SPEC file's path, or an error when the copy has not it (tflspec's
# reader); the settings' workbook's path, NULL when it has none
.study_part_file <- function(root, part) {
  if (part %in% names(.study_part_names)) {
    return(tflspec::.study_part_file(root, .study_part_names[[part]]))
  }
  have <- .study_series_copy_of(list(spec = list(study = list(dir = root))))
  if (!length(have$series)) return(NULL)
  f <- file.path(.series_copy_root(root), have$series[[1L]], "company_standards.xlsx")
  if (file.exists(f)) f
}

# the catalogs the engine and the app read (.study_part())
.std_ard_methods <- function(root = .code_context$root) {
  m <- .study_part("ard_methods", root)
  # a column the company's workbook did not have (read as all blank,
  # spec 7-2-2-2) is left out, so tflspec gives each method the core
  # series' value, as for its own catalog without it: blank would say
  # "no" (blank_as_missing) where the series says "true"
  for (k in .std_series_default_cols) {
    if (k %in% names(m) && all(is.na(m[[k]]))) m[[k]] <- NULL
  }
  m[] <- lapply(m, function(v) ifelse(is.na(v), "", v))
  m
}

# the methods' columns tflspec fills from the core series when a catalog
# has none (tflspec#1215: its .method_col())
.std_series_default_cols <- c("form", "blank_as_missing")

# `expr` with the ARD methods and statistics of the study in `dir`, its copy
# of its series', as the ones tflspec's functions read (tfl_ard_methods()):
# a company's own method is one a review and an AI draft may name.  No
# study, or one with no copy of a series yet: `expr` as it is
.with_study_catalogs <- function(dir, expr) {
  if (is.null(dir) || !length(.study_series_copy_of(list(spec = list(study = list(dir = dir))))$series)) {
    return(expr)
  }
  old <- options(tflspec.ard_methods = .std_ard_methods(dir), tflspec.ard_statistics = .std_ard_statistics(root = dir))
  on.exit(options(old), add = TRUE)
  expr
}

# The keyword a method stands for: its own name, or the keyword whose
# function it names (`cards::ard_tabulate` -> `categorical`; tflspec makes
# the same analysis of either).  Other methods as they are.
.method_kw <- function(m) {
  keys <- .std_ard_methods()
  j <- match(m, keys$call)
  ifelse(!m %in% keys$method & !is.na(j), keys$method[j], m)
}

# The keywords the ARD tab offers as the company's: those it added or
# changed.  tflspec's own, as built in, are offered as the cards / cardx
# functions they call (the 2026-10-05 decision); a row that names one keeps
# it.  Subjects and custom code (no function to name) are always there.
.company_keywords <- function(current = NA_character_) {
  m <- .std_ard_methods()
  b <- tflspec::tfl_ard_methods()
  cols <- intersect(c("method", "call", "kind", "defaults", "statistics",
                      "formats"), intersect(names(m), names(b)))
  flat <- function(d) do.call(paste, c(lapply(d[cols], function(v)
    ifelse(is.na(v), "", as.character(v))), sep = "\r"))
  keep <- !flat(m) %in% flat(b) | startsWith(m$call, "(") |
    m$method %in% current
  m[keep, , drop = FALSE]
}

.std_ard_statistics <- function(kind = NULL, root = .code_context$root) {
  d <- .study_part("ard_statistics", root)
  if (!is.null(kind)) d <- d[d$kind %in% kind, , drop = FALSE]
  rownames(d) <- NULL
  d
}

# ... those of some kinds, each once, its label in the app's language
# ("stat-label:<label>" in the translations; as it is when there is none)
.stat_labels <- function(kinds, t = identity) {
  d <- .std_ard_statistics(kinds)
  d <- d[!duplicated(d$statistic), , drop = FALSE]
  d$label <- vapply(d$label, function(l) {
    if (is.na(l)) return(l)
    k <- paste0("stat-label:", l)
    v <- t(k)
    if (identical(v, k)) l else v
  }, "", USE.NAMES = FALSE)
  d
}

# the engine, with the company standards' catalogs
.ard_spec <- function(x) {
  tflspec::tfl_ard_spec(x, statistics = .std_ard_statistics(),
                    methods = .std_ard_methods())
}

.ard_spec_code <- function(spec, ...) {
  tflspec::tfl_ard_code(spec, ..., statistics = .std_ard_statistics(),
                         methods = .std_ard_methods())
}

# The reports' code lists as the ARD programs, the page, the preview and the
# ARD's fingerprint all read them: what tflspec gives for the study and its
# reports as objects (.report_codelists(), the function tfl_ard_program() is
# written with) -- each report's own lists, a reference to one of the study's
# lists as its rows, and the study's own lists (defaults.yml `codelists:`) by
# a variable's name where the report does not define the variable (rows
# flagged `open`, SR1546, SR1548).  A planner with no study spec: the view's
# rows of the reports.  NULL when there are none.
# A report whose definition tflspec does not read is left out, the others are
# made; an ask for every report's rows says which, as a message (to the
# console), once until the reports left out are others.
# `ids`: these reports' rows only (NULL: every report's).  Each report's rows
# are kept with what they are made from and made again only when that is no
# longer identical(): the report's object, its own list rows, what it reads
# (.report_reads()), the study lists it names, the study's other parts and
# the series copy.  No ARD definition is made for them.
# `alone`: made for `ids` only, whatever else is out of date (one made ahead
# behind the screen, a report at a time: .ard_hash_part()).
.study_codelists <- function(p, ids = NULL, alone = FALSE) {
  if (is.null(p$spec)) {
    cl <- if (!is.null(p$sheets$codelists)) sheet_rows(p, "codelists", "")
    cl <- .cl_rows_or_null(.codelists_of_reports(cl))
    if (!is.null(ids) && !is.null(cl)) cl <- .cl_rows_or_null(cl[cl$output_id %in% ids, , drop = FALSE])
    return(cl)
  }
  now <- .cl_spec(p)
  sp <- now$spec
  # (the rows of the reports' own lists: the view of the object the planner
  # keeps in step with it, .spec_now(); a row's `note` has no place in the object)
  rows <- .codelists_of_reports(sheet_rows(p, "codelists", ""))
  rows <- rows[setdiff(names(rows), "note")]
  of <- function(keep) {
    if (!is.data.frame(rows) || !"output_id" %in% names(rows)) return(rows)
    d <- rows[keep(rows$output_id), , drop = FALSE]
    rownames(d) <- NULL
    d
  }
  have <- names(sp$outputs)
  asked <- if (is.null(ids)) have else have[have %in% ids]
  toc <- sp$study$toc$outputs
  toc <- toc[lengths(lapply(toc, `[[`, "id")) > 0L]
  toc_ids <- vapply(toc, `[[`, "", "id")
  in_toc <- function(x) x[order(match(x, toc_ids, nomatch = length(toc_ids) + 1L), seq_along(x))]
  asked <- in_toc(asked)
  out <- asked
  lists <- sp$study$codelists
  own_lists <- names(.own_codelists(lists))
  # (the study but its lists, its TOC and what says when it was saved: each
  # report takes its own of the first two)
  study <- sp$study
  study[c("codelists", "toc")] <- NULL
  if (is.list(study$study) && !is.data.frame(study$study)) {
    study$study[c("created", "updated", "tflplanner", "packages")] <- NULL
  }
  series <- .program_key_series(p)
  read_vars <- .tflspec_fn(".ard_read_vars")
  report_codelists <- .tflspec_fn(".report_codelists")
  reads <- list()
  keys <- stats::setNames(paste(sp$study$dir, have), have)
  inputs_of <- function(id) {
    o <- sp$outputs[[id]]
    mine <- of(function(x) x %in% id)
    a <- reads[[id]]$ard$analyses
    # (the study's lists the report names: those its own rows or `codelists:`
    # refer to, and those of a variable it reads and has no list of its own for)
    refs <- unlist(lapply(names(o$codelists), function(v) {
      x <- o$codelists[[v]]
      if (is.list(x) && any(c("list", "codes") %in% names(x))) x$list %||% v
    }))
    named <- c(setdiff(read_vars(as.list(a)), c(mine$variable, names(o$codelists))), mine$list, refs)
    named <- intersect(names(lists), named)
    list(o, mine, reads[[id]], lists[named], named %in% own_lists, study, toc[toc_ids %in% id], series)
  }
  inputs <- list()
  # (looked at once for this planner: a save asks for all the reports' lists
  # several times over)
  of_now <- list(p, series)
  if (!identical(.cl_memo$of, of_now)) {
    .cl_memo$of <- of_now
    .cl_memo$at <- .cl_memo$at + 1L
  }
  stale_of <- function(ids) {
    ids <- ids[!vapply(ids, function(id) identical(.cl_memo$reports[[keys[[id]]]]$at, .cl_memo$at), NA)]
    reads[ids] <<- .report_reads(p, ids, sp$outputs)[ids]
    inputs[ids] <<- lapply(ids, inputs_of)
    same <- vapply(ids, function(id) identical(.cl_memo$reports[[keys[[id]]]]$inputs, inputs[[id]]), NA)
    for (id in ids[same]) .cl_memo$reports[[keys[[id]]]]$at <- .cl_memo$at
    ids[!same]
  }
  stale <- stale_of(asked)
  # (something asked is out of date: every report that is, made now from one
  # read -- an opening, and a change of what the study shares, ask for them
  # one at a time)
  if (length(stale) && !alone && length(asked) < length(have)) {
    asked <- in_toc(have)
    stale <- asked[asked %in% c(stale, stale_of(setdiff(asked, out)))]
  }
  # (several to make: the whole view read once, which the app keeps.  One:
  # the whole view if the app has read it for this state, else that report's
  # part, kept -- the whole one takes eight times as long after an edit.  A
  # view one report's rows stop: each report's rows alone)
  # safe: the view only read, as .report_reads() cuts it by report; nothing written to it
  view <- p$ard
  whole <- if (length(stale) && !is.null(view)) {
    if (length(stale) > 1L || alone) .cl_ok(.cl_read(.ard_spec_last(view))) else .ard_spec_kept(view)
  }
  # (several to make: one read of them all, then cut by report; a report
  # that stops it: each alone)
  cols <- lapply(reads, function(r) r$header_cols)
  together <- if (length(stale) > 1L && !is.null(whole)) {
    .cl_ok(.cl_read(report_codelists(sp$study, sp$outputs[stale], of(function(x) x %in% stale), spec = whole,
                                     header_cols = cols)))
  }
  for (id in stale) {
    .cl_memo$made <- .cl_memo$made + 1L
    value <- if (!is.null(together)) {
      d <- together[together$output_id %in% id, , drop = FALSE]
      rownames(d) <- NULL
      d
    } else {
      # (a report whose definition is not read is its own fault: its lists
      # are left out, its program and its status say the error)
      .cl_read(report_codelists(sp$study, sp$outputs[id], of(function(x) x %in% id),
                                spec = whole %||% if (!is.null(view)) .ard_spec_part(reads[[id]]$ard),
                                header_cols = cols))
    }
    .cl_memo$reports[[keys[[id]]]] <- list(inputs = inputs[[id]], value = value, at = .cl_memo$at)
  }
  parts <- lapply(stats::setNames(nm = out), function(id) .cl_memo$reports[[keys[[id]]]]$value)
  left <- unique(c(now$left, out[vapply(parts, inherits, NA, "condition")]))
  parts <- unname(parts[!names(parts) %in% left])
  # (rows of a report that has no object: kept, last)
  rest <- of(function(x) !is.na(x) & !x %in% have & (is.null(ids) | x %in% ids))
  if (NROW(rest)) parts <- c(parts, list(report_codelists(sp$study, list(), rest)))
  cl <- do.call(rbind, parts)
  if (!is.null(cl)) rownames(cl) <- NULL
  if (is.null(ids)) {
    at <- paste("study", sp$study$dir)
    if (length(left) && !identical(.cl_memo$said[[at]], left)) {
      message("The code lists of these reports are left out, their definition is not read: ",
              paste(left, collapse = ", "))
    }
    .cl_memo$said[[at]] <- left
  }
  .cl_rows_or_null(cl)
}

# `x`, or the condition where tflspec does not take the definition it reads: a
# value (tflspec_spec_error) or a key or a form (tflspec_spec_form).  The code
# lists are asked for by the screen's marks, which must come up all the same;
# the Check tab says what does not hold
.cl_read <- function(x) {
  tryCatch(x, tflspec_spec_error = function(e) e, tflspec_spec_form = function(e) e)
}
.cl_ok <- function(x) if (!inherits(x, "condition")) x

# The planner's objects with its sheets' edits (.spec_now()).  Sheets that do
# not go into objects as a whole: the objects as last in step, each report
# whose own rows are ahead taken in alone; `left`: those that do not go
.cl_spec <- function(p) {
  sp <- .cl_read(.spec_now(p))
  if (!inherits(sp, "condition")) return(list(spec = sp, left = character()))
  sp <- p$spec
  left <- character()
  for (id in .spec_ahead_reports(p)) {
    # safe: one report's sheets that are ahead taken into a copy of the objects; the planner stays as it is
    one <- .cl_read(.spec_sync(p, p$spec$meta, only = id)$spec)
    if (inherits(one, "condition")) left <- c(left, id) else sp$outputs[[id]] <- one$outputs[[id]]
  }
  list(spec = sp, left = left)
}

# (`reports`: each report's rows with what they were made from; `made`: how
# many times a report's rows were made, the tests' count; `of`: the planner
# and the series last looked at, `at`: which one that was, a report's `at`
# the one it was last found to hold for)
.cl_memo <- new.env(parent = emptyenv())
.cl_memo$reports <- list()
.cl_memo$made <- 0L
.cl_memo$at <- 0L
.cl_memo$parts <- list()
.cl_memo$said <- list()

# The view as read, if the app has read it for this state (.ard_spec_last());
# NULL if not
.ard_spec_kept <- function(ard) {
  key <- list(ard, .std_ard_statistics(), .std_ard_methods())
  for (e in .ard_spec_cache$kept) if (identical(e$key, key)) return(e$spec)
  NULL
}

# One report's part of the view, read: kept, the last 50 (apart from
# .ard_spec_last()'s few, which the whole views are)
.ard_spec_part <- function(ard) {
  key <- list(ard, .std_ard_statistics(), .std_ard_methods())
  for (e in .cl_memo$parts) if (identical(e$key, key)) return(e$spec)
  spec <- .ard_spec(ard)
  .cl_memo$parts <- c(list(list(key = key, spec = spec)), utils::head(.cl_memo$parts, 49L))
  spec
}

# What the reports `ids` (of the objects `outputs`) read, the templates filled
# in: the one place that reads the view for their code lists.  Needed of each
# analysis of a report: `by`, `strata`, `variables`, `args`, `code`, `post`
# (and an item's `ards`); of its data rows, and those of no report:
# `output_id`, `data_id`, `levels`; what the study shares, for the rows to
# read as a definition; and the columns of its column header, noted when its
# template was filled in (.keep_header_cols()).  The view is made from the
# object; fed from the object later, the callers do not see it.  By id,
# list(ard =, the view's ARD sheets cut to the report, NULL with no view;
# header_cols =, NULL when not noted: tflspec resolves the report for them).
.report_reads <- function(p, ids, outputs) {
  series <- .series_copy_state(p$spec$study$dir)
  # safe: the one place that reads the view for the code lists; split once, then a copy cut to each report
  ard_of <- .ard_specs_by_report(p$ard)
  lapply(stats::setNames(nm = ids), function(id) {
    kept <- .header_cols_memo$by[[paste(p$spec$study$dir, id)]]
    same <- !is.null(kept) && identical(kept$series, series) && identical(kept$of, .header_cols_of(outputs[[id]]))
    list(ard = ard_of(id), header_cols = if (same) kept$cols)
  })
}

# The columns of a report's column header as its filled-in template `full` has
# them, noted with what they come from (the report's object `o` but its page
# and its added analyses, which no column header reads, and the series copy):
# the same resolve that makes the view's rows, so none is made again for them
.keep_header_cols <- function(dir, o, full) {
  .header_cols_memo$by[[paste(dir, o$id)]] <- list(of = .header_cols_of(o), series = .series_copy_state(dir),
                                                  cols = .tflspec_fn(".header_n_cols")(full$content))
}
.header_cols_of <- function(o) o[setdiff(names(o), c("page", "ard"))]
.header_cols_memo <- new.env(parent = emptyenv())
.header_cols_memo$by <- list()

.cl_rows_or_null <- function(cl) {
  if (is.null(cl) || !nrow(cl)) return(NULL)
  cl <- cl[!is.na(cl$variable) & !is.na(cl$value), , drop = FALSE]
  if (nrow(cl)) cl
}

# The app's own reading of a row, for its forms (the engine reads them the
# same way: tflspec's .split_bar / .parse_formats / .fmt_ok / .stat_kinds).
.split_bar <- function(x) {
  if (is.null(x) || is.na(x) || !nzchar(trimws(x))) return(character())
  trimws(strsplit(x, "|", fixed = TRUE)[[1L]])
}

# What an analysis computes when it names no statistics (cards' defaults)
.method_default_stats <- function(kinds) {
  switch(kinds %||% "",
         continuous = c("N", "mean", "sd", "median", "p25", "p75", "min", "max"),
         categorical = c("n", "N", "p"),
         missing = c("N_obs", "N_miss", "N_nonmiss", "p_miss", "p_nonmiss"),
         character())
}

.stat_kinds <- function(kind) {
  switch(kind %||% "",
         continuous = "continuous", categorical = "categorical",
         missing = "missing", "result")
}

.fmt_ok <- function(f) grepl("^(x+(\\.x+)?%?|[0-9]+|pvalue)$", f)

.parse_formats <- function(x) {
  p <- .split_bar(x)
  if (!length(p)) return(character())
  k <- trimws(sub("=.*$", "", p))
  v <- trimws(sub("^[^=]*=", "", p))
  v[!grepl("=", p, fixed = TRUE)] <- NA
  stats::setNames(v, k)
}

.study_value <- function(x, key, default) {
  v <- x$study$value[match(key, x$study$key)]
  if (length(v) && !is.na(v)) v else default
}

.ard_file <- "ard_spec.xlsx"

.empty_ard_spec <- function() tflspec::tfl_ard_spec_template()

.normalize_ard_sheet <- function(d, sheet) {
  cols <- .ard_sheets()[[sheet]]
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  # (a sheet of open columns -- conditions: a column a param; ards: a call's
  # keys, tflspec#827 -- keeps its own after the fixed ones)
  if (sheet %in% .ard_open_sheets) cols <- c(cols, setdiff(names(d), cols))
  out <- lapply(cols, function(c) {
    v <- if (c %in% names(d)) as.character(d[[c]]) else
      rep(NA_character_, nrow(d))
    v <- trimws(v)
    v[!is.na(v) & !nzchar(v)] <- NA
    v
  })
  out <- as.data.frame(stats::setNames(out, cols), stringsAsFactors = FALSE)
  out <- out[rowSums(!is.na(out)) > 0, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# A report's own ARD file ("rds") or its record ("csv"), relative to the
# study folder or a batch folder: the fixed place of the reports' ARDs,
# output/ard/report/ (the study helpers' report_ard_file(): what save_ard()
# writes)
.report_ard_rel <- function(output_id, ext = "rds") {
  if (!length(output_id)) return(character())
  file.path("output", "ard", "report",
            paste0(gsub("[^A-Za-z0-9._-]", "_", output_id), ".", ext))
}

# The study ARD an official run collected at its end (collect_ard()), in its
# batch folder `root`.  The study's working folder has none: the design aids
# read the reports' own files.
.run_ard_file <- function(root) file.path(root, "output", "ard", "ard.rds")

# The reports' own ARD files in the study's working folder, in the order
# of `ids` (the ARD definition's order when NULL), then any other there
.report_ard_files <- function(study, ids = NULL) {
  dir <- file.path(study$path, "output", "ard", "report")
  have <- list.files(dir, "[.]rds$", full.names = TRUE)
  if (is.null(ids)) ids <- unique(stats::na.omit(study$planner$ard$analyses$output_id))
  want <- file.path(study$path, .report_ard_rel(ids))
  c(want[want %in% have], sort(setdiff(have, want)))
}

# Reports' ARDs bound (NULL: none): one is itself
.bind_ard_parts <- function(parts) {
  parts <- Filter(Negate(is.null), unname(parts))
  if (!length(parts)) return(NULL)
  if (length(parts) == 1L) parts[[1L]] else do.call(rbind, parts)
}

# The ARD sheets whose columns are not fixed: after output_id, analysis_id
# and row, conditions has a column a param and ards a call's keys
# (tflspec#827)
.ard_open_sheets <- c("conditions", "ards")

# a sheet's rows with the columns given, in their order (NA where it had none)
.ard_with_cols <- function(d, cols) {
  for (k in setdiff(cols, names(d))) d[[k]] <- rep(NA_character_, nrow(d))
  d[, cols, drop = FALSE]
}

# a sheet's own help (tflspec's, English; "" for none)
.ard_sheet_help <- function(sheet) {
  d <- tryCatch(tflspec::tfl_spec_columns(sheet), error = function(e) NULL)
  h <- if (is.data.frame(d)) d$description[is.na(d$column)] else character()
  if (length(h)) h[[1L]] else ""
}

# The ARD sheets whose rows are a report's (output_id)
.ard_report_sheets <- c("analyses", "conditions", "ards")

#' A report's rows of the ARD definition
#'
#' `ard_rows()` gives the rows of an ARD definition sheet the app shows for
#' a report (`analyses`, `conditions`, `ards`: that report's; the other
#' sheets are the study's);
#' `set_ard_rows()` puts them back, edited.
#'
#' @param x A `tflplanner`.
#' @param sheet `analyses`, `conditions`, `ards`, `datasets`, `populations`
#'   or `study`.
#' @param output_id A report, or `""` / `NA` for every row.
#' @param rows The rows, edited.
#' @return `ard_rows()`: a data frame; `set_ard_rows()`: the `tflplanner`,
#'   the change written into the report's SPEC.  The analyses of a report
#'   made from a template are its template's: changing them is an error.
#' @examples
#' x <- new_planner(series = "tflspec_v1")
#' ard_rows(x, "datasets")  # the datasets of the ARD definition (none yet)
#' ard_rows(x, "analyses", "T-1")  # a report's analyses
#' @export
ard_rows <- function(x, sheet, output_id = "") {
  d <- x$ard[[sheet]]
  if (!sheet %in% .ard_report_sheets || identical(output_id, "") || is.na(output_id)) {
    return(d)
  }
  d[!is.na(d$output_id) & d$output_id == output_id, , drop = FALSE]
}

# Whether a report's analyses make an ARD: a figure's `type: value` and
# `type: model` items are objects of the figure itself (tflspec 1-11-23 to
# 1-11-25); a table's always do (its ARD is what it prints)
.makes_ard <- function(x, output_id) {
  a <- ard_rows(x, "analyses", output_id)
  if (!NROW(a)) return(FALSE)
  type <- a$type %||% rep(NA_character_, nrow(a))
  any(is.na(type) | type == "ard") || !identical(report_info(x, output_id)$type, "figure")
}

# The reports with an ARD program of their own, in the analyses' order
.ard_report_ids <- function(x) {
  a <- x$ard$analyses
  ids <- as.character(unique(stats::na.omit(a$output_id)))
  # (only a report with no item that makes one is asked about)
  type <- a$type %||% rep(NA_character_, NROW(a))
  sure <- unique(a$output_id[is.na(type) | type == "ard"])
  ids[vapply(ids, function(id) id %in% sure || .makes_ard(x, id), NA)]
}

# The ARD definition `spec` with the study's ADaM metadata and its figures
# named: a figure's ARD
# program makes only the values and the models its ARD reads, the others are
# made by the figure's own program (tflspec SR1203)
.with_figures <- function(spec, x) {
  if (is.null(spec)) return(NULL)
  a <- spec$analyses
  type <- a$type %||% rep(NA_character_, NROW(a))
  ids <- as.character(unique(stats::na.omit(a$output_id[type %in% c("value", "model")])))
  spec$figures <- ids[vapply(ids, function(id) identical(report_info(x, id)$type, "figure"), NA)]
  # (the study's ADaM metadata, as the preview's definition has it: a variable
  # a code list maps is listed, so the program keeps its zero rows as the
  # preview does, and the fingerprint is the same)
  if (inherits(x$spec$study, "tfl_study_spec")) spec$adam_meta <- tflspec::.adam_meta_used(x$spec$study)
  spec
}

#' @rdname ard_rows
#' @export
set_ard_rows <- function(x, sheet, output_id = "", rows) {
  if (!sheet %in% .ard_item_sheets()) return(.study_sheet_put(x, sheet, rows))
  if (!identical(output_id, "") && !is.na(output_id)) {
    return(.ard_edit(x, output_id, function(x) .put_ard_rows(x, sheet, output_id, rows)))
  }
  # (every report's: each one whose rows changed, one after the other)
  rows <- .normalize_ard_sheet(.drop_blank_rows(as.data.frame(rows, stringsAsFactors = FALSE)), sheet)
  if (anyNA(rows$output_id)) stop("Every row of `", sheet, "` needs its report (`output_id`).", call. = FALSE)
  for (id in .ard_changed_reports(x$ard[[sheet]], rows)) x <- set_ard_rows(x, sheet, id, .ard_rows_of(rows, id))
  x
}

# ... the rows of the view alone (.spec_view_output(): made from the SPEC)
.put_ard_rows <- function(x, sheet, output_id = "", rows) {
  rows <- .drop_blank_rows(as.data.frame(rows, stringsAsFactors = FALSE))
  whole <- !sheet %in% c(.ard_report_sheets, "analysis_data") || identical(output_id, "") ||
    is.na(output_id)
  if (!whole) rows$output_id <- rep(output_id, nrow(rows))
  rows <- .normalize_ard_sheet(rows, sheet)
  if (whole) {
    x$ard[[sheet]] <- rows
    return(x)
  }
  d <- x$ard[[sheet]]
  # (a sheet of open columns: the report's and the others' columns together,
  # blank where a row has none)
  if (sheet %in% .ard_open_sheets) {
    cols <- union(names(d), names(rows))
    d <- .ard_with_cols(d, cols)
    rows <- .ard_with_cols(rows, cols)
  }
  mine <- !is.na(d$output_id) & d$output_id == output_id
  at <- if (any(mine)) which(mine)[1L] - 1L else nrow(d)
  rest <- d[!mine, , drop = FALSE]
  before <- sum(!mine[seq_len(at)])
  d <- rbind(rest[seq_len(before), , drop = FALSE], rows,
             rest[setdiff(seq_len(nrow(rest)), seq_len(before)), ,
                  drop = FALSE])
  rownames(d) <- NULL
  x$ard[[sheet]] <- d
  x
}

# The ARD definition lives in the app (the study's state); saving writes the
# ARD programs from it (a study of the YAML spec keeps the definition in its
# spec files).
.ard_json <- "ard_definition.json"

# The planner's ARD sheets as a save reads them
.ard_sheets_of <- function(p) {
  a <- p$ard %||% .empty_ard_spec()
  stats::setNames(lapply(names(.ard_sheets()), function(s) .normalize_ard_sheet(a[[s]], s)),
                  names(.ard_sheets()))
}

# (`ids`: these reports' programs only; `look`: .save_ard_programs()'s)
.save_ard <- function(p, root, ids = .ard_report_ids(p), look = NULL) {
  out <- data.frame(file = character(), status = character(),
                    stringsAsFactors = FALSE)
  a <- .ard_sheets_of(p)
  # a definition that does not hold writes no ARD program: said, not
  # passed over (#323) -- the rest of the save is still worth keeping
  problem <- NULL
  spec <- tryCatch(.ard_spec_last(a, say = TRUE), error = function(e) {
    problem <<- conditionMessage(e)
    NULL
  })
  if (!is.null(spec) && nrow(a$analyses)) {
    progs <- .save_ard_programs(.with_figures(spec, p), root, .study_codelists(p),
                                ids = intersect(.ard_report_ids(p), ids), look = look)
    out <- rbind(out, progs)
    attr(out, "no_ard") <- attr(progs, "no_ard")
    if (is.null(look)) .ard_code_keep(p, root, intersect(.ard_report_ids(p), ids))
  }
  if (nrow(a$analyses)) attr(out, "problem") <- problem
  # (the definition read, NULL when it does not hold: the save writes
  # study_setup.R's ARD section from it, not reading it again -- #738)
  attr(out, "spec") <- spec
  out
}

# the copy in the study folder, read back
.read_ard_json <- function(f) {
  x <- jsonlite::fromJSON(f, simplifyVector = TRUE)
  stats::setNames(lapply(names(.ard_sheets()), function(s) {
    d <- x[[s]]
    d <- if (is.null(d) || !length(d)) data.frame() else
      as.data.frame(lapply(d, as.character), stringsAsFactors = FALSE)
    .normalize_ard_sheet(d, s)
  }), names(.ard_sheets()))
}

#' Run a report's analyses, or the whole study's
#'
#' Runs [tflspec::tfl_ard_code()] in its own R process from the study folder,
#' after the study's setup (`programs/study_setup.R`, as the ARD programs run
#' it: the series' functions a template calls are loaded), and reads back the
#' ARD it makes.
#'
#' @param study An `rtfstudy`.
#' @param output_id A report, or `NULL` for the study (each report's ARD
#'   saved to its own file, `output/ard/report/<id>.rds`, with its record
#'   `<id>.csv`; the study's working folder has no collected study ARD).
#' @param timeout Seconds to allow.
#' @return A list: `ard` (or `NULL`), `objects` (the other objects the code
#'   makes, glanced at: a data frame's first rows, anything else as it
#'   prints), `error`, `log`, `seconds`, `code`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it runs in its own R process)
#' s <- create_sample_study(run = FALSE)
#' r <- run_ard(s, "14.1.2")
#' r$seconds
#' head(ard_view(r$ard), 3)
#' }
#' options(old)
#' @export
run_ard <- function(study, output_id = NULL, timeout = 600) .run_ard(study, output_id, timeout)

# (`warm`: a preview's, in the R started ahead for it)
.run_ard <- function(study, output_id = NULL, timeout = 600, warm = FALSE) {
  # (a definition tflspec's check refuses -- a function the installed
  # package has not, say: said as the run's error, nothing run)
  spec <- tryCatch(.ard_spec(study$planner$ard), tflspec_spec_error = function(e) e)
  if (inherits(spec, "error")) {
    return(list(ard = NULL, error = conditionMessage(spec), log = "", seconds = 0, code = character()))
  }
  code <- .ard_spec_code(.with_figures(spec, study$planner), output_id = output_id,
                        save = is.null(output_id), dir = study$path,
                        codelists = .study_codelists(study$planner, output_id))
  if (is.null(output_id)) code <- .ard_no_collect(code)
  tmp <- tempfile("ard")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  f <- file.path(tmp, "make_ard.R")
  res <- file.path(tmp, "ard.rds")
  t0 <- Sys.time()
  # (the study's setup first, as the ARD programs run it: the series'
  # functions a template's analysis calls are there, #1297; the other
  # objects it makes glanced at where they were made: the analysis step's
  # list, #1290)
  objs <- file.path(tmp, "objects.rds")
  # (the study's: each report's working ARD is made by this code, not by its
  # program on disk; what it is made from is kept as .update_study_ard() does)
  ids <- if (is.null(output_id)) .ard_report_ids(study$planner)
  # safe: with no print no record is kept: the ARD is held to the setup it recorded and the program on disk
  made_from <- lapply(stats::setNames(nm = ids), function(id) tryCatch(.ard_print(study, id, own = TRUE), error = function(e) NULL))
  px <- .run_rscript(c(.source_study_setup_line("globalenv()"), code, sprintf("saveRDS(ard, %s)", encodeString(
    normalizePath(res, "/", FALSE), quote = "\"")),
    .glance_lines("globalenv()", .analysis_object_names(code), objs)), study$path, timeout,
    file = f, warm = warm)
  ok <- file.exists(res)
  for (id in if (ok) ids) .keep_work_ard(study, id, made_from[[id]])
  list(ard = if (ok) readRDS(res),
       objects = if (ok && file.exists(objs)) readRDS(objs),
       error = if (!ok) paste(utils::tail(strsplit(px$stdout, "\n")[[1L]],
                                         15L), collapse = "\n"),
       log = px$stdout,
       seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs")),
                       1),
       code = code)
}

# The whole study's ARD code for the working folder: the reports' own files
# and records only (save_ard()), no collected study ARD -- collect_ard() is
# a run's, in its batch folder (canon Q1 (a), tflspec#1027)
.ard_no_collect <- function(code) {
  code <- code[!grepl("^collect_ard\\(", code)]
  i <- grep("^# each report's ARD into its own file", code)
  if (length(i) == 1L && i + 2L <= length(code) &&
      grepl("^# ARD collected from those files", code[i + 2L])) {
    code <- c(code[seq_len(i - 1L)],
              "# each report's ARD into its own file (output/ard/report/<id>.rds), with",
              "# the fingerprint of its definition (tfl_ard_spec_hash())",
              code[-seq_len(i + 2L)])
  }
  code
}

#' An ARD as a plain table to read
#'
#' @param ard An ARD.
#' @return A data frame of text: the ids, the groups, the variable and its
#'   level, the context, the statistic's name, label and value.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' s <- create_sample_study(run = FALSE)
#' s <- save_study(s)
#' r <- run_ard(s, "14.1.2")
#' head(ard_view(r$ard), 3)  # the ARD as a plain table of text
#' }
#' options(old)
#' @export
ard_view <- function(ard) {
  if (is.null(ard) || !nrow(ard)) return(data.frame())
  flat <- function(v) {
    if (!is.list(v)) return(as.character(v))
    vapply(v, function(e) {
      if (is.null(e) || !length(e)) return("")
      if (is.numeric(e)) return(paste(format(e, digits = 6), collapse = ", "))
      paste(format(e), collapse = ", ")
    }, "")
  }
  keep <- c("output_id", "analysis_id",
            grep("^group[0-9]+(_level)?$", names(ard), value = TRUE),
            "variable", "variable_level", "context", "stat_name",
            "stat_label", "stat", "stat_fmt")
  keep <- intersect(keep, names(ard))
  out <- as.data.frame(lapply(ard[keep], flat), stringsAsFactors = FALSE)
  out[is.na(out)] <- ""
  out
}

# One output's rows of the study ARD (NULL when there are none): the
# working ARD's (what previews and hand runs left) while it is built from
# the definition as it is now; else, read only, the latest official run's
# ARD of that output when that was made from the definition as it is now
# (nothing is copied into output/); else the working rows as they are, or
# NULL.
study_ard_rows <- function(study, output_id) {
  # (the working ARD: each report's own file)
  pick <- function(x, ids) x[x$output_id %in% ids, , drop = FALSE]
  work_of <- function(ids) .bind_ard_parts(lapply(ids, function(id) {
    a <- .read_study_ard(file.path(study$path, .report_ard_rel(id)))
    if (!is.null(a) && "output_id" %in% names(a)) pick(a, id)
  }))
  ids <- unique(output_id)
  # (no official run made an ARD: no hash to work out)
  ok <- if (length(ids)) .latest_ok(study, ids, "ard")
  if (is.null(ok) || all(is.na(ok$path))) return(work_of(ids))
  wst <- .read_ard_status(study)
  from_run <- character()
  runs <- list()
  for (i in which(!is.na(ok$path))) {
    id <- ids[i]
    now <- .ard_hash_accepted(study, id)
    made <- .ard_made_now(study, id, stats::setNames(list(now), id))
    r <- wst[wst$output_id == id, , drop = FALSE][1L, ]
    pth <- .ard_run_current(study, id, ok[i, ], now, made)
    if (is.na(pth)) next
    # (the working ARD first, but for one the previews would not read while
    # the run's is good: .ard_rows_where())
    if (identical(.ard_row_state(study, r, now, made), "built") &&
        !identical(.ard_rows_where(study, id, data.frame(output_id = id, state = "built")), pth)) next
    b <- tryCatch(.read_study_ard(.run_ard_file(pth)), error = function(e) NULL)
    if (is.null(b) || !"output_id" %in% names(b)) next
    from_run <- c(from_run, id)
    runs[[id]] <- pick(b, id)
  }
  if (!length(from_run)) return(work_of(ids))
  .bind_ard_parts(c(list(work_of(setdiff(ids, from_run))), unname(runs)))
}

# The ARD definition as the fingerprint reads it: the planner's own, with
# what tflspec's .ard_spec_of_study() puts in -- the study's rounding (a
# `rounding` row on the study sheet) and its adam_meta -- so that an ARD
# built in the R console beside the app (tfl_build_ard(save = TRUE)) has the
# fingerprint the app works out (tflplanner#1336).  `rounding`, `adam_meta`:
# which of the two go in.  A study with no spec has neither.
.ard_fp_spec <- function(study, rounding = TRUE, adam_meta = TRUE) {
  a <- study$planner$ard
  sp <- study$planner$spec$study
  if (inherits(sp, "tfl_study_spec")) {
    # (only a rounding the study sets: tflspec's own default is not a row)
    rnd <- if (rounding && !is.null(sp$options$rounding)) tflspec::tfl_study_rounding(sp)
    if (!is.null(rnd) && !"rounding" %in% a$study$key) {
      a$study <- rbind(a$study, data.frame(key = "rounding", value = rnd, stringsAsFactors = FALSE))
    }
    if (adam_meta) a$adam_meta <- tflspec::.adam_meta_used(sp)
  }
  structure(a, class = "tfl_ard_spec")
}

# The fingerprints of the outputs' ARD definitions that are "now", by output
# (a named list): for each the first is the current one (rounding and
# adam_meta counted, as tflspec's build has them); then those an ARD made by
# the app's programs has, which are the same definition: the one before
# rounding and adam_meta counted, and the one of a program that is handed
# the adam_meta but no rounding (none of them when it is the same
# fingerprint).  NA for one that cannot be worked out.  Kept by each report's
# own part of the definition (.ard_hashes()).
.ard_hash_variants <- function(study, ids) {
  h <- lapply(.ard_hash_readings(study, ids), .ard_hashes_as, ids = ids)
  out <- stats::setNames(lapply(ids, function(id) {
    x <- vapply(h, function(y) unname(y[[id]]), "")
    if (is.na(x[[1L]])) NA_character_ else unique(x)
  }), ids)
  # (one that cannot be worked out can make it so for all: each on its own then)
  k <- if (length(ids) > 1L) which(is.na(vapply(out, `[`, "", 1L)))
  out[k] <- lapply(ids[k], function(id) .ard_hash_variants(study, id)[[1L]])
  out
}

# The fingerprints made ahead, one report at a time (its code lists, then its
# fingerprints; a report with no ARD its code lists, last): the parts there
# are, and one of them made.  Asking for the parts makes nothing: the page
# answers from the first one on.  They are kept (.study_codelists(),
# .ard_hashes()): who asks for all of them later does not wait
.ard_hash_parts <- function(study) {
  ard <- .ard_report_ids(study$planner)
  lapply(union(ard, names(study$planner$spec$outputs)), function(id) {
    list(study = study, id = id, ard = id %in% ard)
  })
}
.ard_hash_part <- function(part) {
  .study_codelists(part$study$planner, part$id, alone = TRUE)
  if (part$ard) .ard_hash_variants(part$study, part$id)
}

# (the readings of the definition; the fingerprints of `ids` in one of them)
.ard_hash_readings <- function(study, ids) {
  cl <- .study_codelists(study$planner, ids)
  first <- .ard_fp_spec(study)
  same <- function(x) identical(unclass(x), unclass(first))
  vs <- c(list(first), Filter(Negate(same), list(.ard_fp_spec(study, rounding = FALSE),
                                                 .ard_fp_spec(study, FALSE, FALSE))))
  lapply(seq_along(vs), function(k) list(spec = unclass(vs[[k]]), dir = study$path, codelists = cl, tag = paste0("v", k)))
}
.ard_hashes_as <- function(r, ids) {
  tryCatch(.ard_hashes(r$spec, ids, r$dir, r$codelists, tag = r$tag),
           error = function(e) stats::setNames(rep(NA_character_, length(ids)), ids))
}

.ard_hash_accepted <- function(study, id) .ard_hash_variants(study, id)[[1L]]

# The fingerprint of an output's ARD definition as it is now
.ard_hash_now <- function(study, id) .ard_hash_accepted(study, id)[1L]

# The batch folder of the latest OK run of an output's ARD when that was made
# from the definition as it is now (its ard_status.csv row has the
# fingerprint) by the program and setup of now (.ard_made_other()), else NA:
# the design aids read its rows, read only, when the working ARD does not
# have them
.ard_run_current <- function(study, id, ok = .latest_ok(study, id, "ard"),
                             now = .ard_hash_accepted(study, id),
                             made = .ard_made_now(study, id, stats::setNames(list(now), id))) {
  pth <- ok$path[1L]
  if (is.na(pth)) return(NA_character_)
  rs <- .read_ard_status(study, root = pth)
  rs <- rs[rs$output_id == id, , drop = FALSE]
  if (!nrow(rs) || is.na(now[1L]) || !rs$definition[1L] %in% now ||
      .ard_made_other(study, id, rs[1L, ], made, pth)) NA_character_ else pth
}

# An output's ARD rows are there for the design aids to read: the working
# ARD's are made from the definition as it is now (`st`, ard_status()'s
# data frame), or the latest official run's are -- and nothing else they were
# made from has changed since (the data, the setup, the packages:
# R/ard_fresh.R), or its ARD is made again
.ard_rows_ready <- function(study, id, st) !is.na(.ard_rows_where(study, id, st))

# ... and where: "work" (the working ARD), the run's folder, or NA.  A
# working ARD with no record of what it was made from (its program run by
# hand before the official run, say) does not hide the run's
.ard_rows_where <- function(study, id, st) {
  if (identical(st$state[match(id, st$output_id)], "built") && .work_ard_same(study, id)) return("work")
  run <- .ard_run_current(study, id)
  if (!is.na(run) && .run_ard_same(study, id, run)) run else NA_character_
}

# The ARD a figure's preview reads (run_ard()'s list), by a table preview's
# rule (fetch_ard(), ard_preview_state()): the one the last preview made
# (`kept`: its id, its .ard_print() and its `ard`) while what it is made from
# is the same; else the study's rows of the report while they are the
# definition's as it is now -- the latest official run's, say; else made, in
# the R started ahead (`making`: called first, to say so)
.preview_ard <- function(study, id, kept = NULL, force = FALSE, making = NULL) {
  print <- .ard_print(study, id)
  # (one made here is kept in tflplanner's home, as a table's is: an app
  # started again reads it)
  file <- tryCatch(sub("[.]rds$", "_fig.rds", .meta_file(study, id)), error = function(e) NA_character_)
  if (!force && !(identical(kept$id, id) && identical(kept$print, print)) && isTRUE(file.exists(file))) {
    kept <- tryCatch(readRDS(file), error = function(e) NULL)
  }
  if (!force && identical(kept$id, id) && identical(kept$print, print) && !is.null(kept$ard)) return(kept)
  a <- NULL
  if (!force) {
    st <- tryCatch(.ard_status(study, only = id), error = function(e) NULL)
    if (!is.null(st) && isTRUE(tryCatch(.ard_rows_ready(study, id, st), error = function(e) FALSE))) {
      rows <- tryCatch(study_ard_rows(study, id), error = function(e) NULL)
      if (NROW(rows)) a <- list(ard = rows, seconds = 0)
    }
  }
  if (is.null(a)) {
    print <- .ard_print(study, id, own = TRUE)
    if (!force && identical(kept$id, id) && identical(kept$print, print) && !is.null(kept$ard)) return(kept)
    if (!is.null(making)) making()
    a <- c(.run_ard(study, id, warm = TRUE), list(id = id, print = print))
    if (!is.null(a$ard) && !is.na(file)) {
      dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
      tryCatch(saveRDS(a, file), error = function(e) NULL)
    }
    return(a)
  }
  c(a, list(id = id, print = print))
}

# An ARD file read once: every report asks for its rows as a study opens
# (the report list, the review, the figures), and the file is the same.
# Its path, time and size are the key: a program or a run writes a new
# file, and it is read again.  A file each: a report's own file of the
# working folder, a run's collected study ARD.
.ard_memo <- new.env(parent = emptyenv())
.read_study_ard <- function(f) {
  if (!file.exists(f)) return(NULL)
  i <- file.info(f)
  path <- normalizePath(f, "/")
  key <- paste(path, as.numeric(i$mtime), i$size)
  hit <- .ard_memo[[path]]
  if (!is.null(hit) && identical(hit$key, key)) return(hit$ard)
  a <- readRDS(f)
  .ard_memo[[path]] <- list(key = key, ard = a)
  a
}

# Is `root` the study's own folder (its working output), not a batch folder?
.is_study_root <- function(study, root) {
  identical(normalizePath(root, "/", FALSE), normalizePath(study$path, "/", FALSE))
}

# The reports' records (output/ard/report/<id>.csv) of a folder bound, a
# row each (NULL: none); a column one record has not is "" there, as
# collect_ard() binds them
.read_ard_records <- function(root) {
  fs <- list.files(file.path(root, "output", "ard", "report"), "[.]csv$", full.names = TRUE)
  parts <- Filter(Negate(is.null), lapply(fs, function(f)
    tryCatch(utils::read.csv(f, colClasses = "character"), error = function(e) NULL)))
  if (!length(parts)) return(NULL)
  cols <- unique(unlist(lapply(parts, names)))
  do.call(rbind, lapply(parts, function(p) {
    for (k in setdiff(cols, names(p))) p[[k]] <- rep("", nrow(p))
    p[cols]
  }))
}

.ard_status_empty <- function() {
  data.frame(output_id = character(), definition = character(),
             built = character(), rows = integer(),
             error = character(), setup = character(),
             company = character(), user = character(),
             stringsAsFactors = FALSE)
}

# What was built of each report's ARD: in the study's working folder, the
# reports' own records; in a batch folder (`root`), the study-wide table
# the run's collect_ard() wrote (output/ard/ard_status.csv)
.read_ard_status <- function(study, root = study$path) {
  empty <- .ard_status_empty()
  d <- if (.is_study_root(study, root)) .read_ard_records(root) else {
    f <- file.path(root, "output", "ard", "ard_status.csv")
    if (file.exists(f)) utils::read.csv(f, colClasses = "character")
  }
  if (is.null(d) || !nrow(d)) return(empty)
  for (c in names(empty)) if (!c %in% names(d)) d[[c]] <- NA_character_
  d$rows <- as.integer(d$rows)
  d[names(empty)]
}

# One output's state from its row of ard_status.csv (an NA row: none) and the
# definition's fingerprint now (`now`: the fingerprints that count as now,
# .ard_hash_accepted()), and what it would be made with now (`made`,
# .ard_made_now()); `root`: the folder the row is of
.ard_row_state <- function(study, r, now, made, root = study$path) {
  if (is.na(r$output_id)) "not built" else
    if (!is.na(r$error) && nzchar(r$error)) "error" else
      if (!r$definition %in% now ||
          .ard_made_other(study, r$output_id, r, made, root)) "outdated" else "built"
}

# One report's record (a one-row data frame with its output_id) into its
# own file, output/ard/report/<id>.csv: no other report's is read or
# written
.write_ard_record <- function(study, row) {
  f <- file.path(study$path, .report_ard_rel(row$output_id[1L], "csv"))
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(f, ".tmp")
  .write_csv_lf(row, tmp)
  .rename_retry(tmp, f)
}

# The analysis step's one mark of a report, from every ARD it can print
# now: the working one (`working`: its ard_status() state), the preview's
# (`preview`: ard_preview_state()) and the latest official run's (`run`:
# its .ard_status() state).  "built" when any was made from the definition
# as it is; else an error, else "outdated" when there is one at all.
# `preview` and `run` are read only when the ones before do not say "built"
.step_ard_state <- function(working, preview, run) {
  if (identical(working, "built") || identical(preview, "current") ||
      identical(run[1L], "built")) {
    return("built")
  }
  has <- c(working, run)
  if ("error" %in% has) return("error")
  if ("outdated" %in% has || identical(preview, "outdated")) return("outdated")
  working
}

#' Where each output's ARD stands
#'
#' For every output the ARD definition has analyses for: `built` (its rows
#' are in the study ARD, made from the definition as it is now), `outdated`
#' (made from an earlier definition, or by another program or setup than the
#' definition gives now: the study's copy of the series' methods, statistics
#' or functions has changed), `not built`, or
#' `error` (its last
#' update failed).  Many people may work on one study: the study ARD is
#' updated output by output ([update_study_ard()]), and a table is made
#' from whatever of it is there.
#'
#' There are two places to look.  `from = "working"` reads the study's
#' working ARD (`output/ard/`: what a preview or a hand run of a program
#' left), the design aids' view.  `from = "run"` reads the official runs
#' (`runs/`): each output's row is the `ard_status.csv` of the latest run
#' that made its ARD without error (`not built` where there is none), and
#' it is `error` when a later run's ARD program for it failed.  The
#' `outdated` / `built` test is the same.  (A report's ARD is its own file,
#' `output/ard/report/<id>.rds`, with its record `<id>.csv`; a run's
#' `ard_status.csv` is those records collected.)
#'
#' @param study An `rtfstudy`.
#' @param from `"working"` (the default) or `"run"`: where the ARD is read
#'   from, see Details.
#' @return A data frame: `output_id`, `analyses`, `state`, `rows`,
#'   `built`, `error`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' s <- create_sample_study(run = FALSE)
#' head(ard_status(s)[, c("output_id", "analyses", "state")], 3)  # not built yet
#' }
#' options(old)
#' @export
ard_status <- function(study, from = c("working", "run")) {
  .ard_status(study, match.arg(from))
}

# ard_status() for some of the reports (`only`: their ids; NULL, all): a
# preview or a figure asks where its one report's ARD stands, and the
# others' definitions are not hashed for it
.ard_status <- function(study, from = "working", only = NULL) {
  a <- study$planner$ard
  ids <- .ard_report_ids(study$planner)
  if (!is.null(only)) ids <- ids[ids %in% only]
  now_of <- .ard_hash_variants(study, ids)
  made <- .ard_made_now(study, ids, now_of)
  if (identical(from, "working")) {
    st <- .read_ard_status(study)
  } else {
    idx <- .run_index(study)
    ok <- .latest_ok(study, ids, "ard", idx)
    att <- .latest_attempt(study, ids, "ard", idx)
    seen <- list()
  }
  rows <- lapply(seq_along(ids), function(i) {
    id <- ids[i]
    failed <- FALSE
    root <- study$path
    if (identical(from, "working")) {
      r <- st[st$output_id == id, , drop = FALSE][1L, ]
    } else {
      pth <- ok$path[i]
      r <- if (is.na(pth)) .ard_status_empty()[1L, ] else {
        if (is.null(seen[[pth]])) seen[[pth]] <<- .read_ard_status(study, root = pth)
        root <- pth
        seen[[pth]][seen[[pth]]$output_id == id, , drop = FALSE][1L, ]
      }
      failed <- .attempt_failed(att[i, ], ok[i, ])
    }
    now <- now_of[[id]]
    # (a failure of what has changed since: to be made again, not an error)
    changed <- failed && length(.changed_since_attempt(study, id, att[i, ], id)) > 0L
    if (changed) failed <- FALSE
    state <- if (changed) "outdated" else if (failed) "error" else
      .ard_row_state(study, r, now, made, root)
    err <- if (changed) "" else if (failed) {
      if (!is.na(att$note[i]) && nzchar(att$note[i])) att$note[i] else "failed"
    } else if (is.na(r$error)) "" else r$error
    data.frame(output_id = id, analyses = sum(a$analyses$output_id %in% id),
               state = state, rows = r$rows, built = r$built,
               error = err, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, c(list(data.frame(
    output_id = character(), analyses = integer(), state = character(),
    rows = integer(), built = character(), error = character())), rows))
  rownames(out) <- NULL
  out
}
