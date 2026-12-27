# A figure's ARD (#293): where the statistics it prints come from.  The
# report row's `ard_source` says it, as it says `import:<file>` for a
# table whose ARD was made elsewhere:
#
#   blank             none: the figure reads its data only
#   own               its own analyses (step 2, as a table's), its own ARD
#                     program; the figure reads its rows of the study ARD
#   table:<id>        that table's rows of the study ARD (no ARD program
#                     of its own)
#   import:<file>     an ARD taken in (input/ard/)
#
# The program puts it in `ard` at the top of `# ---- data ----`; the
# report's items read it with the study helpers' ard_stats() /
# ard_value().

#' Where a figure's ARD comes from
#'
#' Sets the figure's report row `ard_source`: its own analyses (`"own"`), a
#' table's ARD (`"table:<output_id>"`), or none (`NULL`).  An ARD taken in
#' is [use_imported_ard()].  The figure's program then reads that ARD as
#' `ard`, for the items of the report that print its numbers.
#'
#' @param x A `tflplanner`.
#' @param output_id The figure.
#' @param source `"own"`, `"table:<output_id>"` (a table of the study), or
#'   `NULL`.
#' @return `x`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: the sample study and its data)
#' s <- create_sample_study(run = FALSE)
#' # the figure reads the ARD of a table of the study
#' p <- set_fig_ard_source(s$planner, "14.2.1", "table:14.1.1")
#' p$sheets$report[which(p$sheets$report$output_id == "14.2.1"),
#'                 c("output_id", "ard_source")]
#' }
#' options(old)
#' @export
set_fig_ard_source <- function(x, output_id, source = NULL) {
  if (!is.null(source)) {
    source <- trimws(source)
    if (startsWith(source, "table:")) {
      tb <- sub("^table:", "", source)
      if (!.is_table(x, tb)) {
        stop(sprintf("%s is not a table of the study.", tb), call. = FALSE)
      }
    } else if (!identical(source, "own")) {
      stop("The source is \"own\", \"table:<output_id>\", or NULL.", call. = FALSE)
    }
  }
  r <- x$sheets$report
  if (!"ard_source" %in% names(r)) r$ard_source <- NA_character_
  i <- which(!is.na(r$output_id) & r$output_id == output_id)
  if (!length(i)) {
    r[nrow(r) + 1L, ] <- NA
    i <- nrow(r)
    r$output_id[i] <- output_id
  }
  r$ard_source[i] <- if (is.null(source)) NA_character_ else source
  x$sheets$report <- r
  x
}


# a table of the study (report_info() of an id the study does not have is
# the default row's: a table)
.is_table <- function(x, id) {
  id %in% output_ids(x) && identical(report_info(x, id)$type, "table")
}

# A figure's ARD source: kind (none, own, table, import) and its report
# (own: the figure; table: the table) or file (import)
.fig_ard_source <- function(x, output_id) {
  src <- if (!is.null(x$sheets$report)) .resolve_row(x, "report", output_id)$ard_source
  src <- if (is.null(src) || is.na(src) || !nzchar(trimws(src))) "" else trimws(src)
  if (identical(src, "own")) return(list(kind = "own", id = output_id))
  if (startsWith(src, "table:")) return(list(kind = "table", id = sub("^table:", "", src)))
  if (startsWith(src, "import:")) return(list(kind = "import", file = sub("^import:", "", src)))
  # a template figure with analyses of its own (forest_hr): the ARD it
  # makes, though its report row says nothing (derived here, not saved)
  # (a report drawn by a content function's card too, `- forest_hr: {...}`)
  if ((!is.null(.tpl_of(x, output_id)) || !is.null(.fig_card_name(.fig_list(x, output_id)))) &&
      .makes_ard(x, output_id)) {
    return(list(kind = "own", id = output_id))
  }
  list(kind = "none")
}

# The content function card of a figure's design (`- km_curves: {...}`,
# `- forest_hr: {...}`, tflspec's figure content functions): its function's
# name, else NULL
.fig_card_name <- function(design) {
  for (it in design$content %||% list()) {
    fn <- if (!is.list(it)) NULL else if (!is.null(it$fn)) it$fn else if (length(it) == 1L) names(it)
    if (length(fn) == 1L && fn %in% .fig_content_fn_names) return(fn)
  }
  NULL
}
.fig_content_fn_names <- c("km_curves", "forest_hr")

# The lines of a figure's program that put its ARD in `ard` (none without a
# source)
.fig_ard_lines <- function(x, output_id) {
  src <- .fig_ard_source(x, output_id)
  switch(src$kind,
    none = NULL,
    own = , table = {
      prog <- file.path(study_layout()[["programs_ard"]], .ard_prog_name(src$id))
      id <- encodeString(src$id, quote = "\"")
      c(if (src$kind == "own") sprintf("# this figure's ARD (its own file, made by %s)", prog)
        else sprintf("# the ARD of %s (its own file, made by %s)", src$id, prog),
        sprintf("ard <- read_ard(%s)", id),
        "# (the definition it was made from: the report records it, #293)",
        sprintf("ard_built <- ard_fingerprint(%s)", id),
        "")
    },
    import = {
      p <- .path_lit(file.path(study_layout()[["ard_import"]], src$file))
      id <- encodeString(output_id, quote = "\"")
      c(sprintf("# this figure's ARD, made elsewhere and taken in (%s)",
                file.path("input", "ard", src$file)),
        sprintf("ard <- tflspec::tfl_read_ard(%s)", p),
        sprintf("if (\"output_id\" %%in%% names(ard)) ard <- ard[ard$output_id == %s, , drop = FALSE]", id),
        "")
    })
}

# The reports whose ARD a figure reads: the official run's decision
# (.batch_reads_one(), R/batch.R -- its own analyses, or its ARD source's
# report), whether or not its code uses it; character() for none (no ARD, or
# one taken in: no definition to follow), and for a report that is not a
# figure (`tables = TRUE`: a table's own ARD too).  run_study() makes these
# ARDs, and a report is outdated when one is, as the run that made it had it
.fig_ard_reads <- function(x, output_id, tables = FALSE, makes = .ard_report_ids(x)) {
  type <- report_info(x, output_id)$type
  if (!identical(type, "figure") && !(tables && identical(type, "table"))) return(character())
  r <- .batch_reads_one(x, output_id, makes)
  if (is.null(r)) return(character())
  unique(r$reads[!is.na(r$reads)])
}

# whether an analysis item of a figure's report (a model or a value, made by
# its code) reads `ard`
.fig_objects_read_ard <- function(x, output_id) {
  an <- x$spec$outputs[[output_id]]$ard$analyses %||% list()
  any(vapply(an, function(a) is.list(a) && isTRUE(a$type %in% c("model", "value")) &&
               any(grepl("\\bard\\b", as.character(a$code %||% ""))), NA))
}

# The figures printing an ARD's numbers that are to be made again because
# of that ARD (#293): "ard:<id>" when the ARD is not made from its
# definition now (not made, an error, another definition or study setup),
# or the figure was made from another definition than the one now; "" for
# the others.  Read from the ARDs' records and report_status.csv, the
# fingerprint worked out once a table: for study_status() and the report
# list's lighter state alike.
#
# `roots`: a named vector, output id to the folder to read (a batch folder:
# a figure's own run); each figure's two files are then read there, and a
# figure with no folder (NA, not in it) is left "".  NULL: the study's
# working files, as the builder and the figure preview read them.
.fig_ard_why <- function(study, ids, roots = NULL) {
  p <- study$planner
  out <- stats::setNames(rep("", length(ids)), ids)
  # (with the run folders: a table too -- its RTF is of the ARD that run made;
  # the working files judge a figure only)
  # (what is the same for every report is worked out once)
  makes <- tryCatch(.ard_report_ids(p), error = function(e) character())
  need <- lapply(ids, function(id) tryCatch(.fig_ard_reads(p, id, !is.null(roots), makes),
                                            error = function(e) character()))
  is_table <- vapply(ids, function(id) !is.null(roots) && identical(report_info(p, id)$type, "table"), NA)
  if (!length(unlist(need))) return(out)
  where <- if (is.null(roots)) rep(study$path, length(ids)) else
    unname(roots[ids])
  now_of <- .ard_hash_variants(study, unique(unlist(need)))
  # (one that cannot be worked out can make it so for all: each on its own then)
  now_of <- lapply(stats::setNames(nm = names(now_of)), function(tb) {
    if (anyNA(now_of[[tb]])) .ard_hash_accepted(study, tb) else now_of[[tb]]
  })
  setup <- .study_setup_hash(study$path)
  for (rt in unique(stats::na.omit(where))) {
    in_rt <- which(where %in% rt)
    st <- .read_ard_status(study, root = rt)
    from <- .report_ard_recorded(rt, ids)
    for (tb in unique(unlist(need[in_rt]))) {
      now <- now_of[[tb]]
      r <- st[st$output_id == tb, , drop = FALSE]
      made <- nrow(r) > 0L && (is.na(r$error[1L]) || !nzchar(r$error[1L])) &&
        r$definition[1L] %in% now &&
        !isTRUE(.setup_changed(.ard_recorded_setup(r[1L, , drop = FALSE]), study$path, setup))
      k <- in_rt[vapply(need[in_rt], function(n) tb %in% n, NA)]
      # (a table whose run folder has no row of its ARD -- a run of the
      # reports alone: that run did not make it -- or whose row is an error
      # -- study_status() says "error" with the ARD's log -- is not judged
      # here)
      if (nrow(r) == 0L || (!is.na(r$error[1L]) && nzchar(r$error[1L]))) k <- k[!is_table[k]]
      stale <- rep(!made, length(k)) | (!is.na(from[k]) & nzchar(from[k]) & !(from[k] %in% now))
      k <- k[stale]
      # (the first of its ARDs that is outdated names it)
      k <- k[!nzchar(out[k])]
      out[k] <- paste0("ard:", tb)
    }
  }
  out
}

# The rows a figure's ARD has now (its source's; NULL when there is none
# or it is not made yet): for the preview and the checks
.fig_ard_rows <- function(study, output_id, x = study$planner) {
  src <- .fig_ard_source(x, output_id)
  switch(src$kind,
    none = NULL,
    own = , table = tryCatch(study_ard_rows(study, src$id), error = function(e) NULL),
    import = {
      p <- file.path(.import_dir(study), src$file)
      if (!file.exists(p)) return(NULL)
      a <- tflspec::tfl_read_ard(p)
      if ("output_id" %in% names(a)) a[a$output_id %in% output_id, , drop = FALSE] else a
    })
}

# The figures whose ARD is a table's: their ids, by the table's
.figs_reading_table <- function(x, table_id) {
  r <- x$sheets$report
  if (is.null(r) || !"ard_source" %in% names(r)) return(character())
  k <- !is.na(r$output_id) & !is.na(r$ard_source) &
    r$ard_source == paste0("table:", table_id)
  r$output_id[k]
}

# A table renamed: the figures reading its ARD read it under its new id
.rename_fig_ard_refs <- function(x, from, to) {
  r <- x$sheets$report
  if (is.null(r) || !"ard_source" %in% names(r)) return(x)
  k <- !is.na(r$ard_source) & r$ard_source == paste0("table:", from)
  r$ard_source[k] <- paste0("table:", to)
  x$sheets$report <- r
  x
}

# A figure's ARD problems, for the study review and the figure's preview:
# its source, a table that is not one (F04).  `rule` (the review's), and
# each problem's sentence (`template`) and values (`args`), for a
# translation
.fig_ard_problems <- function(study, output_id) {
  rows <- list()
  add <- function(p, f, rule, tpl, args = character(), sev = "error") {
    rows[[length(rows) + 1L]] <<- list(
      part = p, field = f, problem = do.call(sprintf, c(list(tr(tpl)), as.list(args))),
      severity = sev, rule = rule, template = tpl, args = as.character(args))
  }
  done <- function() {
    col <- function(nm) vapply(rows, function(r) as.character(r[[nm]]), "")
    out <- data.frame(part = col("part"), field = col("field"), problem = col("problem"),
                      severity = col("severity"), rule = col("rule"),
                      template = col("template"), stringsAsFactors = FALSE)
    out$args <- lapply(rows, `[[`, "args")
    out
  }
  x <- study$planner
  src <- .fig_ard_source(x, output_id)
  if (src$kind == "table" && !.is_table(x, src$id)) {
    add("ard", "ard_source", "F04",
        if (src$id %in% output_ids(x)) "%s is not a table of the study"
        else "%s is not a table of the study (deleted, or renamed by hand)", src$id)
  }
  done()
}
