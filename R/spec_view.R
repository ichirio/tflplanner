# The view of a study read from its files, made report by report
#
# The sheets every screen reads (R/spec_model.R) are a view of the spec, and
# each row of it is one report's, or the study's own.  A report's rows say
# nothing of another report: they are made from its own file, its entry of
# the list of reports (spec/toc.yml), and what every report is made with (the
# study's settings, its copy of the series, its own functions, the options).
# So a study read again after a few of its reports were written -- the AI's
# drafts copied into it -- needs the rows of those reports only: each
# report's rows are kept, in this R session, by all they are made from, and
# the view is put together from them.  A report whose file, list entry or
# study differs in anything is read; nothing is told from a file's time or
# from what the app believes it wrote.
#
# .planner_of_reports() is .planner_from_spec() of the same study and
# reports, the same to the last cell (test-spec-view.R).

.view_kept <- new.env(parent = emptyenv())
.view_kept$rows <- new.env(parent = emptyenv())
# (the kept rows are dropped whole past this many reports)
.view_kept_max <- 2000L

# The view of the reports `outputs` (.spec_load()'s) of the study in the folder
# `root`
.planner_of_reports <- function(study, outputs, root) {
  whole <- function() .planner_from_spec(study, outputs)
  if (length(outputs) < 2L || !inherits(study, "tfl_study_spec")) return(whole())
  sig <- .ai_study_sig(root, but = tflspec::.study_path("toc"))
  if (is.na(sig)) return(whole())
  toc <- study$toc$outputs %||% list()
  toc_ids <- vapply(toc, function(e) {
    if (is.list(e)) as.character(e$id %||% NA)[1L] else NA_character_
  }, "")
  # (what the reports share, without the list's entries and the folder)
  base <- study
  base$toc$outputs <- NULL
  base$dir <- NULL
  base <- rlang::hash(list(sig, base))
  # the list's order, then the rest
  ids <- vapply(outputs, function(o) o$id, "")
  ord <- order(match(ids, toc_ids, nomatch = length(toc_ids) + 1L), seq_along(ids))
  # (a warning or an error of a part: all are read together, which says each
  # once and in tflspec's own order)
  no <- function(e) NULL
  p <- tryCatch({
    one <- lapply(outputs[ord], function(o) {
      # (every entry of its id: the first is its list row, the last its place)
      key <- rlang::hash(list(base, o, toc[toc_ids %in% o$id]))
      .view_keep(key, function() .planner_from_spec(study, stats::setNames(list(o), o$id)))
    })
    own <- .view_keep(rlang::hash(list(base, "study")), function() .planner_from_spec(study, list()))
    .join_views(own, stats::setNames(one, ids[ord]))
  }, warning = no, error = no)
  p %||% whole()
}

# The rows `make()` makes, kept by `key`
.view_keep <- function(key, make) {
  hit <- .view_kept$rows[[key]]
  if (!is.null(hit)) return(hit)
  value <- make()
  if (length(.view_kept$rows) >= .view_kept_max) .view_kept$rows <- new.env(parent = emptyenv())
  assign(key, value, envir = .view_kept$rows)
  value
}

# The study's own view (`own`, of no report) and each report's (`one`, by
# id, in the list's order) as the one view tflspec makes of them together.
# NULL when the order of its rows cannot be told from the reports' alone.
.join_views <- function(own, one) {
  late <- .late_table_rows(one)
  if (is.null(late)) return(NULL)
  bind <- function(get, first = TRUE, order = names(one)) {
    mine <- get(own)
    d <- lapply(one[order], function(v) {
      x <- get(v)
      if (is.null(x)) return(NULL)
      # (the study's own rows, each part has: those of `own`)
      x[!is.na(x$output_id) & !startsWith(x$output_id, "@"), , drop = FALSE]
    })
    .bind_rows_text(if (first) c(list(mine), d) else c(d, list(mine)))
  }
  p <- own
  # (the study's row of the report sheet comes after the reports', and a
  # table with no row of its own till the end, .late_table_rows(), last)
  for (s in names(p$sheets)) {
    p$sheets[[s]] <- bind(function(v) v$sheets[[s]], first = !identical(s, "report"),
                          order = if (identical(s, "tables")) c(setdiff(names(one), late), late)
                                  else names(one))
  }
  for (s in names(p$ard)) {
    if ("output_id" %in% names(p$ard[[s]])) p$ard[[s]] <- bind(function(v) v$ard[[s]])
  }
  for (s in names(p$lf)) p$lf[[s]] <- bind(function(v) v$lf[[s]])
  p$outputs <- bind(function(v) v$outputs)
  for (id in names(one)) {
    d <- one[[id]]$fig_designs[[id]]
    if (!is.null(d)) p$fig_designs[[id]] <- d
  }
  # (what the sheets cannot hold: the reports' notes, then the study's)
  nc <- lapply(one, function(v) {
    x <- attr(v, "not_converted")
    x[!is.na(x$output), , drop = FALSE]
  })
  attr(p, "not_converted") <- .bind_rows_text(c(nc, list(attr(own, "not_converted"))))
  p
}

# The tables whose row of the tables sheet tflspec adds after every other
# table's, as their items give none: the ones with a note, then the others,
# by id.  NULL when several have no note: their order is made from more than
# the row says.
.late_table_rows <- function(one) {
  said <- c("output_id", "note", "overall_label", "stack", "stack_sep", "stack_nest", "content_more")
  note <- vapply(one, function(v) {
    d <- v$sheets$tables
    d <- d[!is.na(d$output_id), , drop = FALSE]
    if (nrow(d) != 1L || !all(is.na(d[setdiff(names(d), said)]))) return(NA)
    "note" %in% names(d) && !is.na(d$note)
  }, NA)
  if (sum(!note, na.rm = TRUE) > 1L) return(NULL)
  c(names(one)[note %in% TRUE], names(one)[note %in% FALSE])
}

# Data frames of text put one under the other: the first's columns, then the
# others' as they come (a column a frame has not is blank there)
.bind_rows_text <- function(d) {
  d <- Filter(Negate(is.null), unname(d))
  cols <- unique(unlist(lapply(d, names)))
  n <- vapply(d, nrow, 0L)
  out <- lapply(cols, function(cn) {
    unlist(lapply(seq_along(d), function(i) d[[i]][[cn]] %||% rep(NA_character_, n[i])), use.names = FALSE)
  })
  structure(stats::setNames(out, cols), row.names = .set_row_names(sum(n)), class = "data.frame")
}
