# The report list on the study's own SPEC (tflplanner#1513): a report copied,
# renamed or deleted is its file and its entry of spec/toc.yml, the list's
# order the entries' order, a report set its reports' `sets:`.  Each writer
# changes the SPEC and .list_from_toc() makes the list's rows from it.

# The TOC's entries by their reports' ids; a report whose file the TOC does
# not name has one too, at the end, where the list has it
.toc_entries <- function(p) {
  e <- p$spec$study$toc$outputs %||% list()
  e <- stats::setNames(e, .toc_ids(e))
  for (id in setdiff(names(p$spec$outputs), names(e))) e[[id]] <- list(id = id, kind = p$spec$outputs[[id]]$kind)
  e
}
# The entries `e` with a report's new one: at its id's place, or, the TOC
# planning that id already, its keys in the planned entry
.toc_entry_in <- function(e, entry) {
  id <- entry$id
  if (is.null(e[[id]])) return(append(e, stats::setNames(list(entry), id), after = .natural_slot(names(e), id) - 1L))
  for (k in names(entry)) e[[id]] <- .put_key(e[[id]], k, entry[[k]], .toc_entry_order)
  e
}
.toc_entry_order <- c("id", "kind", "label", "section", "population", "sets", "datasets")

# The TOC with these entries, in the SPEC, in its file (the lines of what
# changed alone; `renamed`, c(<old id> = <new id>), keeps its entry's), and in
# the list
.spec_set_toc <- function(p, entries, renamed = NULL) {
  was <- .toc_entries(p)
  toc <- p$spec$study$toc %||% list()
  toc$outputs <- unname(entries)
  p$spec <- .spec_put_toc(p$spec, toc, renamed)
  .list_from_toc(p, was)
}

# The list's rows and order from the TOC, whose entries were `was`: the
# columns of an entry's changed keys, in the view and in the base alike
.list_from_toc <- function(p, was = .toc_entries(p)) {
  now <- .toc_entries(p)
  cols <- c(label = "description", section = "section", population = "population", sets = "batches", datasets = "datasets")
  put <- function(d) {
    for (id in intersect(names(now), d$output_id)) {
      if (identical(now[[id]], was[[id]])) next
      for (k in names(cols)) {
        v <- unlist(now[[id]][[k]])
        if (identical(v, unlist(was[[id]][[k]])) || is.null(d[[cols[[k]]]])) next
        d[[cols[[k]]]][match(id, d$output_id)] <- if (length(v)) paste(v, collapse = " | ") else NA_character_
      }
    }
    d <- d[order(match(d$output_id, names(now), nomatch = length(now) + 1L), seq_len(nrow(d))), , drop = FALSE]
    rownames(d) <- NULL
    d
  }
  p$outputs <- put(p$outputs)
  if (!is.null(p$spec$base)) p$spec$base$outputs <- put(p$spec$base$outputs)
  p
}

# A key of some reports' entries: `values` by their ids (NULL: taken out)
.set_toc_key <- function(p, key, values) {
  .toc_key_put(.spec_in_step(p), key, values)
}
# (in a planner whose SPEC is in step for these reports)
.toc_key_put <- function(p, key, values) {
  e <- .toc_entries(p)
  for (id in names(values)) {
    if (is.null(e[[id]])) stop("No report '", id, "' in the study's TOC.", call. = FALSE)
    e[[id]] <- .put_key(e[[id]], key, values[[id]], .toc_entry_order)
  }
  if (identical(e, .toc_entries(p))) p else .spec_set_toc(p, e)
}

# The list in the order `ids`; an entry of the TOC with no SPEC yet stays
# after the one it follows
.set_list_order <- function(p, ids) {
  p <- .spec_in_step(p)
  e <- .toc_entries(p)
  known <- intersect(p$outputs$output_id, names(e))
  toc <- .toc_take(list(outputs = e), list(outputs = e[known]), list(outputs = e[intersect(ids, known)]))
  .spec_set_toc(p, toc$outputs)
}

# A report of the study to copy, rename or delete: the planner in step, its
# object, its file's lines
.report_of_file <- function(p, id) {
  p <- .spec_in_step(p)
  o <- p$spec$outputs[[id]]
  if (is.null(o)) stop("No report '", id, "'.", call. = FALSE)
  list(p = p, output = o, text = p$spec$text[[p$spec$where[[id]]]])
}

# That report written under the id `to`, with its file's own lines (its
# comments and layout) where they read as the same report
.put_report_as <- function(p, output, lines, to) {
  output$id <- to
  p <- .spec_set_output(p, to, output)
  rel <- p$spec$where[[to]]
  at <- grep("^id:", lines)
  if (length(at) == 1L) {
    lines[at] <- grep("^id:", p$spec$text[[rel]], value = TRUE)[1L]
    f <- tempfile("tflplanner-output", fileext = ".yml")
    on.exit(unlink(f), add = TRUE)
    writeLines(enc2utf8(lines), f, useBytes = TRUE)
    if (identical(tflspec::tfl_read_output(f), p$spec$outputs[[to]])) p$spec$text[[rel]] <- lines
  }
  .list_from_toc(p)
}

#' @rdname add_output
#' @export
copy_output <- function(x, from, to) {
  to <- .check_id(to)
  if (!from %in% output_ids(x)) stop("No report '", from, "'.", call. = FALSE)
  .check_id_free(x, to)
  r <- .report_of_file(x, from)
  e <- .toc_entries(r$p)
  # (a program or a file of its own name would be written by both)
  own <- e[[from]][setdiff(names(e[[from]]), c("sets", "program", "file"))]
  own$id <- to
  p <- .spec_set_toc(r$p, .toc_entry_in(e, own))
  .kept_follow(.put_report_as(p, r$output, r$text, to), from, to, copy = TRUE)
}

#' @rdname add_output
#' @export
rename_output <- function(x, from, to) {
  to <- .check_id(to)
  if (identical(from, to)) return(x)
  # (the same report in other letters is allowed: its own case changed)
  .check_id_free(x, to, except = from)
  r <- .report_of_file(x, from)
  e <- .toc_entries(r$p)
  own <- e[[from]]
  own$id <- to
  # (an id the TOC plans already: into the planned entry)
  planned <- !is.null(e[[to]])
  if (planned) e <- .toc_entry_in(e[names(e) != from], own) else e[[from]] <- own
  origin <- r$p$spec$origin
  p <- .spec_set_toc(.spec_set_output(r$p, from, NULL), e, renamed = if (!planned) stats::setNames(to, from))
  p <- .put_report_as(p, r$output, r$text, to)
  # (it is still the report of the study as saved that it was, if it was one)
  if (from %in% names(origin)) names(origin)[names(origin) == from] <- to
  p$spec$origin <- origin
  .kept_follow(.ard_source_to(p, from, to), from, to)
}

# The figures that read the ARD of the table `from`: of `to`
.ard_source_to <- function(p, from, to) {
  for (id in names(p$spec$outputs)) {
    o <- p$spec$outputs[[id]]
    if (!identical(o$page$report$ard_source, paste0("table:", from))) next
    o$page$report$ard_source <- paste0("table:", to)
    p <- .spec_set_output(p, id, o, page_only = TRUE)
  }
  p
}

# The reports renamed since the study was saved, c(<saved id> = <id now>).
# p$spec$origin, c(<id now> = <saved id>), says which report of the study as saved
# each one is: all of them when the files were read or written
# (.saved_origin()), one deleted is out of it (.spec_set_output()), a new one is
# not in it, and rename_output() changes its name there
.renames <- function(p) {
  o <- p$spec$origin
  o <- o[names(o) != o & names(o) %in% names(p$spec$outputs)]
  if (length(o)) stats::setNames(names(o), o)
}
.saved_origin <- function(outputs) stats::setNames(nm = names(outputs))

# A planner some reports of another state were put into (.put_units()), with the
# renames (`renamed`: .renames()) as they are in it: one whose report is there
# is kept, one whose report is named as before is not; the figures that read
# the table follow
.carry_renames <- function(p, renamed) {
  for (from in names(renamed)) {
    to <- renamed[[from]]
    there <- c(from, to) %in% names(p$spec$outputs)
    if (identical(there, c(FALSE, TRUE))) p <- .ard_source_to(p, from, to)
    if (identical(there, c(TRUE, FALSE))) p <- .ard_source_to(p, to, from)
  }
  kept <- renamed[renamed %in% names(p$spec$outputs)]
  o <- p$spec$origin
  p$spec$origin <- c(o[!o %in% names(kept) & !names(o) %in% kept], stats::setNames(names(kept), kept))
  p
}

#' @rdname add_output
#' @export
remove_output <- function(x, output_id) {
  p <- .spec_in_step(x)
  if (!is.null(p$spec$outputs[[output_id]])) p <- .spec_set_output(p, output_id, NULL)
  e <- .toc_entries(p)
  .kept_follow(.spec_set_toc(p, e[names(e) != output_id]), output_id)
}

# How a report (its object) is made, as the list says it (HTML): its template --
# of any level, page_standard as another -- and the processing it adds
.report_how <- function(o, t = identity) {
  # (a data row of its set alone is the report's set, no processing)
  rows <- Filter(function(a) length(setdiff(names(a), c("id", "population"))), .o_data_items(o))
  adds <- length(o$content) || length(rows) || length(o$ard$analyses)
  # (the styles picked with it left out: the template is what it is made by)
  name <- gsub("[+]style_[^+]*", "", c(as.character(o$template$name), "")[[1L]])
  paste0(htmltools::htmlEscape(paste0(t("Template"), ": ", name)),
         if (adds) paste0("<span class=\"text-nowrap\">", htmltools::htmlEscape(t(" + processing")), "</span>"))
}
