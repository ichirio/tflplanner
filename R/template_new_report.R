# A new report of a template, written into the study's spec, and the form of a
# report SPEC: every argument of its template, or only those it changes
# (tflspec::tfl_report_params(); canon 2026-12-17).

# A new report of a template (the Add dialog's, add_output()'s): `template`
# its name and arguments, `params` how many of them are written ("full" /
# "minimal", NULL: the app's setting); `sample`: a full one shows the
# template's sample values (not the dialog's: its fields start with them, and
# one the user empties stays empty)
.new_template_output <- function(id, kind, template, study, label = NA_character_, data = NULL,
                                 params = NULL, sample = TRUE) {
  o <- tflspec::tfl_output(id, kind, label = label, template = template, data = data, study = study)
  tflspec::tfl_report_params(o, study, params = params %||% .report_params(), sample = sample)
}

# ... added to the spec with its analysis set (`population`, NA: the one its
# template's default is), written where the report's set lives, never in
# `common:` (A2-T); a set the report has already is not written again
.spec_add_template <- function(p, o, label = NA_character_, section = NA_character_,
                               population = NA_character_) {
  own <- tryCatch(tflspec::tfl_report_set(o, p$spec$study), error = function(e) NA_character_)
  pop <- if (.is_blank(population)) own else population
  # (the set in the report's file first, then the report added once: its
  # view is made from a whole report, never from one whose template still
  # lacks its set -- that half-made view warned of a TOC set and template
  # arguments "not kept", #1203 G7)
  if (!.is_blank(pop) && !identical(pop, own)) o <- .o_write_set(o, pop, p$spec$study)
  .spec_add_output(p, o, label = label, section = section,
                   population = if (.is_blank(pop)) NA_character_ else pop)
}

#' Write all of a template report's arguments, or only those it changes
#'
#' Converts the report's SPEC between its two forms: `"full"` writes every
#' argument of its template with its value, `"minimal"` the required ones, the
#' source dataset and those that differ from the template's defaults.  The
#' report's output stays the same ([tflspec::tfl_report_params()]).
#'
#' @param x A `tflplanner`.
#' @param output_id The report; one that uses no template is left as it is.
#' @param params `"full"` or `"minimal"`.
#' @return The `tflplanner`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: the sample study and its data)
#' s <- create_sample_study(run = FALSE)
#' p <- set_report_params(s$planner, "14.1.2", "full")
#' }
#' options(old)
#' @export
set_report_params <- function(x, output_id, params = c("full", "minimal")) {
  params <- match.arg(params)
  if (is.null(x$spec$outputs[[output_id]])) {
    stop("No report '", output_id, "' in the study's spec.", call. = FALSE)
  }
  if (is.null(.tpl_of(x, output_id))) return(x)
  x <- .spec_in_step(x)
  o <- x$spec$outputs[[output_id]]
  o2 <- tflspec::tfl_report_params(o, x$spec$study, params = params)
  if (identical(o2, o)) x else .spec_set_output(x, output_id, o2)
}

# The planner with the edits of its view in its spec: to read a report from
# before it is written again
.spec_in_step <- function(p) {
  p <- .spec_ensure(p)
  p <- .spec_sync(p, p$spec$meta)
  attr(p, "changed") <- NULL
  p
}

# Is a report's SPEC written in full?  It writes most of what the minimal form
# leaves out: a line or two missing (its set cleared, an argument new in the
# template) is still a full one, whose next edit writes them
.report_is_full <- function(p, output_id) {
  if (is.null(.tpl_of(p, output_id))) return(FALSE)
  o <- p$spec$outputs[[output_id]]
  args <- function(form) names(tflspec::tfl_report_params(o, p$spec$study, params = form)$template$args)
  tryCatch({
    more <- setdiff(args("full"), args("minimal"))
    2L * sum(more %in% names(.tpl_of(p, output_id)$args)) > length(more)
  }, error = function(e) FALSE)
}

# Has a template's report the two forms?  (a template of a series: the
# built-in ones are written as they are given)
.tpl_has_forms <- function(name) tflspec::.tpl_is_file_name(name)

# New reports written straight into the spec: their lines in spec/toc.yml
# (in the list's natural order, .natural_slot(), or `at = "end"`) and their own
# files, the view's rows made from them alone -- not add_output() and the
# bridge over every report (#440: some 15 s for a study of 17 reports).
# `outputs` tfl_outputs; `given`, by id, the toc line's keys (label, section,
# population, file, program, datasets) the report has.  One change of the
# TOC for all of them.
# `tick(i, n)`, when given, is told after each report's file is made (the
# screen's count while a long TOC is taken in)
.spec_add_outputs <- function(p, outputs, given = list(), at = c("natural", "end"), tick = NULL) {
  at <- match.arg(at)
  p <- .spec_in_step(p)
  ids <- vapply(outputs, function(o) o$id, "")
  if (anyDuplicated(ids)) stop("The report ID ", ids[anyDuplicated(ids)], " is there twice.", call. = FALSE)
  for (id in ids) .check_id_free(p, id)
  e <- .toc_entries(p)
  for (o in outputs) {
    keys <- Filter(function(v) length(v) && !all(is.na(v)) && !identical(v, ""), given[[o$id]])
    entry <- c(list(id = o$id, kind = o$kind), keys)
    if (identical(at, "end") && is.null(e[[o$id]])) e[[o$id]] <- entry else e <- .toc_entry_in(e, entry)
  }
  p <- .spec_set_toc(p, e)
  for (i in seq_along(outputs)) {
    p <- .spec_set_output(p, outputs[[i]]$id, outputs[[i]])
    if (!is.null(tick)) tick(i, length(outputs))
  }
  .list_from_toc(p)
}
.spec_add_output <- function(p, output, label = NA_character_, section = NA_character_,
                             population = NA_character_) {
  .spec_add_outputs(p, list(output), stats::setNames(
    list(list(label = label, section = section, population = population)), output$id))
}

# A report that adds processing of its own, as a new one is: its kind's page and
# look, of the study's series
.new_code_output <- function(p, id, kind) {
  ser <- .planner_series(p)$series
  nm <- switch(kind, table = c("page_standard", "style_table"), figure = c("page_standard", "style_figure"),
               "page_standard")
  tflspec::tfl_output(id, kind, template = list(name = paste0(ser, "/", nm)))
}

# A report's analysis set in its spec/toc.yml line too (the TOC and the
# header's <OUTPUT_POPULATION> read it): NA, none -- the line's taken out
.spec_set_toc_population <- function(p, output_id, population = NA_character_) {
  if (!output_id %in% names(.toc_entries(p))) return(p)
  has <- length(population) && !is.na(population[1L]) && nzchar(population[1L])
  .toc_key_put(p, list(population = stats::setNames(list(if (has) population[1L]), output_id)))
}
