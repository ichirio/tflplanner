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

# ... added to the spec with its analysis set (`population`, NA: the one the
# TOC plans for its id, else its template's default), written where the report's set lives, never in
# `common:` (A2-T); a set the report has already is not written again
.spec_add_template <- function(p, o, label = NA_character_, section = NA_character_,
                               population = NA_character_) {
  own <- tryCatch(tflspec::tfl_report_set(o, p$spec$study), error = function(e) NA_character_)
  # safe: only which populations there are is read
  planned <- intersect(.toc_entries(p)[[o$id]]$population, .study_rows(p, "populations")$population_id)
  pop <- if (!.is_blank(population)) population else if (length(planned)) planned else own
  # (the set in the report's file first, then the report added once: its
  # view is made from a whole report, never from one whose template still
  # lacks its set -- that half-made view warned of a TOC set and template
  # arguments "not kept", #1203 G7)
  if (!.is_blank(pop) && !identical(pop, own)) o <- .o_write_set(o, pop, p$spec$study)
  .spec_add_output(p, o, label = label, section = section,
                   population = if (.is_blank(pop)) NA_character_ else pop)
}

# What a report's template is changed from (2-4-8): its template, or -- a report
# of style templates only, as the TOC brings them (2-4-8-2) -- no name and no
# arguments.  NULL: a report whose template is not chosen here
.tpl_from <- function(p, output_id) {
  tp <- .tpl_of(p, output_id)
  o <- p$spec$outputs[[output_id]]
  if (!is.null(tp) || is.null(o) || .names_template(o, p$spec$study$dir)) return(tp)
  list(name = NULL, args = list())
}

# The report without the rows its TOC's import wrote: those that carry its
# analysis set, and a listing's dataset.  With any other row: as it is
.o_without_toc_rows <- function(p, output_id) {
  o <- p$spec$outputs[[output_id]]
  if (!length(o$data) && !length(o$ard)) return(o)
  bare <- o
  bare["data"] <- bare["ard"] <- list(NULL)
  q <- .spec_set_output(p, output_id, bare)
  set <- .o_population(o, p$spec$study)
  if (!is.na(set)) q <- .write_report_population(q, output_id, set)
  if (identical(o$kind, "listing")) q <- .toc_listing_data(q, output_id)
  made <- q$spec$outputs[[output_id]]
  if (identical(o$data, made$data) && identical(o$ard, made$ard)) bare else o
}

# The styles a report without a template picked instead of its kind's usual
# ones (a template brings its own page and look: they go with its choice)
.styles_picked <- function(o) {
  nm <- o$template$name
  setdiff(paste0(sub("/.*$", "", nm), "/", strsplit(sub("^[^/]*/", "", nm), "+", fixed = TRUE)[[1L]]),
          .usual_styles(o$kind, sub("/.*$", "", nm)))
}

# A report with nothing to make it from yet -- no template, and no data,
# analysis or content of its own --, without its import's rows; NULL for
# any other
.empty_report <- function(p, output_id) {
  tp <- .tpl_from(p, output_id)
  if (is.null(tp) || !is.null(tp$name) || length(p$spec$outputs[[output_id]]$content) ||
      !is.null(.ard_import_of(p, output_id))) return(NULL)
  o <- .o_without_toc_rows(p, output_id)
  if (!length(o$data) && !length(o$ard)) o
}

# Has the report nothing to make it from yet?
.report_empty <- function(p, output_id) !is.null(.empty_report(p, output_id))

# A report of style templates only given the template `name` (2-4-8-2),
# written as a new report of it is.  Its label, page, own rows and cards stay,
# its analysis set too (2-4-8-3) and the dataset the TOC names for a listing;
# beside footnotes of its own, the template's are left out, as the TOC's
# import leaves them (2-1-3-1)
.spec_choose_template <- function(p, output_id, name) {
  o <- p$spec$outputs[[output_id]]
  set <- .o_population(o, p$spec$study)
  given <- list()
  empty <- .empty_report(p, output_id)
  if (!is.null(empty)) {
    if (identical(o$kind, "listing")) given$from <- .toc_dataset(p, output_id)
    o <- empty
  }
  o$template <- .new_template_output(output_id, o$kind, c(list(name = name), given), p$spec$study)$template
  fixed <- .toc_first_count(p, output_id)
  p <- if (is.na(set)) .spec_set_output(p, output_id, o) else {
    .write_report_population(p, output_id, set, output = o)
  }
  own <- names(o$page$footnotes)
  if (!length(own)) return(p)
  # its own lines stand after the template's fixed ones, where the next TOC
  # looks for them (a change of a fixed line the report had stays on it)
  more <- .toc_first_count(p, output_id) - fixed
  i <- which(grepl("^[0-9]+$", own) & suppressWarnings(as.integer(own)) > fixed)
  if (more != 0L && length(i)) {
    own[i] <- as.character(as.integer(own[i]) + more)
    o <- p$spec$outputs[[output_id]]
    names(o$page$footnotes) <- own
    p <- .spec_set_output(p, output_id, o)
  }
  for (line in setdiff(.toc_template_footnotes(p, output_id)$line, own)) {
    p <- .pgs_set_line(p, output_id, "footnotes", line, omit = TRUE)
  }
  p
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
  o <- x$spec$outputs[[output_id]]
  o2 <- tflspec::tfl_report_params(o, x$spec$study, params = params)
  if (identical(o2, o)) x else .spec_set_output(x, output_id, o2)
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

# A new report written straight into the spec: its line in spec/toc.yml
# (in the list's natural order, .natural_slot()) and its own file, the
# view's rows made from them alone.  `output` a
# tfl_output; `label`, `section`, `population` the toc line's.
.spec_add_output <- function(p, output, label = NA_character_, section = NA_character_,
                             population = NA_character_) {
  id <- output$id
  .check_id_free(p, id)
  e <- .toc_entries(p)
  given <- Filter(function(v) length(v) && !is.na(v) && nzchar(v),
                  list(label = label, section = section, population = population))
  entry <- c(list(id = id, kind = output$kind), given)
  p <- .spec_set_toc(p, .toc_entry_in(e, entry))
  .spec_set_output(p, id, output)
}

# A report's analysis set in its spec/toc.yml line too (the TOC and the
# header's <OUTPUT_POPULATION> read it): NA, none -- the line's taken out
.spec_set_toc_population <- function(p, output_id, population = NA_character_) {
  if (!output_id %in% names(.toc_entries(p))) return(p)
  has <- length(population) && !is.na(population[1L]) && nzchar(population[1L])
  .toc_key_put(p, "population", stats::setNames(list(if (has) population[1L]), output_id))
}
