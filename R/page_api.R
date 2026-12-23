# The page step (step 3) as R functions: the values of rtfreporter's page
# functions (paper, margins, font ...) and the lines of the header, footer,
# titles and footnotes, of a report.  The Page tab calls these same
# functions (R/srv_figure_page.R); the layers, and the file a value is written
# into, are R/page_spec.R's.

#' A report's page: values and lines
#'
#' The same as the Page step of the report tab, for one report (or, as the
#' tab does, a pattern, `"@name"`): `page_arg()` gives a value of one of
#' rtfreporter's page functions (`rtf_page`, `rtf_style`, `rtf_document`,
#' `rtf_tables`, `rtf_figures`, `rtf_titles`, `rtf_footnotes`) as the
#' report has it, whichever layer it comes from (the report, its template's
#' chain, the study's copy of the series); `set_page_arg()` sets it in the
#' report's own page.  `page_lines()` lists the lines of a band (`header`,
#' `footer`, `titles`, `footnotes`) with the layer each comes from, and
#' `set_page_line()` adds, replaces or takes away the report's own line.
#'
#' @param x A `tflplanner`.
#' @param output_id A report, or a style of the study's copy of a series,
#'   `"@tflspec_v1/page_small"` (`"@<series>/<name>"`): the edit is then
#'   the style's, in the study's copy of the series, written when the study
#'   is saved; the reports' own files stay as they are.
#' @param fn The page function: `"rtf_page"` ...
#' @param arg Its argument, as the YAML says it (`"margin_left_in"`).
#' @param value The value as typed in the tab: `"0.75"`, `"landscape"`;
#'   `""` or `NULL`: back to what the layers below say; `"(none)"`: none.
#' @param band `"header"`, `"footer"`, `"titles"` or `"footnotes"`.
#' @param line The line's number (`"1"`; a configuration's `"first:1"`).
#' @param left,center,right The line's three cells.  `NA` or `""`: none (a
#'   cell the layers below say is taken away).
#' @param how `"replace"` (the default): the report's own line `line` as
#'   given; `"add"`: a new line after the last one (`line` is ignored);
#'   `"omit"`: the line is left out of this report; `"drop"`: the report's
#'   own line is removed, the layers' line shows again.
#' @return `page_arg()`: the value as the tab shows it (`NA`: none);
#'   `page_lines()`: a data frame (`line`, `left`, `center`, `right`,
#'   `from`); `set_page_arg()` and `set_page_line()`: the `tflplanner`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' s <- create_sample_study(run = FALSE)
#' p <- s$planner
#' page_arg(p, "T-14-1-1", "rtf_page", "orientation")
#' p <- set_page_arg(p, "T-14-1-1", "rtf_page", "orientation", "portrait")
#' p <- set_page_line(p, "T-14-1-1", "footnotes", "1", left = "Source: ADSL")
#' page_lines(p, "T-14-1-1", "footnotes")
#' # a style of the study's copy of the series, for every report that uses it
#' p <- set_page_arg(p, "@tflspec_v1/page_small", "rtf_page", "margin_left_in", "0.6")
#' }
#' options(old)
#' @export
page_arg <- function(x, output_id, fn, arg) {
  f <- .page_field_of(fn, arg)
  sp <- .pgs_spec(x)
  if (is.null(sp)) stop("The study has no definition to read a page from yet.", call. = FALSE)
  v <- .pgs_arg(sp, output_id, fn, arg)$value
  if (is.null(v)) NA_character_ else .pgs_show(v, f$kind)
}

#' @rdname page_arg
#' @export
set_page_arg <- function(x, output_id, fn, arg, value) {
  f <- .page_field_of(fn, arg)
  v <- if (is.null(value)) NULL else .pgs_value(as.character(value), f$kind)
  .pgs_set_arg(x, output_id, fn, arg, v)
}

#' @rdname page_arg
#' @export
page_lines <- function(x, output_id, band = c("header", "footer", "titles", "footnotes")) {
  band <- match.arg(band)
  sp <- .pgs_spec(x)
  if (is.null(sp)) stop("The study has no definition to read a page from yet.", call. = FALSE)
  d <- .pgs_lines(sp, output_id, band)
  d[c("line", "left", "center", "right", "from")]
}

#' @rdname page_arg
#' @export
set_page_line <- function(x, output_id, band = c("header", "footer", "titles", "footnotes"),
                          line = NULL, left = NA, center = NA, right = NA,
                          how = c("replace", "add", "omit", "drop")) {
  band <- match.arg(band)
  how <- match.arg(how)
  if (how == "add") {
    line <- .page_new_line(x, band, output_id, sp = .pgs_spec(x))
  } else if (is.null(line) || length(line) != 1L || is.na(line) || !nzchar(as.character(line))) {
    stop("`line` is the line's number (\"1\").", call. = FALSE)
  }
  switch(how,
    omit = .pgs_set_line(x, output_id, band, line, omit = TRUE),
    drop = .pgs_set_line(x, output_id, band, line, drop = TRUE),
    .pgs_set_line(x, output_id, band, line, left, center, right))
}

# A page function's field, or the error a typo gets
.page_field_of <- function(fn, arg) {
  f <- .pgs_field(fn, arg)
  if (is.null(f)) {
    stop("The page has no `", arg, "` under `", fn, "`: ",
         if (fn %in% names(.pgs_fields)) paste0("its values are ", paste(vapply(.pgs_fields[[fn]], `[[`, "", "arg"), collapse = ", "))
         else paste0("the functions are ", paste(names(.pgs_fields), collapse = ", ")), ".", call. = FALSE)
  }
  f
}
