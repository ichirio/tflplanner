# The Study tab's settings as R functions: the rounding, the treatment
# variable, the words reports' headers say ({COMPANY}, {ANALYSIS_TYPE}), the
# font, and the cell statistics copied from the company standard.  The tab's
# fields call these same functions (R/srv_study.R); the writes are
# R/spec_model.R's (rounding), R/tokens.R's (words, font) and
# R/cells_vars.R's (cells).

#' The study's settings
#'
#' The same as the Study tab: `study_settings()` gives the study's rounding
#' (`"sas"` or `"r"`), treatment variable, the two words reports' headers
#' say (`{COMPANY}`, `{ANALYSIS_TYPE}`), and the font, its language and its
#' size in points.  `set_study_settings()` changes those given; one given
#' as `NA` or `""` is cleared (the report writer's own again), one not
#' given stays as it is.  `copy_company_cells()` copies the cell
#' statistics of the company standard to the study's (the tab's "Copy from
#' the company standard").  The edit is in the planner as it is open;
#' [save_study()] writes it.
#'
#' @param x A `tflplanner`.
#' @param rounding `"sas"` or `"r"`.
#' @param treatment The treatment variable's name (`"TRT01P"`).
#' @param company,analysis_type The words for `{COMPANY}` and `{ANALYSIS_TYPE}`.
#' @param font The font family (`"Courier New"`).
#' @param font_lang The font's language per script
#'   (`"latin = Courier New | east_asian = MS Mincho"`).
#' @param font_size The size in points (`9`).
#' @param keys For `copy_company_cells()`: the items to copy, as
#'   the tab's list names them (`"default"`, `"categorical"`,
#'   `"continuous:<row>"`); `NULL` (the default): every item that differs.
#' @return `study_settings()`: a named character vector (`NA`: not set);
#'   the others: the `tflplanner`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' s <- create_sample_study(run = FALSE)
#' p <- set_study_settings(s$planner, rounding = "r", company = "Acme Pharma",
#'                         font = "Courier New", font_size = 9)
#' study_settings(p)
#' }
#' options(old)
#' @export
study_settings <- function(x) {
  c(rounding = .forced_rounding(x),
    treatment = .study_setting(x, "treatment"),
    company = study_token(x, "COMPANY"),
    analysis_type = study_token(x, "ANALYSIS_TYPE"),
    font = study_page_value(x, "font"),
    font_lang = study_page_value(x, "font_lang"),
    font_size = {
      hp <- study_page_value(x, "font_size_half_points")
      if (is.na(hp)) NA_character_ else .points(hp)
    })
}

#' @rdname study_settings
#' @export
set_study_settings <- function(x, rounding = NULL, treatment = NULL, company = NULL,
                               analysis_type = NULL, font = NULL, font_lang = NULL,
                               font_size = NULL) {
  blank <- function(v) length(v) != 1L || is.na(v) || !nzchar(trimws(as.character(v)))
  if (!is.null(rounding)) {
    v <- if (blank(rounding)) NA_character_ else trimws(as.character(rounding))
    if (is.null(x$spec)) {
      if (!is.na(v) && !v %in% c("sas", "r")) {
        stop("The study's rounding is \"sas\" or \"r\", not \"", v, "\".", call. = FALSE)
      }
      x$study[["rounding"]] <- v
    } else {
      x <- .spec_set_rounding(x, v)
    }
  }
  if (!is.null(treatment)) {
    x$study[["treatment"]] <- if (blank(treatment)) NA_character_ else trimws(treatment)
  }
  words <- list(COMPANY = company, ANALYSIS_TYPE = analysis_type)
  for (k in names(words)) {
    v <- words[[k]]
    if (is.null(v)) next
    v <- if (blank(v)) NA_character_ else trimws(as.character(v))
    if (!identical(study_token(x, k), v)) x <- set_study_token(x, k, v)
  }
  page <- list(font = font, font_lang = font_lang,
               font_size_half_points = if (!is.null(font_size)) {
                 if (blank(font_size)) NA_character_ else {
                   hp <- .half_points(font_size)
                   if (is.na(hp)) stop("The size is a number of points (9, 10 ...).", call. = FALSE)
                   hp
                 }
               })
  for (k in names(page)) {
    v <- page[[k]]
    if (is.null(v)) next
    v <- if (blank(v)) NA_character_ else trimws(as.character(v))
    if (!identical(study_page_value(x, k), v)) x <- set_study_page_value(x, k, v)
  }
  x
}

#' @rdname study_settings
#' @export
copy_company_cells <- function(x, keys = NULL) {
  if (is.null(keys)) keys <- .cells_company_diff(x)$key
  keys <- as.character(keys)
  if (!length(keys)) return(x)
  ok <- c("default", "categorical", "continuous")
  bad <- keys[!(keys %in% ok | startsWith(keys, "continuous:"))]
  if (length(bad)) {
    stop("The items to copy are default, categorical and continuous:<row>, not ",
         paste(bad, collapse = ", "), ".", call. = FALSE)
  }
  .spec_set_study_cells(x, .cells_company_apply(.cells_study(x), keys))
}

#' The setup code every report runs first
#'
#' The Study tab's "Setup code every report runs first (library(), common
#' data)": `study_setup_text()` gives the code (`NA`: none) and
#' `set_study_setup_text()` sets it; `NA` or blank clears it.  The subject
#' key and the study's own ARD functions' R files are the study ARD rows:
#' `ard_rows(x, "study")` and [set_ard_rows()].
#'
#' @param x A `tflplanner`.
#' @param code The R code, as one text.
#' @return `study_setup_text()`: the text or `NA`; `set_study_setup_text()`:
#'   the `tflplanner`.
#' @examples
#' x <- set_study_setup_text(new_planner(), "library(dplyr)")
#' study_setup_text(x)
#' @export
study_setup_text <- function(x) {
  v <- x$setup
  if (is.null(v) || length(v) != 1L) NA_character_ else as.character(v)
}

#' @rdname study_setup_text
#' @export
set_study_setup_text <- function(x, code) {
  x$setup <- if (length(code) != 1L || is.na(code) || !nzchar(trimws(code))) NA_character_ else
    as.character(code)
  x
}
