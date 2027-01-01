# ============================================================================
#  ARD functions of the company's own
# ----------------------------------------------------------------------------
#  A company keeps its own ard_*() functions as R files in the standards
#  folder, standards/ard_functions/.  A study that uses one gets a copy in
#  its own programs/ard/functions/, and the ARD definition's study key
#  `source` names it -- so the study's programs run from the study folder
#  alone, and a later change to the company's file does not change a study
#  already made.  A study file of the same name wins: it is not replaced.
#  tflspec::tfl_check_ard_function() tries one before it is used.
# ============================================================================

.own_fun_dir <- function(home = tflplanner_home()) {
  file.path(home, "standards", "ard_functions")
}

.study_fun_dir <- file.path("programs", "ard", "functions")

#' The company's own ARD functions
#'
#' The functions defined in the R files of the standards folder's
#' `ard_functions/` (`<home>/standards/ard_functions/*.R`), read -- not run
#' -- with [tflspec::tfl_ard_function_info()]: a plain `name <- function`
#' and one written as `cards::as_cards_fn()` (the templates of
#' [tflspec::tfl_ard_function_template()]) alike; test files (`test-*.R`)
#' are not read.  An analysis names one as its `method` once the study
#' uses it ([use_company_ard_function()]).
#'
#' @param home The tflplanner home.
#' @return A data frame, one row a function: `name`, `file`, `title`,
#'   `description` (from the roxygen block above it), `stat_names` (the
#'   statistics it declares, ` | ` between them), `keywords` (the words the
#'   ARD form's search finds it by: the comment lines
#'   `# tflplanner-keywords: odds ratio, PROC LOGISTIC` right above it;
#'   `", "` between them).
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' # write a function from tflspec's template into the company's folder
#' d <- file.path(tflplanner_home(), "standards", "ard_functions")
#' dir.create(d, recursive = TRUE)
#' tflspec::tfl_ard_function_template("ard_cv_geomean", type = "summary",
#'                                    file = file.path(d, "ard_cv_geomean.R"))
#' company_ard_functions()[c("name", "title", "stat_names")]
#' options(old)
#' @export
company_ard_functions <- function(home = tflplanner_home()) {
  fs <- list.files(.own_fun_dir(home), pattern = "[.][Rr]$", full.names = TRUE)
  info <- tflspec::tfl_ard_function_info(fs)
  info <- info[!is.na(info$name), , drop = FALSE]
  kw <- .fn_own_keywords(fs)
  out <- data.frame(name = info$name, file = basename(info$file),
                    title = info$title, description = info$description,
                    stat_names = info$stat_names,
                    keywords = kw$keywords[match(info$name, kw$name)],
                    stringsAsFactors = FALSE)
  rownames(out) <- NULL
  out
}

#' Use one of the company's ARD functions in a study
#'
#' Copies the file that defines it into the study's
#' `programs/ard/functions/` -- unless the study has a file of that name,
#' which wins -- and adds it to the ARD definition's study key `source`, so
#' the study's ARD programs load it.  Save the study afterwards.
#'
#' @param study An `rtfstudy`.
#' @param name The function.
#' @param home The tflplanner home.
#' @return The study, its ARD definition's `source` updated.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it makes a study)
#' d <- file.path(tflplanner_home(), "standards", "ard_functions")
#' dir.create(d, recursive = TRUE)
#' tflspec::tfl_ard_function_template("ard_cv_geomean", type = "summary",
#'                                    file = file.path(d, "ard_cv_geomean.R"))
#' s <- use_company_ard_function(create_study("DEMO-01", series = "tflspec_v1"), "ard_cv_geomean")
#' s$planner$ard$study  # its key `source` names the copy in the study
#' }
#' options(old)
#' @export
use_company_ard_function <- function(study, name, home = tflplanner_home()) {
  own <- company_ard_functions(home)
  i <- match(name, own$name)
  if (is.na(i)) {
    stop("The company has no ARD function ", name, " (",
         .own_fun_dir(home), ").", call. = FALSE)
  }
  rel <- file.path(.study_fun_dir, own$file[i])
  dest <- file.path(study$path, rel)
  if (file.exists(dest)) {
    message("The study has its own ", rel, ": kept, not replaced.")
  } else {
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(.own_fun_dir(home), own$file[i]), dest)
    # what was copied, to tell later which side changed
    .record_copied(study, name, file.path(.own_fun_dir(home), own$file[i]))
  }
  st <- .study_rows(study$planner, "study")
  k <- match("source", st$key)
  have <- if (is.na(k)) character() else .split_bar(st$value[k])
  if (!rel %in% have) {
    v <- paste(c(have, rel), collapse = " | ")
    if (is.na(k)) {
      st[nrow(st) + 1L, ] <- NA
      k <- nrow(st)
      st$key[k] <- "source"
    }
    st$value[k] <- v
    study$planner <- set_ard_rows(study$planner, "study", "", st)
  }
  study
}

#' Try one of the company's ARD functions
#'
#' Loads its file and runs [tflspec::tfl_check_ard_function()] on `data`,
#' with the arguments an analysis row would give.
#'
#' @param name The function.
#' @param data The data to try it on.
#' @param ... Its other arguments (`by = TRT01A, variables = AGE`).
#' @param stat_names The statistics it should give.
#' @param home The tflplanner home.
#' @return The problems found ([tflspec::tfl_check_ard_function()]).
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' if (requireNamespace("cards", quietly = TRUE)) {
#'   d <- file.path(tflplanner_home(), "standards", "ard_functions")
#'   dir.create(d, recursive = TRUE)
#'   tflspec::tfl_ard_function_template("ard_cv_geomean", type = "summary",
#'                                      file = file.path(d, "ard_cv_geomean.R"))
#'   # no problem found: no rows
#'   check_company_ard_function("ard_cv_geomean", cards::ADSL,
#'                              by = ARM, variables = AGE)
#' }
#' }
#' options(old)
#' @export
check_company_ard_function <- function(name, data, ..., stat_names = NULL,
                                       home = tflplanner_home()) {
  own <- company_ard_functions(home)
  i <- match(name, own$name)
  if (is.na(i)) stop("The company has no ARD function ", name, ".", call. = FALSE)
  env <- new.env(parent = globalenv())
  sys.source(file.path(.own_fun_dir(home), own$file[i]), envir = env)
  f <- get(name, envir = env)
  eval(substitute(tflspec::tfl_check_ard_function(f, data, ..., stat_names = stat_names)))
}
