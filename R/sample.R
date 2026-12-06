# The sample study that ships with tflplanner.
#
# inst/sample/SAMPLE-01 holds what a study folder needs to be registered
# (study.yml, spec/, data/), edited by hand (its YAML is the one source;
# data-raw/make-sample-data.R makes only the ADaM data) on
# tflspec's oncology sample study XYZ-ONC-01 (simulated ADaM data: tflspec::adsl,
# adae, advs, adtte).  It is copied into
# the studies folder a user sets up -- never into a developer's test
# studies -- and made there: its programs, its study ARD, its reports.

.sample_id <- "SAMPLE-01"

#' Add the sample study
#'
#' Copies tflplanner's sample study into a studies folder and registers it:
#' the simulated oncology study XYZ-ONC-01 of 'tflspec' (Drug X vs Control:
#' its ADSL with the screen failures, ADAE, ADVS's systolic blood pressure
#' and ADTTE), the ARD definition, five tables made
#' from one study ARD, a listing and two figures -- every step, from the ARD
#' to the reports, defined in the app and written as Excel (`spec/`: the
#' table and report definitions, the listing / figure definition and
#' `ard_spec.xlsx`, an export of the ARD definition to read).  With
#' `run = TRUE` it then makes them -- the ARD programs and the report
#' programs, as an official run with its batch folder (see [run_batch()])
#' -- so the study opens with its ARD and RTFs in place.
#' [setup_tflplanner()]`(sample = TRUE)` does this at setup, and the app's
#' *New study* dialog under a study ID of your own.
#'
#' @param root The studies folder (default: where new studies go, see
#'   [setup_tflplanner()]).
#' @param run Make the ARD and the reports (needs 'cards' and 'cardx').
#' @param study_id The new study's ID (default `SAMPLE-01`).
#' @param title,short_title,compound,phase,description The study's fields; `NULL`
#'   keeps the sample's.
#' @param home tflplanner's home.
#' @return The study, invisibly.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it writes the study's spec workbooks)
#' s <- create_sample_study(run = FALSE)  # run = TRUE makes its ARD and reports too
#' list_studies()
#' }
#' options(old)
#' @export
create_sample_study <- function(root = studies_root(home), run = TRUE,
                                study_id = .sample_id, title = NULL,
                                compound = NULL, phase = NULL,
                                description = NULL, short_title = NULL,
                                home = tflplanner_home()) {
  src <- system.file("sample", .sample_id, package = "tflplanner")
  if (!nzchar(src)) stop("The sample study is not installed.", call. = FALSE)
  study_id <- .check_study_id(study_id)
  if (!is.null(.read_state(study_id, home))) {
    stop("Study '", study_id, "' is already registered.", call. = FALSE)
  }
  path <- .study_path(root, study_id, home)
  if (file.exists(path)) {
    stop("A folder '", study_id, "' is already there: ", path,
         call. = FALSE)
  }
  .make_dir(path)
  for (f in list.files(src, recursive = TRUE, all.files = TRUE)) {
    # (the series is copied from tflspec below, not baked in)
    if (startsWith(f, "spec/series/")) next
    to <- if (identical(f, paste0(.sample_id, ".Rproj"))) {
      paste0(study_id, ".Rproj")
    } else f
    dir.create(file.path(path, dirname(to)), recursive = TRUE,
               showWarnings = FALSE)
    file.copy(file.path(src, f), file.path(path, to))
  }
  for (d in study_layout()) {
    dir.create(file.path(path, d), recursive = TRUE, showWarnings = FALSE)
  }
  rproj <- file.path(path, paste0(study_id, ".Rproj"))
  if (!file.exists(rproj)) writeLines(.rproj, rproj)
  # the study's own ID and fields
  meta <- .read_meta(path)
  meta$study_id <- study_id
  given <- list(title = title, short_title = short_title, compound = compound, phase = phase,
                description = description)
  for (k in names(given)) if (!is.null(given[[k]])) meta[[k]] <- given[[k]]
  meta$created <- format(Sys.Date())
  .write_meta(meta, path)
  # (its template reports read the study's copies: the series copied in
  # from the installed tflspec, as create_study does, and then the sample's
  # own edits of it: .sample_series_edits)
  invisible(tfl_copy_templates(path, series = .sample_series))
  .sample_apply_series_edits(path)
  invisible(tfl_copy_templates(path))
  s <- register_study(path, home)
  s <- .sample_study_words(s)
  s <- save_study(s, home = home)
  if (run) {
    miss <- .sample_missing()
    if (length(miss)) {
      message("The sample study is in place; to make its ARD and reports, ",
              "install ", paste(miss, collapse = ", "),
              " and run it from the app (Results: official run).")
    } else {
      message("Making the sample study's ARD and reports (about a minute) ...")
      b <- run_batch(s, c("ard", "tfl"))
      message(if (b$ok) "Done: " else "Done, with errors: ",
              sum(b$result$status == "OK"), " of ", nrow(b$result),
              " programs ran without error (", b$batch, ").")
    }
  }
  message("The sample study: ", path)
  invisible(s)
}

# The series the sample study uses, and the sample's own edits of its copy.
# inst/sample/SAMPLE-01/spec/series/ holds a series copy so the folder reads
# on its own (tests); a new sample study does not take it: it copies the
# series from the installed tflspec (create_study's way, so the copy-status
# table shows each file's source and "same as the source"), then lays over
# it the files below, the sample's own edits: the header and footer lines
# of `standard` (the sample's company and text), `standard_table`'s cells,
# column header and widths, and `compact`, a style of the study's own (in
# no installed series).  A test fails when the rest of the folder's copy
# differs from the installed series.
.sample_series <- "tflspec_v1"
.sample_series_edits <- c("standard", "standard_table", "compact")
.sample_apply_series_edits <- function(path) {
  src <- system.file("sample", .sample_id, "spec", "series", .sample_series, "templates",
                     package = "tflplanner")
  to <- file.path(.series_copy_root(path), .sample_series, "templates")
  for (nm in .sample_series_edits) {
    ok <- file.copy(file.path(src, paste0(nm, ".yml")), file.path(to, paste0(nm, ".yml")),
                    overwrite = TRUE)
    if (!isTRUE(ok)) stop("The sample's edit of ", nm, ".yml could not be laid over its series copy.",
                          call. = FALSE)
  }
  invisible(TRUE)
}

# The packages the sample's ARD programs need beyond tflplanner's own:
# cards and cardx, and broom.helpers for cardx::ard_regression() (T-14-2-2's
# hazard ratios, #311), and purrr for the generated code's purrr::pmap();
# the ones not installed
.sample_pkgs <- c("cards", "cardx", "broom", "broom.helpers", "purrr")
# the versions cardx's models need (an older broom from a system's package
# manager stops the sample's ARD programs with no other message)
.sample_min <- c(broom = "1.0.8", broom.helpers = "1.17.0", purrr = "1.0.0")
.sample_missing <- function() {
  ok <- vapply(.sample_pkgs, function(p) {
    if (!requireNamespace(p, quietly = TRUE)) return(FALSE)
    min <- .sample_min[p]
    is.na(min) || utils::packageVersion(p) >= min
  }, NA)
  out <- .sample_pkgs[!ok]
  min <- .sample_min[out]
  ifelse(is.na(min), out, sprintf("%s (>= %s)", out, min))
}

# What the Study tab's "Keys and setup code" shows for the sample: the keys
# (the subject key `id`, and `source`, the R files of an ARD function of its
# own -- one is written, a pattern the sample's analyses do not use), and a
# setup code with the libraries and the options a study shares, commented.
.sample_study_words <- function(s) {
  own <- file.path(.study_fun_dir, "ard_cv_geomean.R")
  f <- file.path(s$path, own)
  if (!file.exists(f)) {
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    tflspec::tfl_ard_function_template("ard_cv_geomean", type = "summary", file = f)
  }
  st <- s$planner$ard$study
  k <- match("source", st$key)
  if (is.na(k)) {
    st[nrow(st) + 1L, ] <- NA
    k <- nrow(st)
    st$key[k] <- "source"
  }
  st$value[k] <- own
  s$planner$ard$study <- st
  if (is.na(s$planner$setup)) s$planner$setup <- .sample_setup_code
  s
}

.sample_setup_code <- paste(c(
  "# Setup code: runs first in every ARD and report program of this study.",
  "# What every program needs: the packages, and the options the study shares.",
  "library(cards)",
  "library(dplyr)",
  "library(rtfreporter)",
  "",
  "# Warnings are printed as they happen, so the run's log shows where",
  "options(warn = 1)"),
  collapse = "\n")
