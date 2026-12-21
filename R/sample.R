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
  .check_pair()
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
  # a sample that stops half-way leaves no folder and no registration: the
  # same call can be run again
  made <- FALSE
  on.exit(if (!made) .sample_undo(study_id, path, home), add = TRUE)
  for (f in list.files(src, recursive = TRUE, all.files = TRUE)) {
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
  # (its template reports read the study's copies: the templates they
  # use, copied in from tflspec)
  # The sample is tflplanner's own, never the user's file: when the
  # installed tflspec does not read it, the two packages do not belong
  # together (1-1-2-1), whatever the error says
  s <- tryCatch({
    invisible(tfl_copy_templates(path))
    s <- register_study(path, home)
    s <- .sample_study_words(s)
    save_study(s, home = home)
  }, error = function(e) {
    lang <- .console_language()
    stop(.pair_condition(tr("The installed tflspec does not read tflplanner's own sample study.", lang),
                         detail = conditionMessage(e), lang = lang))
  })
  made <- TRUE
  if (run) {
    miss <- .sample_missing()
    if (length(miss)) {
      message("The sample study is in place; to make its ARD and reports, ",
              "install ", paste(miss, collapse = ", "),
              " and run it from the app (Results: official run).")
    } else {
      # (each program its own R: some 2 s each, 80-110 s for the sample's
      # 34; each said as it ends)
      n <- length(.ard_report_ids(s$planner)) + length(.batch_report_ids(s$planner))
      message("Making the sample study's ARD and reports: ", n,
              " programs, each about 2 seconds (1 to 2 minutes in all) ...")
      k <- 0L
      b <- .run_batch(s, c("ard", "tfl"), on_line = function(l) {
        m <- regmatches(l, regexec("^(\\S+)\\s+(ard|tfl)\\s+(\\S+)\\.R\\s+([0-9.]+s)\\s*$", l))[[1L]]
        if (!length(m)) return(invisible())
        k <<- k + 1L
        message(sprintf("  [%d/%d] %s %s %s (%s)", k, n, m[[2L]], m[[3L]], m[[4L]], m[[5L]]))
      })
      message(if (b$ok) "Done: " else "Done, with errors: ",
              sum(b$result$status == "OK"), " of ", nrow(b$result),
              " programs ran without error (", b$batch, ").")
    }
  }
  message("The sample study: ", path)
  invisible(s)
}

# Remove a sample study that stopped half-way: its registration (if it got
# that far) and its folder
.sample_undo <- function(study_id, path, home) {
  if (!is.null(tryCatch(.read_state(study_id, home), error = function(e) NULL))) {
    try(unregister_study(study_id, home), silent = TRUE)
  }
  unlink(path, recursive = TRUE)
  invisible()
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
