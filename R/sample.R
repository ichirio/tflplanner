# The sample study that ships with tflplanner.
#
# inst/sample/DMY-001-SAMPLE is the one sample study a user gets: the AI
# sample's study (DMY-001, tfl_ai_sample_study()) finished, with a report for
# nearly every template of the series.  It ships its SPEC (study.yml, spec/),
# its guide (README.md) and the results of its reports (results.zip: the ARD
# and the RTFs of one official run).  No data, no series copy, no programs
# ship with it: create_sample_study() writes the data from the AI sample's
# generator (and its own ADRS), copies the series from the installed tflspec
# and writes the programs by saving the study.  The reports are the ones the
# SPEC's outputs folder has: no list of ids is kept anywhere else
# (data-raw/make-sample-study.R rebuilds the results).
#
# inst/sample/SAMPLE-01 is the study the tests are written on (about 110 test
# files): a fixture, made by .create_sample01() and not offered to a user.
# Its YAML is the one source (data-raw/make-sample-data.R makes only the ADaM
# data) on tflspec's oncology sample study XYZ-ONC-01 (simulated ADaM data:
# tflspec::adsl, adae, advs, adtte).
#
# Both are copied into the studies folder a user sets up -- never into a
# developer's test studies -- and made there: their programs, and for the
# finished study its results.

.sample_id <- "DMY-001-SAMPLE"
.sample01_id <- "SAMPLE-01"

#' Add the sample study
#'
#' Copies tflplanner's sample study into a studies folder and registers it:
#' the fictional study DMY-001 of Example Pharma (Placebo, Drug A 10 mg and
#' Drug A 20 mg), finished.  It holds the SPEC of about thirty reports --
#' tables, figures and listings of the subjects, efficacy and safety, nearly
#' every one made with a template of the series, so each shows how its
#' template is used -- the ADaM data, the study's copy of the template series,
#' and the results of one official run of every report, so the study opens
#' with its reports made and current.  The reports the AI sample's table of
#' contents asks for ([create_ai_sample_study()]) are all among them; the
#' study's `README.md` says under which number.  The page
#' footers of those results show a fixed time (24Dec2026 09:00, on purpose: a
#' rebuild of the results without a change gives the same files); the Runs
#' tab shows the time the study was made.  Changing a
#' report's SPEC marks that report, and no other, to be made again.
#'
#' With `run = FALSE` the study is made without its results: the SPEC and the
#' data only, every report still to be run ([run_batch()]).
#' [setup_tflplanner()]`(sample = TRUE)` adds the sample at setup, and the
#' app's *New study* dialog under a study ID of your own.  The data are SAS
#' transport files, so this needs the haven package.
#'
#' @param root The studies folder (default: where new studies go, see
#'   [setup_tflplanner()]).
#' @param run Put the results of the reports in place (default), or leave
#'   the study with none.
#' @param study_id The new study's ID (default `DMY-001-SAMPLE`).
#' @param title,short_title,compound,phase,description The study's fields; `NULL`
#'   keeps the sample's.
#' @param home tflplanner's home.
#' @param series Another template series to copy into the study beside
#'   `tflspec_v1`, which the sample's reports use: reports can then be added
#'   from its templates too.  `NULL` (default): none.
#' @return The study, invisibly.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it writes the study's spec files and data)
#' s <- create_sample_study(run = FALSE)  # run = TRUE puts its results in too
#' list_studies()
#' }
#' options(old)
#' @export
create_sample_study <- function(root = studies_root(home), run = TRUE,
                                study_id = .sample_id, title = NULL,
                                compound = NULL, phase = NULL,
                                description = NULL, short_title = NULL,
                                home = tflplanner_home(), series = NULL) {
  if (!is.null(series)) series <- .check_series(series)
  .sample_make(.sample_id, root, run, study_id, title, compound, phase,
               description, short_title, home, series)
}

# The study the tests are written on, as create_sample_study() was before
# the one sample (inst/sample/SAMPLE-01).  `run = TRUE` makes its ARD and
# reports by an official run, as before.
.create_sample01 <- function(root = studies_root(home), run = TRUE,
                             study_id = .sample01_id, title = NULL,
                             compound = NULL, phase = NULL,
                             description = NULL, short_title = NULL,
                             home = tflplanner_home()) {
  .sample_make(.sample01_id, root, run, study_id, title, compound, phase,
               description, short_title, home)
}

# The finished sample study's ADRS (best overall response, one record a
# subject): tflspec's own adrs, the subjects and groups named as in the
# study's ADSL.  The ADTTE of the study comes from the same subjects, so the
# responders (CR, PR) are the ones with a duration of response, and a
# response stands before the progression or the death.  Only the finished
# study has it, the AI sample's data are the five of .ai_sample_adam().
# `adsl`: the study's ADSL as .ai_sample_adam() gives it.
.sample_adrs <- function(adsl) {
  src <- new.env()
  utils::data(list = "adrs", package = "tflspec", envir = src)
  x <- src$adrs[src$adrs$PARAMCD %in% "BOR", , drop = FALSE]
  label <- function(v, like) structure(v, label = attr(like, "label"))
  x$USUBJID <- label(sub("^XYZ-ONC-01-", "DMY-001-", as.character(x$USUBJID)), x$USUBJID)
  i <- match(x$USUBJID, adsl$USUBJID)
  # (the subject's own values: from the study's ADSL, the full analysis set's flag too)
  for (v in intersect(union(names(x), "FASFL"), setdiff(names(adsl), "USUBJID"))) x[[v]] <- label(adsl[[v]][i], adsl[[v]])
  x <- x[append(setdiff(names(x), "FASFL"), "FASFL", after = match("ITTFL", setdiff(names(x), "FASFL")))]
  rownames(x) <- NULL
  attr(x, "label") <- "Tumor Response Analysis Dataset"
  x
}

# ADRS written beside the study's other data, in the same form
.sample_write_adrs <- function(dir) {
  x <- .sample_adrs(.ai_sample_adam()$adsl)
  for (v in names(x)) {
    if (is.factor(x[[v]])) x[[v]] <- structure(as.character(x[[v]]), label = attr(x[[v]], "label"))
  }
  haven::write_xpt(x, file.path(dir, "adrs.xpt"), version = 5, name = "ADRS", label = attr(x, "label"))
}

# The finished sample study's ADPC: plasma concentrations of Drug A on day 1
# of cycle 1, invented.  The safety set's subjects who took Drug A (10 mg or
# 20 mg; a placebo subject has no record), seven nominal times each: before
# the dose and 0.5, 1, 2, 4, 8 and 24 hours after it.  The values come from
# a one-compartment model with first-order absorption, C(t) = F D ka / (V
# (ka - ke)) (exp(-ke t) - exp(-ka t)): each subject's clearance, volume and
# absorption rate vary log-normally around one typical value (about 30% CV),
# a sample's residual error is about 15%, so 20 mg gives twice 10 mg on
# average.  A value under the lower limit of quantification (1 ng/mL), the
# one before the dose among them, has no AVAL: AVALC "BLQ", BLQFL "Y".  A
# generator of its own with a fixed seed; the caller's random numbers are
# left as they were.  Only the finished study has it, as ADRS.
# `adsl`: the study's ADSL as .ai_sample_adam() gives it.
.sample_adpc_times <- c(0, 0.5, 1, 2, 4, 8, 24)
.sample_adpc_lloq <- 1
.sample_adpc <- function(adsl) {
  ge <- globalenv()
  nm <- ".Random.seed"
  old <- if (exists(nm, envir = ge)) get(nm, envir = ge)
  kinds <- RNGkind()
  on.exit({
    RNGkind(kinds[1L], kinds[2L], kinds[3L])
    if (is.null(old)) rm(list = nm, envir = ge) else assign(nm, old, envir = ge)
  })
  # (the generators named: the same values whatever the session's are)
  set.seed(20261225L, kind = "Mersenne-Twister", normal.kind = "Inversion")
  arm <- as.character(adsl$TRT01A)
  who <- which(as.character(adsl$SAFFL) %in% "Y" & arm %in% .ai_sample_arms[2:3])
  who <- who[order(as.character(adsl$USUBJID[who]))]
  n <- length(who)
  dose <- c(10, 20)[match(arm[who], .ai_sample_arms[2:3])]  # mg
  cl <- 5 * exp(stats::rnorm(n, 0, 0.3))    # L/h
  v <- 50 * exp(stats::rnorm(n, 0, 0.25))   # L
  ka <- 1.2 * exp(stats::rnorm(n, 0, 0.3))  # 1/h
  tm <- .sample_adpc_times
  i <- rep(seq_len(n), each = length(tm))
  t <- rep(tm, n)
  ke <- cl[i] / v[i]
  conc <- 1000 * dose[i] * ka[i] / (v[i] * (ka[i] - ke)) * (exp(-ke * t) - exp(-ka[i] * t))  # ng/mL
  conc <- signif(conc * exp(stats::rnorm(length(conc), 0, 0.15)), 3)
  blq <- t == 0 | conc < .sample_adpc_lloq
  tpt <- ifelse(t == 0, "Pre-dose", paste0(format(t, drop0trailing = TRUE, trim = TRUE), " h"))
  lab <- function(x, label) structure(x, label = label)
  x <- data.frame(
    STUDYID = lab(rep("DMY-001", length(i)), "Study Identifier"),
    USUBJID = lab(as.character(adsl$USUBJID[who])[i], "Unique Subject Identifier"),
    TRT01A = lab(arm[who][i], "Actual Treatment for Period 01"),
    TRT01AN = lab(as.numeric(adsl$TRT01AN[who])[i], "Actual Treatment for Period 01 (N)"),
    PARAMCD = lab(rep("DRUGA", length(i)), "Parameter Code"),
    PARAM = lab(rep("Drug A (ng/mL)", length(i)), "Parameter"),
    AVISIT = lab(rep("CYCLE 1 DAY 1", length(i)), "Analysis Visit"),
    ATPT = lab(tpt, "Analysis Timepoint"),
    ATPTN = lab(t, "Analysis Timepoint (N)"),
    AVAL = lab(ifelse(blq, NA_real_, conc), "Analysis Value"),
    AVALC = lab(ifelse(blq, "BLQ", format(conc, trim = TRUE)), "Analysis Value (C)"),
    BLQFL = lab(ifelse(blq, "Y", ""), "Below Limit of Quantification Flag"),
    ANL01FL = lab(rep("Y", length(i)), "Analysis Flag 01"),
    stringsAsFactors = FALSE)
  attr(x, "label") <- "PK Concentrations Analysis Dataset"
  x
}

# ADPC written beside the study's other data, in the same form
.sample_write_adpc <- function(dir) {
  x <- .sample_adpc(.ai_sample_adam()$adsl)
  haven::write_xpt(x, file.path(dir, "adpc.xpt"), version = 5, name = "ADPC", label = attr(x, "label"))
}

# One sample study (`kind`: its folder in inst/sample) made in a studies
# folder
.sample_make <- function(kind, root, run, study_id, title, compound, phase,
                         description, short_title, home, series = NULL) {
  src <- system.file("sample", kind, package = "tflplanner")
  if (!nzchar(src)) stop("The sample study is not installed.", call. = FALSE)
  answer <- identical(kind, .sample_id)
  if (answer && !requireNamespace("haven", quietly = TRUE)) {
    stop("The sample study's data are SAS transport files: install the haven package ",
         "(install.packages(\"haven\")).", call. = FALSE)
  }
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
  # (the finished sample's results are put in after its programs: they are
  # no part of its SPEC)
  files <- list.files(src, recursive = TRUE, all.files = TRUE)
  files <- files[!grepl("^results[.]zip$", files)]
  for (f in files) {
    to <- if (identical(f, paste0(kind, ".Rproj"))) paste0(study_id, ".Rproj") else f
    dir.create(file.path(path, dirname(to)), recursive = TRUE,
               showWarnings = FALSE)
    file.copy(file.path(src, f), file.path(path, to))
  }
  for (d in study_layout()) {
    dir.create(file.path(path, d), recursive = TRUE, showWarnings = FALSE)
  }
  rproj <- file.path(path, paste0(study_id, ".Rproj"))
  if (!file.exists(rproj)) writeLines(.rproj, rproj)
  # the finished sample's data: the AI sample's, written by the same code
  if (answer) {
    adam <- file.path(path, study_layout()[["adam"]])
    .ai_sample_write_adam(adam)
    .sample_write_adrs(adam)
    .sample_write_adpc(adam)
  }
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
    if (answer) {
      .sample_series_copy(path, series)
    } else {
      invisible(tfl_copy_templates(path))
    }
    s <- register_study(path, home)
    if (!answer) s <- .sample_study_words(s)
    save_study(s, home = home)
  }, error = function(e) {
    # (the series chosen beside it says a file another way: its own words)
    if (inherits(e, "tflspec_series_differ")) stop(e)
    lang <- .console_language()
    stop(.pair_condition(tr("The installed tflspec does not read tflplanner's own sample study.", lang),
                         detail = conditionMessage(e), lang = lang))
  })
  # (results that cannot be put in leave no study either)
  if (answer && run) .sample_place_results(s, src)
  made <- TRUE
  if (answer) {
    if (run) message("The sample study's results are in place: its reports are made and current.")
  } else if (run) {
    miss <- .sample_missing()
    if (length(miss)) {
      message("The sample study is in place; to make its ARD and reports, ",
              "install ", paste(miss, collapse = ", "),
              " and run it from the app (Results: official run).")
    } else {
      message("Making the sample study's ARD and reports (one to two minutes) ...")
      b <- run_batch(s, c("ard", "tfl"))
      message(if (b$ok) "Done: " else "Done, with errors: ",
              sum(b$result$status == "OK"), " of ", nrow(b$result),
              " programs ran without error (", b$batch, ").")
    }
  }
  message("The sample study: ", path)
  invisible(s)
}

# The finished sample's copy of the series (spec/series/tflspec_v1): the
# installed tflspec's series, copied as every study's is
# (tfl_copy_templates()) and left as it is; `also`, a series copied beside
# it, for reports to be added from.  Nothing of the series is kept
# in tflplanner: what the sample's pages need beyond the series stands in
# its own SPEC.
.sample_series <- "tflspec_v1"

.sample_series_copy <- function(path, also = NULL) {
  for (s in unique(c(.sample_series, also))) tfl_copy_templates(path, series = s)
  invisible()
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
.sample_min <- c(broom = "1.0.8", broom.helpers = "1.17.0", purrr = "1.0.1")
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
  s$planner <- set_ard_rows(s$planner, "study", "", st)
  if (is.na(s$planner$setup)) s$planner <- set_study_setup_text(s$planner, .sample_setup_code)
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

# ---- the finished sample's results -------------------------------------------
#
# inst/sample/DMY-001-SAMPLE/results.zip holds what one official run of the
# reports made: ard/report/<id>.rds and <id>.csv (a report's ARD and its
# record) and tfl/<file>.rtf.  (One zip: about a fifth of the size; unpacked
# here with utils::unzip().  The time in the footers is the fixed one of the
# build, so that a rebuild without a change gives the same file.)  create_sample_study() puts them where an
# official run leaves them, in a batch folder (runs/<date>_<time>_all/), and
# writes the fingerprints of THIS study's files into the records, with the
# functions the app reads them with: the definition's (.ard_hash_now()), the
# setup's (.study_setup_hash(), .report_setup_hash()) and the programs'
# md5s.  A report is then "current" because it is, not because a file says
# so: change a report's SPEC and only that report is to be made again.
# Which reports there are is read from the study's SPEC, never listed here.

# ---- the program's path in the pages --------------------------------------------
#
# The series' page footer names the program that made the page by its full
# path on the PC (rtfreporter's {PROGRAM_FULL}): the run's own copy of the
# program, <study>/runs/<run>/programs/tfl/<program>.  A shipped page cannot
# hold the path of the PC it was built on: the build
# (data-raw/make-sample-study.R) writes a mark in its place,
# "@RUN@/programs/tfl/<program>", and create_sample_study() writes the path
# of the run's folder it makes in the mark's place when it unpacks the
# results, and puts the programs there as a run does.  The page is then what
# a run of the report in that study prints.  The path is made and escaped by
# rtfreporter's own functions (a blank, a letter that is not ASCII, the
# separators of Windows), as in a run.
.sample_path_mark <- function(rel) paste0("@RUN@/", rel)

# A program's full path as rtfreporter writes it into a page
.sample_path_rtf <- function(root, rel) {
  full <- utils::getFromNamespace(".full_path", "rtfreporter")
  esc <- utils::getFromNamespace(".rtf_escape", "rtfreporter")
  esc(full(file.path(root, rel)))
}

# In a result's file: the mark in place of the path (`to = "mark"`, the
# build) or the path in place of the mark (`to = "path"`, a study made).
# The file's other bytes stay as they are.  Gives the number of places.
.sample_path_swap <- function(file, root, rel, to = c("path", "mark")) {
  to <- match.arg(to)
  txt <- rawToChar(readBin(file, "raw", file.size(file)))
  pair <- c(.sample_path_rtf(root, rel), .sample_path_mark(rel))
  if (identical(to, "path")) pair <- rev(pair)
  n <- lengths(regmatches(txt, gregexpr(pair[1L], txt, fixed = TRUE, useBytes = TRUE)))
  if (n) writeBin(charToRaw(gsub(pair[1L], pair[2L], txt, fixed = TRUE, useBytes = TRUE)), file)
  n
}

.sample_place_results <- function(study, src) {
  p <- study$planner
  root <- study$path
  lay <- study_layout()
  res <- tempfile("sample-results")
  dir.create(res)
  on.exit(unlink(res, recursive = TRUE), add = TRUE)
  utils::unzip(file.path(src, "results.zip"), exdir = res)
  ids <- p$outputs$output_id
  info <- lapply(stats::setNames(ids, ids), function(id) report_info(p, id))
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S_all")
  d <- file.path(root, lay[["runs"]], stamp)
  ard_dir <- file.path(d, "output", "ard", "report")
  tfl_dir <- file.path(d, lay[["tfl"]])
  for (x in c(ard_dir, tfl_dir)) dir.create(x, recursive = TRUE, showWarnings = FALSE)
  copy <- function(from, to) {
    if (!isTRUE(file.copy(from, to, overwrite = TRUE))) {
      stop("Could not copy the sample study's result ", from, " to ", to, ".", call. = FALSE)
    }
  }
  # the reports' ARDs, with their records as THIS study's functions read them
  rds <- list.files(file.path(res, "ard", "report"), "[.]rds$", full.names = TRUE)
  ard_ids <- ids[ids %in% sub("[.]rds$", "", basename(rds))]
  setup <- .study_setup_present(root)
  recs <- lapply(ard_ids, function(id) {
    copy(file.path(res, "ard", "report", paste0(id, ".rds")), ard_dir)
    r <- utils::read.csv(file.path(res, "ard", "report", paste0(id, ".csv")),
                         colClasses = "character")
    r$definition <- .ard_hash_now(study, id)
    for (k in c("company", "setup", "user")) {
      r[[k]] <- if (k %in% names(setup)) .setup_md5(setup[[k]]) else ""
    }
    utils::write.csv(r, file.path(ard_dir, paste0(id, ".csv")), row.names = FALSE)
    r
  })
  if (length(recs)) {
    saveRDS(do.call(dplyr::bind_rows, lapply(file.path(ard_dir, paste0(ard_ids, ".rds")), readRDS)),
            file.path(d, "output", "ard", "ard.rds"))
    utils::write.csv(do.call(rbind, recs), file.path(d, "output", "ard", "ard_status.csv"),
                     row.names = FALSE)
  }
  # the reports' RTFs, and the study setup each was made with
  now <- .report_setup_hash(root)
  built <- utils::read.csv(file.path(res, "tfl", .report_status_name), colClasses = "character")
  built <- built[match(ids, built$output_id), , drop = FALSE]
  built$output_id <- ids
  built$setup <- now
  # (the ARD a figure was made from, as its program records it in a run: its
  # definition as this study has it)
  built$ard <- vapply(ids, function(id) {
    reads <- tryCatch(.fig_ard_reads(p, id), error = function(e) character())
    if (length(reads)) .ard_hash_now(study, reads[[1L]]) else ""
  }, "")
  # (a report's file as the study names it: relative to a run's folder; its
  # footer names the run's copy of its program, which is put there as a run does)
  dir.create(file.path(d, lay[["programs_tfl"]]), recursive = TRUE, showWarnings = FALSE)
  for (id in ids) {
    rel <- file.path(lay[["programs_tfl"]], info[[id]]$program)
    copy(file.path(root, rel), file.path(d, rel))
    copy(file.path(res, "tfl", basename(info[[id]]$file)), file.path(d, info[[id]]$file))
    .sample_path_swap(file.path(d, info[[id]]$file), d, rel, "path")
  }
  utils::write.csv(built, file.path(tfl_dir, .report_status_name), row.names = FALSE)
  # the run's record: what ran (the programs' md5s), and the batch's end
  prog <- function(part, id) file.path(lay[[paste0("programs_", part)]],
                                       if (part == "tfl") info[[id]]$program else paste0(id, ".R"))
  Sys.sleep(1)  # the run ends after the programs' files, by their times
  t0 <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  row <- function(part, id) {
    f <- prog(part, id)
    data.frame(part = part, program = f, output_id = id, status = "OK", errors = 0L, warnings = 0L,
               note = "", started = t0, seconds = 0, md5 = unname(tools::md5sum(file.path(root, f))),
               log = NA_character_,
               empty = if (part == "tfl") built$empty[match(id, built$output_id)] else "",
               stringsAsFactors = FALSE)
  }
  rows <- do.call(rbind, c(lapply(ard_ids, function(id) row("ard", id)),
                           lapply(ids, function(id) row("tfl", id))))
  utils::write.csv(rows, file.path(d, "run.csv"), row.names = FALSE)
  writeLines(c(paste("Batch    :", stamp),
               "Kind     : run",
               paste("Study    :", study$meta$study_id),
               "Runs     : ard, tfl",
               paste("Started  :", t0),
               paste("Finished :", t0),
               "Source   : the sample study's shipped results",
               paste0("Result   : ", nrow(rows), " of ", nrow(rows), " program(s) without error"),
               "Errors   : 0",
               "Warnings : 0",
               "Verified : yes"),
             file.path(d, "batch.txt"))
  invisible(d)
}
