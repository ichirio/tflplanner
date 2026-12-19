#' Combine an official run's reports into one RTF with a table of contents
#'
#' `combine_batch()` puts the RTF files an official run made into one RTF
#' file, a table of contents first (spec 5-7): the study's reports in its
#' TOC's order, each line the report's number and title.  The SPEC's part --
#' which reports, their order and TOC lines -- is
#' [tflspec::tfl_combine_rtf()]'s; this function picks the run, leaves out
#' what it did not make well and keeps the file with the run.
#'
#' * **The reports:** every report of the study that the run made, or only
#'   those of a report set (`set`, [batch_sets()]).
#' * **Left out, and said:** a report the run did not make, and a report
#'   whose program failed in the run (its `run.csv`), even if it left a file.
#' * **The file:** in the run's folder, `runs/<run>/output/`, named
#'   `combined.rtf` (`combined_<set>.rtf` for a set) unless `file` names
#'   another.  The run's `batch.txt` gets a line `Combined :` naming it.
#'
#' @param study The study ([open_study()]).
#' @param batch The run's folder name ([list_batches()]); `NULL`: the newest
#'   official run that made reports.
#' @param set `NULL`: every report the run made.  A report set's name: only
#'   its reports.
#' @param file The combined file's name in the run's `output/` folder (or a
#'   full path); `NULL`: `combined.rtf` (`combined_<set>.rtf`).
#' @param overwrite Whether an existing file may be written over.
#' @return Invisibly, [tflspec::tfl_combine_rtf()]'s result -- `file`,
#'   `included` (the reports in it, in order) and `missing` (those without
#'   an RTF) -- with `failed`: the output ids whose program failed in the
#'   run (left out), and `batch`, the run's folder name.
#' @seealso [run_batch()], [list_batches()]
#' @examples
#' \donttest{
#' home <- tempfile()
#' old <- options(tflplanner.home = home)
#' setup_tflplanner(studies_root = file.path(home, "studies"))
#' s <- create_study("CMB", series = "tflspec_v1",
#'                   planner = add_output(new_planner(), "T-1"))
#' # (an official run's folder as run_batch() leaves it: here, made by hand)
#' b <- file.path(s$path, "runs", "20260101_100000_report")
#' dir.create(file.path(b, "output", "tfl"), recursive = TRUE)
#' writeLines(c("part,program,status", "tfl,programs/tfl/T-1.R,OK"),
#'            file.path(b, "run.csv"))
#' writeLines("Finished : 2026-01-01 10:00:00", file.path(b, "batch.txt"))
#' # with no RTF in it, there is nothing to combine
#' try(combine_batch(s, "20260101_100000_report"))
#' options(old)
#' }
#' @export
combine_batch <- function(study, batch = NULL, set = NULL, file = NULL, overwrite = TRUE) {
  d <- list_batches(study)
  d <- d[d$what %in% c("report", "all") & d$kind %in% "run", , drop = FALSE]
  if (is.null(batch)) {
    d <- d[!d$state %in% c("running", "incomplete"), , drop = FALSE]
    if (!nrow(d)) stop("combine_batch(): the study has no official run that made reports.",
                       call. = FALSE)
    batch <- d$batch[1L]
  }
  i <- match(batch, d$batch)
  if (is.na(i)) {
    stop(sprintf("combine_batch(): no official run %s that made reports (list_batches()).",
                 batch), call. = FALSE)
  }
  dir <- d$path[i]
  if (is.null(file)) file <- paste0("combined", if (!is.null(set)) paste0("_", set), ".rtf")
  out <- if (grepl("^(/|[A-Za-z]:)", file)) file else file.path(dir, "output", file)
  rtf <- .combine_run_rtfs(study, dir, exclude = out)
  res <- tflspec::tfl_combine_rtf(study$path, rtf$files, set = set, output_file = out,
                                  overwrite = overwrite)
  res$failed <- intersect(rtf$failed, res$missing$output_id %||% character())
  if (length(res$failed)) {
    message(sprintf("combine_batch(): left out, their programs failed in the run: %s.",
                    paste(res$failed, collapse = ", ")))
  }
  res$batch <- batch
  .combine_note(dir, res)
  invisible(res)
}

# The RTF files an official run made well: the run's output/ folder's RTFs
# but `exclude` and the files combined from it before (its batch.txt's
# `Combined :` lines) and those of the reports whose
# program failed in the run (run.csv: a report's status not OK) -- a failed
# program may leave a file.  A list: `files`, `failed` (output ids).
.combine_run_rtfs <- function(study, dir, exclude = character()) {
  files <- list.files(file.path(dir, "output"), pattern = "\\.rtf$", recursive = TRUE,
                      full.names = TRUE, ignore.case = TRUE)
  norm <- function(f) tolower(normalizePath(f, "/", mustWork = FALSE))
  # (and every file combined from the run before: its batch.txt names them)
  bt <- file.path(dir, "batch.txt")
  done <- if (file.exists(bt)) grep("^Combined : ", readLines(bt, warn = FALSE), value = TRUE)
  done <- sub("^Combined : [0-9-]+ [0-9:]+ (.*) \\([0-9]+ reports.*$", "\\1", done)
  done <- ifelse(grepl("^(/|[A-Za-z]:)", done), done, file.path(dir, done))
  files <- files[!norm(files) %in% norm(c(exclude, done))]
  run <- tryCatch(utils::read.csv(file.path(dir, "run.csv"), colClasses = "character"),
                  error = function(e) NULL)
  failed <- character()
  if (is.data.frame(run) && all(c("part", "output_id", "status") %in% names(run))) {
    failed <- unique(run$output_id[run$part %in% "tfl" & !run$status %in% "OK"])
    # (their RTFs by the name the report's program writes)
    x <- study$planner
    rtf <- vapply(failed, function(id) tryCatch(report_info(x, id)$file %||% NA_character_,
                                                error = function(e) NA_character_), "")
    gone <- tolower(basename(rtf[!is.na(rtf)]))
    files <- files[!tolower(basename(files)) %in% gone]
  }
  list(files = files, failed = failed)
}

# The run's record of a combined file: a `Combined :` line in its batch.txt
# (when, the file in the run's folder, how many reports, those left out)
.combine_note <- function(dir, res) {
  bt <- file.path(dir, "batch.txt")
  if (!file.exists(bt)) return(invisible())
  root <- paste0(normalizePath(dir, "/", mustWork = FALSE), "/")
  f <- normalizePath(res$file, "/", mustWork = FALSE)
  rel <- if (startsWith(f, root)) substring(f, nchar(root) + 1L) else f
  miss <- res$missing$output_id %||% character()
  line <- sprintf("Combined : %s %s (%d reports%s)", format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                  rel, NROW(res$included),
                  if (length(miss)) paste0("; left out: ", paste(miss, collapse = ", ")) else "")
  cat(line, "\n", file = bt, sep = "", append = TRUE)
  invisible(line)
}

# ---- the Runs tab: the combining in an R process of its own (8-7-7) -------

# The combinings going on, by run folder: the process and its files
.combine_jobs <- new.env(parent = emptyenv())

# A run's reports combined in the background: the process started (its
# result written to an .rds the app reads when it ends)
.combine_bg_start <- function(study, batch, set = NULL) {
  key <- paste(study$path, batch)
  if (.combine_bg_busy(key)) stop("The reports of ", batch, " are being combined.", call. = FALSE)
  tmp <- tempfile("combine")
  dir.create(tmp)
  opts <- options()
  opts <- opts[grepl("^(tflplanner|tflspec|rtfreporter)[.]", names(opts)) &
                 !vapply(opts, is.function, NA)]
  saveRDS(list(path = study$path, batch = batch, set = set, options = opts,
               out = file.path(tmp, "result.rds")), file.path(tmp, "in.rds"))
  writeLines(c(
    "inp <- readRDS(commandArgs(TRUE)[1L])",
    "options(inp$options)",
    "msgs <- character()",
    "res <- withCallingHandlers(",
    "  tryCatch(tflplanner::combine_batch(tflplanner::open_study(inp$path), inp$batch, set = inp$set),",
    "           error = function(e) list(error = conditionMessage(e))),",
    "  message = function(m) { msgs <<- c(msgs, trimws(conditionMessage(m))); invokeRestart('muffleMessage') })",
    "res$messages <- msgs",
    "saveRDS(res, inp$out)"), file.path(tmp, "combine.R"))
  px <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("--no-init-file", "--no-environ", file.path(tmp, "combine.R"), file.path(tmp, "in.rds")),
    wd = study$path,
    env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
    stdout = NULL, stderr = "|", cleanup = TRUE)
  .combine_jobs[[key]] <- list(px = px, tmp = tmp, batch = batch, set = set)
  invisible(key)
}

.combine_bg_busy <- function(key) {
  j <- .combine_jobs[[key]]
  !is.null(j) && j$px$is_alive()
}

# A combining that has ended: its result (combine_batch()'s, or `error`),
# the job forgotten and its files removed; NULL while it goes on
.combine_bg_result <- function(key) {
  j <- .combine_jobs[[key]]
  if (is.null(j) || j$px$is_alive()) return(NULL)
  f <- file.path(j$tmp, "result.rds")
  res <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL)
  if (is.null(res)) {
    err <- tryCatch(paste(j$px$read_all_error(), collapse = " "), error = function(e) "")
    res <- list(error = if (nzchar(trimws(err))) trimws(err) else "the R process ended with no result")
  }
  res$batch <- res$batch %||% j$batch
  unlink(j$tmp, recursive = TRUE)
  rm(list = key, envir = .combine_jobs)
  res
}
