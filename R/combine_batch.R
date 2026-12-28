#' Combine an official run's reports into one RTF with a table of contents
#'
#' `combine_batch()` puts RTF files an official run made into one RTF file
#' (spec 5-7): the reports chosen, in the order given, with a cover page, a
#' table of contents and the book's page number if asked.
#' [combine_batch_reports()] lists what a run can combine: the study's
#' reports in its TOC's order, each with its number, title and whether the
#' run made it well.  The SPEC's part -- the TOC's order, its lines, a report
#' set's reports -- is [tflspec::tfl_combine_rtf()]'s; these functions pick
#' the run, leave out what it did not make well and keep the file with the
#' run.  The titles, numbers and order are those of the run: the SPEC is
#' the copy in the run's folder, not the study's as it is now (which is read
#' only when the run has no copy, or one tflspec no longer reads).
#'
#' * **Not combined, and said:** a report the run did not make, and a report
#'   whose program failed in the run (its `run.csv`), even if it left a file.
#' * **The file:** in the run's folder, `runs/<run>/output/`, named
#'   `combined.rtf` unless `file` names another.  The run's `batch.txt` gets
#'   a line `Combined :` naming it.
#'
#' @param study The study ([open_study()]).
#' @param batch The run's folder name ([list_batches()]); `NULL`: the newest
#'   official run that made reports.
#' @param output_ids The reports to combine, in their order; `NULL`: every
#'   report the run made well (or a report set's: `set`), in the TOC's order.
#'   A report the run did not make well is an error.
#' @param set A report set's name ([batch_sets()]): with `output_ids = NULL`,
#'   only its reports.
#' @param file The combined file's name in the run's `output/` folder (or a
#'   full path).
#' @param overwrite Whether an existing file may be written over.
#' @param cover `NULL` (no cover page) or `list(title, subtitle, date,
#'   version)` ([rtfreporter::assemble_rtf()]'s `cover`).
#' @param toc Whether the file starts with a table of contents.
#' @param toc_title The table of contents' heading; `NULL`: rtfreporter's.
#' @param book_page The text put into every `{BOOK_PAGE}` slot of the
#'   reports: the book's page number, e.g. `"Page {AUTO_PAGE} of
#'   {AUTO_TOTAL_PAGES}"`; `NULL`: none (the slots stay empty).  Not given:
#'   [tflspec::tfl_combine_rtf()]'s, the book's page number (spec 5-7-6).
#'   A report with no slot is not changed.
#' @return `combine_batch()`: invisibly, [tflspec::tfl_combine_rtf()]'s
#'   result -- `file`, `included` (the reports in it, in order) -- with
#'   `batch`, the run's folder name.  `combine_batch_reports()`: a data frame,
#'   one row a report in the TOC's order -- `output_id`, `number`, `title`,
#'   `state` (`"ok"`, `"not made"`, `"failed"`) and `in_set` (whether `set`
#'   has it; all `TRUE` without one); its attribute `spec` says whose SPEC
#'   was read, `"run"` or `"study"`.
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
#' writeLines(c("part,program,output_id,status", "tfl,programs/tfl/T-1.R,T-1,OK"),
#'            file.path(b, "run.csv"))
#' writeLines("Finished : 2026-01-01 10:00:00", file.path(b, "batch.txt"))
#' # the run made no RTF: nothing it can combine
#' combine_batch_reports(s, "20260101_100000_report")
#' options(old)
#' }
#' @export
combine_batch <- function(study, batch = NULL, output_ids = NULL, set = NULL,
                          file = "combined.rtf", overwrite = TRUE, cover = NULL,
                          toc = TRUE, toc_title = NULL, book_page) {
  dir <- .combine_run_dir(study, batch)
  out <- if (grepl("^(/|[A-Za-z]:)", file)) file else file.path(dir, "output", file)
  rows <- combine_batch_reports(study, basename(dir), set = set)
  ok <- rows$output_id[rows$state == "ok"]
  if (is.null(output_ids)) output_ids <- ok[ok %in% rows$output_id[rows$in_set]]
  bad <- setdiff(output_ids, ok)
  if (length(bad)) {
    st <- rows$state[match(bad, rows$output_id)]
    stop(sprintf("combine_batch(): the run %s did not make these well: %s.", basename(dir),
                 paste(sprintf("%s (%s)", bad, ifelse(is.na(st), "not a report", st)),
                       collapse = ", ")), call. = FALSE)
  }
  if (!length(output_ids)) stop("combine_batch(): no report to combine.", call. = FALSE)
  rtf <- .combine_run_rtfs(study, dir, exclude = out)
  # (toc_title NULL: tflspec's default, rtfreporter's)
  args <- list(if (identical(attr(rows, "spec"), "run")) dir else study$path, rtf$files, output_ids = output_ids, output_file = out,
               overwrite = overwrite, cover = cover, toc = toc)
  if (!is.null(toc_title)) args$toc_title <- toc_title
  # (not given: tflspec's default, the book's page number; NULL: none)
  if (!missing(book_page)) args["book_page"] <- list(book_page)
  res <- do.call(tflspec::tfl_combine_rtf, args)
  res$batch <- basename(dir)
  # (of the reports it is made for, those the run left out: said, and noted)
  res$not_run <- intersect(.run_left_out(dir), if (is.null(set)) rows$output_id else rows$output_id[rows$in_set])
  if (length(res$not_run)) {
    message(sprintf("Not in the combined file: %d report(s) the run left out: %s.", length(res$not_run),
                    paste(res$not_run, collapse = ", ")))
  }
  .combine_note(dir, res, spec = attr(rows, "spec"))
  invisible(res)
}

#' @rdname combine_batch
#' @export
combine_batch_reports <- function(study, batch = NULL, set = NULL) {
  dir <- .combine_run_dir(study, batch)
  rtf <- .combine_run_rtfs(study, dir)
  got <- .combine_spec_rows(study, dir, rtf$files)
  r <- got$rows
  # (a report set is the study's as it is now: it chooses, it is not printed)
  if (!is.null(set)) {
    sets <- batch_sets(study$planner)
    if (!set %in% names(sets)) {
      stop(sprintf("combine_batch_reports(): no report set %s in the study (batch_sets()).", set),
           call. = FALSE)
    }
    r$in_set <- r$output_id %in% sets[[set]]
  }
  state <- ifelse(r$output_id %in% rtf$failed, "failed", ifelse(is.na(r$rtf), "not made", "ok"))
  out <- data.frame(output_id = r$output_id, number = r$number, title = r$title, state = state,
                    in_set = if (is.null(r$in_set)) rep(TRUE, nrow(r)) else r$in_set,
                    stringsAsFactors = FALSE)
  attr(out, "spec") <- got$spec
  out
}

# What a run's reports are (tflspec::tfl_combine_rtf()'s rows, no file
# made).  A run is of its time -- a title changed since is not on its pages
# --, so the SPEC read is the copy in the run's folder; a report the study
# got since comes last, with no RTF: not made in the run.  `spec`: "run", or
# "study" when the run has no copy or one this tflspec does not read.
.combine_spec_rows <- function(study, dir, files) {
  # (a run that made no RTF: tflspec wants a folder or files, so an empty
  # folder stands for none)
  if (!length(files)) {
    none <- tempfile("no-rtf-")
    dir.create(none)
    on.exit(unlink(none, recursive = TRUE), add = TRUE)
    files <- none
  }
  read <- function(path) {
    suppressMessages(tflspec::tfl_combine_rtf(path, files, output_file = NULL))$rows
  }
  own <- file.exists(file.path(dir, "study.yml")) &&
    dir.exists(file.path(dir, study_layout()[["spec"]])) &&
    !is.null(tryCatch(suppressWarnings(suppressMessages(tflspec::tfl_read_study_spec(dir))),
                      error = function(e) NULL))
  # (a form this tflspec refuses may show only when the reports are read)
  r <- if (own) tryCatch(read(dir), tflspec_spec_form = function(e) NULL)
  if (is.null(r)) return(list(rows = read(study$path), spec = "study"))
  since <- setdiff(study$planner$outputs$output_id, r$output_id)
  if (length(since)) {
    now <- read(study$path)
    now <- now[now$output_id %in% since, , drop = FALSE]
    now$rtf <- rep(NA_character_, nrow(now))
    r <- rbind(r, now)
    rownames(r) <- NULL
  }
  list(rows = r, spec = "run")
}

# The folder of an official run that made reports (`batch`; NULL: the newest
# that has ended)
.combine_run_dir <- function(study, batch = NULL) {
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
  d$path[i]
}

# A run's list of reports (combine_batch_reports()), kept for the R
# session: working it out reads every report's titles (seconds for 200), and
# it changes only when the run's files or the study's reports do -- the
# stamp: their files' sizes and times
.combine_rows_cache <- new.env(parent = emptyenv())

.combine_rows_stamp <- function(study, batch) {
  dir <- file.path(study$path, "runs", batch)
  f <- c(list.files(file.path(study$path, "spec"), recursive = TRUE, full.names = TRUE),
         file.path(dir, c("run.csv", "batch.txt")),
         list.files(file.path(dir, "output"), pattern = "[.]rtf$", recursive = TRUE, full.names = TRUE))
  i <- file.info(f, extra_cols = FALSE)
  paste(f, i$size, format(i$mtime, "%Y%m%d%H%M%OS3"), collapse = "|")
}

.combine_rows_cached <- function(study, batch) {
  x <- .combine_rows_cache[[paste(study$path, batch)]]
  if (!is.null(x) && identical(x$stamp, .combine_rows_stamp(study, batch))) x$rows
}

.combine_rows_keep <- function(study, batch, rows, stamp) {
  .combine_rows_cache[[paste(study$path, batch)]] <- list(stamp = stamp, rows = rows)
  invisible(rows)
}

# The RTF files an official run made well: the run's output/ folder's RTFs
# but `exclude` and the files combined from it before (its batch.txt's
# `Combined :` lines) and those of the reports whose
# program failed in the run (run.csv: a report's status not OK) -- a failed
# program may leave a file -- or whose ARD did, one analysis of it included:
# the report list says "error" of these too (.run_ard_failed()).  A list: `files`, `failed` (output ids).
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
    failed <- union(failed, .run_ard_failed(study, dir, unique(run$output_id[run$part %in% "tfl"])))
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
.combine_note <- function(dir, res, spec = "run") {
  bt <- file.path(dir, "batch.txt")
  if (!file.exists(bt)) return(invisible())
  root <- paste0(normalizePath(dir, "/", mustWork = FALSE), "/")
  f <- normalizePath(res$file, "/", mustWork = FALSE)
  rel <- if (startsWith(f, root)) substring(f, nchar(root) + 1L) else f
  miss <- res$missing$output_id %||% character()
  line <- sprintf("Combined : %s %s (%d reports%s%s)", format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                  rel, NROW(res$included),
                  paste0("", if (length(miss)) paste0("; left out: ", paste(miss, collapse = ", ")),
                         if (length(res$not_run)) paste0("; not run: ", paste(res$not_run, collapse = ", "))),
                  if (identical(spec, "study")) "; titles and numbers of the study's SPEC at this time" else "")
  .write_lf(line, bt, append = TRUE)
  invisible(line)
}

# ---- the Runs tab: the combining in an R process of its own (8-7-7) -------

# The combinings going on, by run folder: the process and its files
.combine_jobs <- new.env(parent = emptyenv())

# A run's reports combined in the background: the process started (its
# result written to an .rds the app reads when it ends)
.combine_bg_start <- function(study, batch, args = list(), mode = c("combine", "rows")) {
  mode <- match.arg(mode)
  key <- paste(c(study$path, batch, if (identical(mode, "rows")) "rows"), collapse = " ")
  if (.combine_bg_busy(key)) {
    if (identical(mode, "rows")) return(invisible(key))
    stop("The reports of ", batch, " are being combined.", call. = FALSE)
  }
  tmp <- tempfile("combine")
  dir.create(tmp)
  opts <- options()
  opts <- opts[grepl("^(tflplanner|tflspec|rtfreporter)[.]", names(opts)) &
                 !vapply(opts, is.function, NA)]
  saveRDS(list(path = study$path, batch = batch, args = args, mode = mode, options = opts,
               out = file.path(tmp, "result.rds")), file.path(tmp, "in.rds"))
  writeLines(c(
    "inp <- readRDS(commandArgs(TRUE)[1L])",
    "options(inp$options)",
    "msgs <- character()",
    "res <- withCallingHandlers(",
    "  tryCatch(if (identical(inp$mode, 'rows'))",
    "             list(rows = tflplanner::combine_batch_reports(tflplanner:::.open_when_saved(inp$path), inp$batch)) else",
    "             do.call(tflplanner::combine_batch, c(list(tflplanner:::.open_when_saved(inp$path), inp$batch), inp$args)),",
    "           error = function(e) list(error = conditionMessage(e))),",
    "  message = function(m) { msgs <<- c(msgs, trimws(conditionMessage(m))); invokeRestart('muffleMessage') })",
    "res$messages <- msgs",
    "saveRDS(res, inp$out)"), file.path(tmp, "combine.R"))
  px <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("--no-init-file", "--no-environ", file.path(tmp, "combine.R"), file.path(tmp, "in.rds")),
    wd = study$path,
    env = .child_r_env(),
    stdout = NULL, stderr = "|", cleanup = TRUE)
  .combine_jobs[[key]] <- list(px = px, tmp = tmp, batch = batch)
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
