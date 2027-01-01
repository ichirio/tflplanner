# fetch_ard() (R/assist.R) in two halves, so that the screen is free while its R runs (8-7-7-1).
# .fetch_ard_start(study, output_id, timeout, home) starts the run -> a job (list: w, tmp, id, print, ...).
# .fetch_ard_going(job) FALSE: .fetch_ard_finish(job) -> fetch_ard()'s meta, kept in `home`; a failed run stops.
# .fetch_ard_drop(job): a job no longer wanted is stopped, nothing of it stays.
# `make = FALSE`: the study's kept rows only, as when another report is opened: no ARD is made and no
# code of the report's own is run; with none kept it stops (class "tflplanner_no_kept_ard"), and an
# error of the reading is the one it stops with.
.fetch_ard_start <- function(study, output_id, timeout = 300, home = tflplanner_home(), make = TRUE) {
  p <- study$planner
  o <- p$outputs[p$outputs$output_id == output_id, , drop = FALSE]
  # its data step's own code (its datasets and its ARD read first), or the
  # ARD its definition makes
  ard_code <- if (.is_code_step(p, output_id, "data")) {
    paste(c(.code_inputs(p, output_id), step_code(p, output_id, "data")), collapse = "\n")
  } else .ard_code_of(p, output_id)
  if (!nrow(o) || is.na(ard_code)) {
    stop("Report '", output_id, "' has no ARD code yet.", call. = FALSE)
  }
  from_definition <- .ard_from_definition(p, output_id)
  if (!make && !from_definition) stop(.no_kept_ard(output_id))
  # (what it is made from, before it is made: a file replaced meanwhile
  # leaves it outdated)
  print <- .ard_print(study, output_id)
  tmp <- tempfile("fetch")
  dir.create(tmp)
  # (taken away here when no run starts; else when the run's result is read)
  started <- FALSE
  on.exit(if (!started) unlink(tmp, recursive = TRUE), add = TRUE)
  f_ard <- file.path(tmp, "ard.R")
  f_proc <- file.path(tmp, "process.R")
  f_out <- file.path(tmp, "out.rds")
  q <- function(x) encodeString(normalizePath(x, "/", FALSE), quote = "\"")
  # its data is its part of the study ARD: those rows while they are the
  # definition's as it is now; else the report's ARD made here (its ARD
  # program's code, the study ARD left alone), and its data code reads that
  made <- "here"
  rows <- NULL
  f_make <- NULL
  if (from_definition) {
    # safe: one that cannot be read is made anew, where it may be; else the error is said
    none <- function(e) if (make) NULL else stop(e)
    st <- tryCatch(.ard_status(study, only = output_id), error = none)
    where <- .ard_rows_where(study, output_id, st)
    if (!is.na(where)) {
      rows <- tryCatch(study_ard_rows(study, output_id), error = none)
    }
    if (!make && !NROW(rows)) stop(.no_kept_ard(output_id))
    if (!is.null(rows) && nrow(rows)) {
      made <- "study"
      # (the code reads these rows from a file of its own in place of the
      # study ARD's: they may be the latest official run's, and the working
      # file may be written again meanwhile)
      f_rows <- file.path(tmp, "study_ard.rds")
      saveRDS(rows, f_rows)
      ard_code <- gsub(.path_lit(.report_ard_rel(output_id)),
                       encodeString(normalizePath(f_rows, "/", FALSE), quote = "\""),
                       ard_code, fixed = TRUE)
    } else {
      rows <- NULL
      print <- .ard_print(study, output_id, own = TRUE)
      f_make <- file.path(tmp, "make_ard.R")
      f_made <- file.path(tmp, "ard_made.rds")
      f_objs <- file.path(tmp, "objects.rds")
      code <- .ard_spec_code(.with_figures(.ard_spec_last(p$ard), p), output_id = output_id, save = FALSE,
                             dir = study$path, codelists = .study_codelists(p, output_id))
      writeLines(enc2utf8(c(code, sprintf("saveRDS(ard, %s)", q(f_made)))), f_make,
                 useBytes = TRUE)
      ard_code <- .fill_template("table_data", p, output_id,
                                 ard = normalizePath(f_made, "/", FALSE))
    }
  }
  # the report's id first, as its program has it (a template reads it)
  writeLines(enc2utf8(c(.report_id_line(output_id),
                        .code_block(ard_code))), f_ard, useBytes = TRUE)
  # (the normalization its program has: a hierarchical analysis's terms
  # and the any-event row, so the builder sees the hierarchy)
  # (a Rework after the normalization, as the program has it; one that
  # leaves no `data` is the error the builder shows, as a run's)
  proc <- if (!is.na(o$process_code)) {
    tryCatch({
      .rework_need_data(o$process_code)
      .rework_lines(p, output_id, ard_code, o$process_code)
    }, error = function(e) sprintf("stop(%s)", .r_string(paste0(
      "tflplanner: the definition of ", output_id, " does not hold: ", conditionMessage(e)))))
  } else if (!.makes_data(ard_code)) .normalize_line(p, output_id) else ""
  writeLines(enc2utf8(proc), f_proc, useBytes = TRUE)
  # the functions the programs call (programs/study_helpers.R's)
  f_helpers <- file.path(tmp, "study_helpers.R")
  writeLines(tflspec::tfl_helpers_code(), f_helpers)
  script <- c(
    "suppressPackageStartupMessages(library(rtfreporter))",
    paste0("sys.source(", q(f_helpers), ", envir = globalenv())"),
    ".e <- new.env(parent = globalenv())",
    # the study's setup first, as the program runs it (tflspec#1038)
    .source_study_setup_line(".e", study, tmp),
    # (the report's ARD made next, in an environment of its own under the
    # setup's, as its ARD program runs after the setup: the series'
    # functions are there, #1297)
    # (its other objects glanced at there: the analysis step's list, #1290)
    if (!is.null(f_make)) c(
      ".mk <- new.env(parent = .e)",
      paste0("eval(parse(", q(f_make), ", encoding = \"UTF-8\"), envir = .mk)"),
      .glance_lines(".mk", .analysis_object_names(code), f_objs),
      "rm(.mk)"),
    paste0("eval(parse(", q(f_ard), ", encoding = \"UTF-8\"), envir = .e)"),
    ".res <- list(ard = get0(\"ard\", .e, inherits = FALSE), data = NULL,",
    "             error = NULL)",
    ".res$data <- tryCatch({",
    paste0("  eval(parse(", q(f_proc), ", encoding = \"UTF-8\"), envir = .e)"),
    "  get0(\"data\", .e, inherits = FALSE)",
    "}, error = function(e) { .res$error <<- conditionMessage(e); NULL })",
    # what the source data say about their columns: labels, and the order
    # of a column's values -- a factor's levels, or the values sorted by a
    # numeric companion column <name>N (TRT01A by TRT01AN)
    ".lab <- list(); .ord <- list()",
    "for (.n in ls(.e)) {",
    "  .d <- get(.n, envir = .e)",
    "  if (!is.data.frame(.d) || identical(.n, \"data\")) next",
    "  for (.c in names(.d)) {",
    "    .l <- attr(.d[[.c]], \"label\", exact = TRUE)",
    "    if (is.null(.lab[[.c]]) && is.character(.l) && length(.l) == 1L)",
    "      .lab[[.c]] <- .l",
    "    if (!is.null(.ord[[.c]])) next",
    "    if (is.factor(.d[[.c]])) { .ord[[.c]] <- levels(.d[[.c]]); next }",
    "    .cn <- paste0(.c, \"N\")",
    "    if (is.character(.d[[.c]]) && is.numeric(.d[[.cn]])) {",
    "      .u <- unique(data.frame(v = .d[[.c]], n = .d[[.cn]]))",
    "      .u <- .u[!is.na(.u$v), ]",
    "      .ord[[.c]] <- unique(.u$v[order(.u$n)])",
    "    }",
    "  }",
    "}",
    ".res$labels <- unlist(.lab); .res$orders <- .ord",
    paste0("saveRDS(.res, ", q(f_out), ")"))
  f_script <- file.path(tmp, "fetch.R")
  w <- .rscript_start(script, study$path, timeout, file = f_script)
  started <- TRUE
  list(w = w, tmp = tmp, study = study, id = output_id, home = home, rows = rows, made = made,
       print = print, out = f_out, made_file = if (!is.null(f_make)) f_made,
       objects = if (!is.null(f_make)) f_objs)
}

.no_kept_ard <- function(id) {
  structure(class = c("tflplanner_no_kept_ard", "error", "condition"),
            list(message = paste0("The ARD of '", id, "' is not made yet, or not up to date."), call = NULL))
}

# whether it still runs, within its time
.fetch_ard_going <- function(job) .rscript_going(job$w)

# ... its result: the ARD's meta kept in tflplanner's home, as fetch_ard()
# returns it; a run that failed, or was out of time, stops with its error
.fetch_ard_finish <- function(job) {
  # (asked too early: the run goes on, and can still be read)
  if (.fetch_ard_going(job)) {
    stop("The ARD of '", job$id, "' is still being made.", call. = FALSE)
  }
  on.exit(unlink(job$tmp, recursive = TRUE), add = TRUE)
  study <- job$study
  output_id <- job$id
  home <- job$home
  rows <- job$rows
  made <- job$made
  print <- job$print
  f_out <- job$out
  px <- .rscript_end(job$w)
  log <- px$stdout
  if (!file.exists(f_out)) {
    why <- .first_error(log)
    # (a file that could not be opened: the datasets of data.yml with no file named)
    why_shown <- .data_files_note(why, study)
    stop(.problem(
      paste0("The ARD code of '", output_id, "' did not run",
             if (!is.na(why_shown)) paste0(": ", sub("\\.+$", "", why_shown)) else "", ".",
             .problem_hint(why, log, study$path)),
      detail = log))
  }
  res <- readRDS(f_out)
  data <- if (is.data.frame(res$data)) res$data
  if (!is.null(job$made_file) && file.exists(job$made_file)) rows <- readRDS(job$made_file)
  m <- .with_source(ard_meta(res$ard, data), res$labels, res$orders)
  m$fetched <- format(Sys.time(), "%Y-%m-%d %H:%M")
  m$source <- if (!is.null(data)) "data" else "ard"
  m$error <- res$error
  m$made <- made
  m$print <- print
  m$log <- log
  f <- .meta_file(study, output_id, home)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  saveRDS(m, f)
  # the normalized data, the ARD before it (normalized again in the app as
  # normalize_ard()'s arguments change) and the report's rows with their ids
  put <- function(suffix, x) {
    fx <- sub("[.]rds$", suffix, f)
    if (is.data.frame(x)) saveRDS(x, fx) else unlink(fx)
  }
  put("_data.rds", data)
  put("_ard.rds", res$ard)
  put("_rows.rds", rows)
  # the analysis program's objects (made here only: the study's rows taken
  # run no program)
  fo <- sub("[.]rds$", "_objects.rds", f)
  if (!is.null(job$objects) && file.exists(job$objects)) file.copy(job$objects, fo, overwrite = TRUE) else unlink(fo)
  invisible(m)
}

.fetch_ard_drop <- function(job, ahead = TRUE) {
  going <- job$w$p$is_alive()
  if (going) job$w$p$kill()
  unlink(c(job$tmp, job$w$out, job$w$boot), recursive = TRUE)
  # (the next R is started ahead, as after a run read to its end: reports looked
  # through quickly drop one after the other; `ahead = FALSE`: the session ends)
  if (going && ahead && is.null(.pv_workers$w)) .pv_worker_start(job$w$wd)
  invisible(NULL)
}
