# The trial run's program texts made in an R of its own (8-7-7-1: the screen
# goes on meanwhile), from the study as it was at the press.
# .trial_texts_start(study, id, given, ard_id) -> a job (w, tmp, id), .trial_made()'s arguments.
# .rscript_going(job$w) FALSE: .trial_texts_finish(job) -> .trial_made()'s list, or its error.
# A job no longer wanted: .fetch_ard_drop(job).
.trial_texts_start <- function(study, id, given, ard_id, timeout = 300) {
  tmp <- tempfile("trialtx")
  dir.create(tmp)
  started <- FALSE
  on.exit(if (!started) unlink(tmp, recursive = TRUE), add = TRUE)
  inp <- file.path(tmp, "in.rds")
  out <- file.path(tmp, "out.rds")
  # (the session's own settings of the packages: home, language, rounding)
  o <- options()
  o <- o[grepl("^(tflplanner|tflspec|rtfreporter|cards)[.]", names(o))]
  saveRDS(list(study = study, id = id, given = given, ard_id = ard_id, options = o), inp,
          compress = FALSE)
  q <- function(x) encodeString(normalizePath(x, "/", FALSE), quote = "\"")
  # (tflplanner as this session has it: installed, or a development session's
  # source folder)
  dev <- .ai_api_dev_path()
  script <- c(
    if (is.null(dev)) "suppressMessages(loadNamespace(\"tflplanner\"))" else
      sprintf("suppressMessages(pkgload::load_all(%s, quiet = TRUE, helpers = FALSE, export_all = FALSE))",
              q(dev)),
    sprintf("tflplanner:::.trial_texts_main(%s, %s)", q(inp), q(out)))
  w <- .rscript_start(script, study$path, timeout, file = file.path(tmp, "texts.R"))
  started <- TRUE
  list(w = w, tmp = tmp, out = out, id = id)
}

# (in that R)
.trial_texts_main <- function(inp, out) {
  x <- readRDS(inp)
  options(x$options)
  saveRDS(.trial_made(x$study, x$id, x$given, x$ard_id), out, compress = FALSE)
}

.trial_texts_finish <- function(job) {
  on.exit(.fetch_ard_drop(job), add = TRUE)
  px <- .rscript_end(job$w)
  if (!file.exists(job$out)) {
    stop(.first_error(px$stdout, "The program texts could not be made."), call. = FALSE)
  }
  readRDS(job$out)
}
