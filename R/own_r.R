# A function of tflplanner run in an R of its own (8-7-7-1: the screen goes on
# meanwhile).  .own_r_start(fun, args, wd) -> a job (w, tmp): `fun` the name of
# the function, `args` its arguments.  .fetch_ard_going(job) FALSE:
# .own_r_finish(job) -> what it returned, or a stop with its error.
# A job no longer wanted: .fetch_ard_drop(job).
.own_r_start <- function(fun, args, wd, timeout = 300) {
  tmp <- tempfile("own-r")
  dir.create(tmp)
  started <- FALSE
  on.exit(if (!started) unlink(tmp, recursive = TRUE), add = TRUE)
  inp <- file.path(tmp, "in.rds")
  out <- file.path(tmp, "out.rds")
  # (the session's own settings of the packages: home, language, rounding)
  o <- options()
  o <- o[grepl("^(tflplanner|tflspec|rtfreporter|cards)[.]", names(o))]
  saveRDS(list(fun = fun, args = args, options = o), inp, compress = FALSE)
  q <- function(x) encodeString(normalizePath(x, "/", FALSE), quote = "\"")
  # (tflplanner as this session has it: installed, or a development session's
  # source folder)
  dev <- .ai_api_dev_path()
  script <- c(
    if (is.null(dev)) "suppressMessages(loadNamespace(\"tflplanner\"))" else
      sprintf("suppressMessages(pkgload::load_all(%s, quiet = TRUE, helpers = FALSE, export_all = FALSE))",
              q(dev)),
    sprintf("tflplanner:::.own_r_main(%s, %s)", q(inp), q(out)))
  w <- .rscript_start(script, wd, timeout, file = file.path(tmp, "call.R"))
  started <- TRUE
  list(w = w, tmp = tmp, out = out)
}

# (in that R)
.own_r_main <- function(inp, out) {
  x <- readRDS(inp)
  options(x$options)
  saveRDS(do.call(x$fun, x$args), out, compress = FALSE)
}

.own_r_finish <- function(job, failed = "The R process stopped before it answered.") {
  on.exit(.fetch_ard_drop(job), add = TRUE)
  px <- .rscript_end(job$w)
  if (!file.exists(job$out)) stop(.first_error(px$stdout, failed), call. = FALSE)
  readRDS(job$out)
}
