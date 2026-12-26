# A preview's R process, started ahead (#1203: the wait of a first preview)
#
# A preview's script still runs in a fresh R, once: that R is only started
# before it is needed -- when the study opens, and again after each preview
# -- with the packages a preview reads loaded but not attached (the script
# attaches them in its own order, as before), waiting for the script's path.
# Not there, or for another folder or library: the script runs as before,
# in an R started for it.  One idle R at most; it ends with the session.
.pv_workers <- new.env(parent = emptyenv())
.pv_pkgs <- c("rtfreporter", "cards", "dplyr")

# (on unless the option says no; off in tests unless asked)
.pv_warm_on <- function() {
  isTRUE(getOption("tflplanner.warm_r", !identical(Sys.getenv("TESTTHAT"), "true")))
}

.pv_worker_key <- function(wd) {
  # (its packages are loaded already: one installed since is not in it)
  paste(c(normalizePath(wd, "/", FALSE), Sys.getenv("R_LIBS"), R.home("bin"),
          .libPaths(), .came_at(.libPaths())), collapse = "|")
}

# Start the R a preview in `wd` runs in (nothing when one is ready)
.pv_worker_start <- function(wd) {
  if (!.pv_warm_on() || !dir.exists(wd)) return(invisible(NULL))
  key <- .pv_worker_key(wd)
  w <- .pv_workers$w
  if (!is.null(w) && identical(w$key, key) && w$p$is_alive()) return(invisible(w))
  .pv_worker_stop()
  boot <- tempfile("pv-boot", fileext = ".R")
  out <- tempfile("pv-out", fileext = ".txt")
  writeLines(c(
    sprintf("for (.p in %s) try(loadNamespace(.p), silent = TRUE)",
            paste(deparse(.pv_pkgs), collapse = "")),
    "rm(.p)",
    "local({",
    "  f <- readLines(file(\"stdin\"), n = 1L)",
    "  if (length(f) && nzchar(f)) source(f, encoding = \"UTF-8\")",
    "})"), boot)
  p <- tryCatch(processx::process$new(
    file.path(R.home("bin"), "Rscript"), c("--no-init-file", "--no-environ", boot), wd = wd, stdin = "|",
    env = .child_r_env(site_libs = TRUE),
    stdout = out, stderr = "2>&1", cleanup = TRUE), error = function(e) NULL)
  if (is.null(p)) return(invisible(NULL))
  .pv_workers$w <- list(p = p, key = key, out = out, boot = boot)
  invisible(.pv_workers$w)
}

.pv_worker_stop <- function() {
  w <- .pv_workers$w
  .pv_workers$w <- NULL
  if (is.null(w)) return(invisible(NULL))
  try(w$p$kill(), silent = TRUE)
  unlink(c(w$out, w$boot))
  invisible(NULL)
}

# Run the script `file` in the R started ahead for `wd`: processx::run()'s
# result, or NULL when none is ready (the caller runs it as before).  The
# next one is started after it.
.pv_worker_run <- function(file, wd, timeout) {
  on.exit(.pv_worker_start(wd), add = TRUE)
  w <- .pv_worker_send(file, wd)
  if (is.null(w)) return(NULL)
  w$p$wait(as.integer(timeout * 1000))
  .rscript_end(w)
}

# The R started ahead for `wd`, given the script `file` to run; NULL when
# none is ready.  It is no longer the one kept
.pv_worker_send <- function(file, wd) {
  w <- .pv_workers$w
  .pv_workers$w <- NULL
  if (is.null(w)) return(NULL)
  if (!identical(w$key, .pv_worker_key(wd)) || !w$p$is_alive()) {
    try(w$p$kill(), silent = TRUE)
    unlink(c(w$out, w$boot))
    return(NULL)
  }
  w$p$write_input(paste0(normalizePath(file, "/", FALSE), "\n"))
  w
}

# .run_rscript() of a preview's script without waiting for it (8-7-7-1: the
# screen goes on meanwhile): the R running it, for .rscript_going() and
# .rscript_end().  The next R is started ahead at the end, not beside it.
.rscript_start <- function(script, wd, timeout, file = tempfile(fileext = ".R")) {
  writeLines(enc2utf8(c(.error_marker_line(), script)), file, useBytes = TRUE)
  w <- .pv_worker_send(file, wd)
  if (is.null(w)) {
    out <- tempfile("pv-out", fileext = ".txt")
    w <- list(p = processx::process$new(file.path(R.home("bin"), "Rscript"), c("--no-init-file", "--no-environ", file), wd = wd,
                                        env = .child_r_env(site_libs = TRUE),
                                        stdout = out, stderr = "2>&1", cleanup = TRUE), out = out)
  }
  c(w, list(wd = wd, until = Sys.time() + timeout))
}

# Whether it still runs, within its time
.rscript_going <- function(w) w$p$is_alive() && Sys.time() < w$until

# Its result, processx::run()'s; one still running is out of time, or no
# longer wanted: stopped
.rscript_end <- function(w) {
  late <- w$p$is_alive()
  if (late) w$p$kill()
  out <- if (file.exists(w$out)) readLines(w$out, warn = FALSE, encoding = "UTF-8") else character()
  unlink(c(w$out, w$boot))
  # (one ready already is kept: it may be another study's, opened since)
  if (!is.null(w$wd) && is.null(.pv_workers$w)) .pv_worker_start(w$wd)
  list(status = if (late) NA_integer_ else w$p$get_exit_status(),
       stdout = paste0(paste(out, collapse = "\n"), if (length(out)) "\n"),
       stderr = NULL, timeout = late)
}
