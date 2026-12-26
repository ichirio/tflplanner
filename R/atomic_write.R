# A file of tflplanner's written whole or not at all (#1125): beside it
# under another name, then renamed over it.

# A point a save can be cut at: does nothing (the tests kill R here)
.save_step <- function(name) invisible(NULL)

# A write whose warning is its failure (a full disk says so as it closes)
.write_whole <- function(expr) {
  withCallingHandlers(expr, warning = function(w) stop(conditionMessage(w), call. = FALSE))
}

# A file of the study written by a save: one that cannot be is named, from
# the study folder (every writer of a save goes through here)
.save_write <- function(f, expr) {
  tryCatch(.write_whole(expr), error = function(e) {
    stop(sprintf("Could not write %s: it is read-only, or open in another program. The study is as it was.", .from_study(f)),
         call. = FALSE)
  })
}
# `f` from the folder of the study being saved, when it is in it
.from_study <- function(f) {
  p <- normalizePath(f, "/", mustWork = FALSE)
  for (root in ls(.saving, all.names = TRUE)) {
    if (startsWith(p, paste0(root, "/"))) return(substring(p, nchar(root) + 2L))
  }
  f
}

# A copy kept of a file about to be written over or taken away: none, no
# writing over it
.keep_copy <- function(f, dest, ...) {
  if (!isTRUE(suppressWarnings(file.copy(f, dest, ...)))) {
    stop(sprintf("Could not keep a copy of %s in %s, so it was not written over. The study is as it was.",
                 .from_study(f), .from_study(dirname(dest))), call. = FALSE)
  }
  invisible(dest)
}

# `from` renamed to `to`: Windows refuses while a virus scanner or a sync
# tool holds the file, so tried for about 2 s; then `to` is left as it was
# and `from` goes
.rename_retry <- function(from, to, tries = 20L, wait = 0.1) {
  for (i in seq_len(tries)) {
    if (isTRUE(suppressWarnings(file.rename(from, to)))) return(invisible(to))
    if (i < tries) Sys.sleep(wait)
  }
  unlink(from)
  stop(sprintf("Could not write %s: another program (a virus scanner, a sync tool) may be holding it. The file is as it was; try again.", to),
       call. = FALSE)
}

# An .rds read, tried for about 2 s for the same reason; NULL: it cannot be
.read_rds_retry <- function(f, tries = 20L, wait = 0.1) {
  for (i in seq_len(tries)) {
    x <- tryCatch(list(suppressWarnings(readRDS(f))), error = function(e) NULL)
    if (!is.null(x)) return(x[[1L]])
    if (i < tries) Sys.sleep(wait)
  }
  NULL
}

# Lines written to `f` whole or not at all
.write_lines_atomic <- function(lines, f) {
  tmp <- paste0(f, ".tmp-", Sys.getpid())
  on.exit(unlink(tmp), add = TRUE)
  .write_whole(writeLines(lines, tmp, useBytes = TRUE))
  .save_step("state tmp")
  .rename_retry(tmp, f)
}
