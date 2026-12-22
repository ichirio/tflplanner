# A file of tflplanner's written whole or not at all (#1125): beside it
# under another name, then renamed over it.

# A point a save can be cut at: does nothing (the tests kill R here)
.save_step <- function(name) invisible(NULL)

# A write whose warning is its failure (a full disk says so as it closes)
.write_whole <- function(expr) {
  withCallingHandlers(expr, warning = function(w) stop(conditionMessage(w), call. = FALSE))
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

# Lines written to `f` whole or not at all
.write_lines_atomic <- function(lines, f) {
  tmp <- paste0(f, ".tmp-", Sys.getpid())
  on.exit(unlink(tmp), add = TRUE)
  .write_whole(writeLines(lines, tmp, useBytes = TRUE))
  .save_step("state tmp")
  .rename_retry(tmp, f)
}
