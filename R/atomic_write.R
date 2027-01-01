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

# The files `have` of a folder a save leaves without a use: those not in
# `keep`, the paths it has written.  A kept one the folder has under other
# letters (T-1.yml for t-1.yml, one file where the folder ignores case) is in
# use, and gets its new letters.  Every removal of a save asks here
.save_unused <- function(root, have, keep) {
  gone <- setdiff(have, keep)
  for (k in setdiff(keep, have)) {
    # (the folder says it: there by its new name, and listed under another)
    was <- gone[tolower(gone) == tolower(k)]
    if (length(was) != 1L || !file.exists(file.path(root, k))) next
    tmp <- file.path(root, paste0(k, ".tmp-", Sys.getpid()))
    .rename_retry(file.path(root, was), tmp)
    .save_step("name")
    .rename_retry(tmp, file.path(root, k))
    gone <- setdiff(gone, was)
  }
  gone
}

# Lines written to a text file of the study as UTF-8, each ended by "\n" on
# every system.  writeLines() to a path opens the file as text, which on
# Windows ends each line "\r\n": a file that came with "\n" (from the package,
# another PC) would come back changed.  A connection opened "wb" writes the
# bytes as they are.  `append`: after what the file holds; `eol`: another
# line end, for a file that keeps its own (.spec_line_end()).
.write_lf <- function(lines, f, append = FALSE, eol = "\n") {
  # (both first: they may be read from the file, which opening empties)
  lines <- enc2utf8(as.character(lines))
  force(eol)
  con <- file(f, open = if (append) "ab" else "wb")
  on.exit(close(con))
  writeLines(lines, con, sep = eol, useBytes = TRUE)
  invisible(f)
}

# utils::write.csv(x, f, row.names = FALSE, ...) with "\n" ends of line on every
# system (R/atomic_write.R, .write_lf())
.write_csv_lf <- function(x, f, ...) {
  force(x)
  con <- file(f, open = "wb")
  on.exit(close(con))
  utils::write.csv(x, con, row.names = FALSE, eol = "\n", ...)
  invisible(f)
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
  .write_whole(.write_lf(lines, tmp))
  .save_step("state tmp")
  .rename_retry(tmp, f)
}
