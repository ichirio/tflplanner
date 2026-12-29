# A report's preview kept from one session to the next: what was made (a
# table's or a listing's pages, a figure's pictures) with what it was made
# from (.preview_print()), beside the report's ARD in tflplanner's home (never
# in a copy of the study: .copy_store()).  It is shown for exactly that, else
# there is none.

.preview_file <- function(study, id, home = tflplanner_home()) {
  sub("[.]rds$", "_preview.rds", .meta_file(study, id, home))
}

# Keeps `made` (a list: `pages` or `png`, and what is said with them) of a
# preview or a run; `from`: its .preview_print(), taken before it was made;
# `seconds`: what the making took -- one that is slower to read is not kept.
# Written whole or not at all; the one kept before stays till then
.preview_keep <- function(study, id, made, from, seconds = Inf, home = tflplanner_home()) {
  if (is.null(from)) return(invisible(FALSE))
  # (that it has parts, not the function that finds them: it holds the plan with its data)
  if (is.function(attr(made$pages, "part_first"))) attr(made$pages, "part_first") <- TRUE
  f <- .preview_file(study, id, home)
  tmp <- paste0(f, ".tmp-", Sys.getpid())
  on.exit(unlink(tmp), add = TRUE)
  # (one not kept costs its making again, no more: said, and nothing stops)
  invisible(tryCatch({
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    .write_whole(saveRDS(list(from = from, made = made), tmp))
    if (system.time(readRDS(tmp))[["elapsed"]] > seconds) {
      unlink(f)
      return(invisible(FALSE))
    }
    .rename_retry(tmp, f)
    TRUE
  }, error = function(e) {
    message(sprintf("The preview of %s is not kept: %s", id, conditionMessage(e)))
    FALSE
  }))
}

# The one kept for `from`; NULL: none, or one made from anything else
.preview_kept <- function(study, id, from, home = tflplanner_home()) {
  f <- .preview_file(study, id, home)
  if (is.null(from) || !file.exists(f)) return(NULL)
  # safe: a file that does not read is none: the preview is made again, and kept over it
  x <- tryCatch(suppressWarnings(readRDS(f)), error = function(e) NULL)
  if (is.list(x) && identical(x$from, from)) x$made
}
