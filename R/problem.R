# ============================================================================
#  Problems a person can act on
# ----------------------------------------------------------------------------
#  When a program the app runs for the user fails (an ARD's data code, a
#  report), the screen gets one short message -- what did not work, why,
#  and what to do -- and the full output of the program goes to the R
#  console, where it can be read in full.  A tflplanner_problem carries the
#  two separately; the app's guarded() shows the first and logs the second.
# ============================================================================

.problem <- function(message, detail = NULL) {
  structure(class = c("tflplanner_problem", "error", "condition"),
            list(message = message, call = NULL, detail = detail))
}

# Runs an R script in a separate R process (the one runner of the app: an
# ARD program, a report's code, a function being tried).  `script` is the
# script's lines, written to `file` as UTF-8 (labels and paths with non-ASCII
# text must reach the child unchanged on Windows); with `script = NULL` the
# existing `file` is run as it is.  The child's output is merged into one
# stream.  Returns processx::run()'s list (`status`, `stdout`, `timeout`); an
# error in the child is not an R error here: the caller reads `status` or the
# result file it asked the script to save (and .first_error() of `stdout`).
.run_rscript <- function(script, wd, timeout, file = tempfile(fileext = ".R"),
                         warm = FALSE) {
  if (!is.null(script)) {
    writeLines(enc2utf8(script), file, useBytes = TRUE)
  }
  # (a preview's: in the R started ahead for it, R/preview_worker.R)
  if (isTRUE(warm)) {
    r <- .pv_worker_run(file, wd, timeout)
    if (!is.null(r)) return(r)
  }
  processx::run(file.path(R.home("bin"), "Rscript"), file,
                wd = wd, error_on_status = FALSE,
                timeout = timeout, stderr_to_stdout = TRUE)
}

# What R's output says went wrong, in one line: the first "Error" line
# without the call it names ("Error in library(x) : there is no package
# called 'x'" -> "there is no package called 'x'").  NA when there is none.
.first_error <- function(output) {
  lines <- unlist(strsplit(paste(output, collapse = "\n"), "\n", fixed = TRUE))
  i <- grep("^Error", lines)[1L]
  if (is.na(i)) return(NA_character_)
  # R writes "Error in <call> : <message>" or "Error: <message>"
  msg <- sub("^Error: ", "", sub("^Error in .*? : ", "", lines[i], perl = TRUE))
  # a long call puts the message on the next line: "Error in <call> :"
  if ((!nzchar(trimws(msg)) || grepl(":\\s*$", msg)) && i < length(lines)) {
    msg <- lines[i + 1L]
  }
  trimws(msg)
}

# The next step for a failure we recognise
.problem_hint <- function(why) {
  if (is.na(why)) return("")
  pkg <- regmatches(why, regexec("there is no package called .([A-Za-z0-9.]+).", why))[[1L]]
  if (length(pkg) == 2L) {
    return(sprintf(" Install it in the R that runs this app: install.packages(\"%s\").",
                   pkg[2L]))
  }
  ""
}
