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
# A script given here starts with .error_marker_line(): its error's message
# is written in a form .first_error() reads in any language.
.run_rscript <- function(script, wd, timeout, file = tempfile(fileext = ".R"),
                         warm = FALSE) {
  if (!is.null(script)) {
    writeLines(enc2utf8(c(.error_marker_line(), script)), file, useBytes = TRUE)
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

# A child R's error, said whatever language R speaks there (#1299): the
# script's first line, a global handler that writes the message of an error
# nothing in the script catches as one marked line, before R's own
# "Error ..." lines (an error a tryCatch() or try() takes is not written)
.error_marker <- "<<tflplanner-error>>"
.error_marker_line <- function() {
  sprintf(paste0("globalCallingHandlers(error = function(e) cat(\"\\n%s\", ",
                 "gsub(\"[\\r\\n]+\", \" \", conditionMessage(e)), \"\\n\", sep = \"\"))"),
          .error_marker)
}

# What R's output says went wrong, in one line: the marked message
# (.error_marker_line()), else the first error line R wrote, without the
# call it names ("Error in library(x) : there is no package called 'x'" ->
# "there is no package called 'x'"), in English or Japanese (the languages
# the app speaks; a program run as it is, with no marker line).  `none`
# when there is none.
.first_error <- function(output, none = NA_character_) {
  lines <- unlist(strsplit(paste(output, collapse = "\n"), "\r?\n"))
  m <- trimws(substring(lines[startsWith(lines, .error_marker)], nchar(.error_marker) + 1L))
  if (length(m) && nzchar(m[1L])) return(m[1L])
  # R writes "Error in <call> : <message>" or "Error: <message>"; in
  # Japanese "<call> \u3067\u30a8\u30e9\u30fc: <message>" or "\u30a8\u30e9\u30fc: <message>"
  # (a log written by hand may have "Error in <call>: <message>")
  head <- paste0("^(Error in .*? :|Error in .*?:|Error:|.*? \u3067\u30a8\u30e9\u30fc:|",
                 "\u30a8\u30e9\u30fc:)\\s*")
  i <- grep(head, lines, perl = TRUE)[1L]
  if (is.na(i)) return(none)
  msg <- sub(head, "", lines[i], perl = TRUE)
  # a long call puts the message on the next line
  if (!nzchar(trimws(msg)) && i < length(lines)) msg <- lines[i + 1L]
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
