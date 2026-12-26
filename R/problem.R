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
# The child has the session's library paths first (.child_r_env()): what is
# shown is made with the packages the session and an official run use.  Like
# an official run's it reads neither the user's .Rprofile nor .Renviron: a
# preview shows what the run prints (4-1); what the .Renviron says the session
# has, and handed on.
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
  processx::run(file.path(R.home("bin"), "Rscript"), c("--no-init-file", "--no-environ", file),
                wd = wd, env = .child_r_env(site_libs = TRUE), error_on_status = FALSE,
                timeout = timeout, stderr_to_stdout = TRUE)
}

# A child R's error, said whatever language R speaks there (#1299): the
# script's first lines, a global handler that writes an error nothing in
# the script catches as one marked line, before R's own "Error ..." lines
# (an error a tryCatch() or try() takes is not written):
# "<<tflplanner-error>>[<its class>] <its message>", a package not found
# with its name, "[packageNotFoundError package=<name>]"
.error_marker <- "<<tflplanner-error>>"
.error_marker_line <- function() {
  deparse(bquote(globalCallingHandlers(error = function(e) cat(
    "\n", .(.error_marker), "[", class(e)[1L],
    if (inherits(e, "packageNotFoundError")) paste0(" package=", e$package), "] ",
    gsub("[\r\n]+", " ", conditionMessage(e)), "\n", sep = ""))), width.cutoff = 500L)
}

# The marked line of `output` as list(message, class, package); NULL when
# there is none
.error_marked <- function(output) {
  lines <- unlist(strsplit(paste(output, collapse = "\n"), "\r?\n"))
  m <- lines[startsWith(lines, .error_marker)]
  if (!length(m)) return(NULL)
  r <- regmatches(m[1L], regexec(paste0("^\\Q", .error_marker, "\\E(?:\\[([^] ]*)(?: package=([A-Za-z0-9.]+))?\\] ?)?(.*)$"),
                                 m[1L], perl = TRUE))[[1L]]
  list(message = trimws(r[4L]), class = if (nzchar(r[2L])) r[2L], package = if (nzchar(r[3L])) r[3L])
}

# What R's output says went wrong, in one line: the marked message
# (.error_marker_line()), else the first error line R wrote, without the
# call it names ("Error in library(x) : there is no package called 'x'" ->
# "there is no package called 'x'"), in English or Japanese (the languages
# the app speaks; a program run as it is, with no marker line).  `none`
# when there is none.
.first_error <- function(output, none = NA_character_) {
  mk <- .error_marked(output)
  if (!is.null(mk) && nzchar(mk$message)) return(mk$message)
  lines <- unlist(strsplit(paste(output, collapse = "\n"), "\r?\n"))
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

# The package an error says is not installed: the marked line's
# packageNotFoundError, else R's English or Japanese text
# ("there is no package called 'x'", "'x' \u3068\u3044\u3046...\u3042\u308a\u307e\u305b\u3093"); NA for none
.error_package <- function(output) {
  if (length(output) != 1L || is.na(output)) output <- paste(output[!is.na(output)], collapse = "\n")
  mk <- .error_marked(output)
  if (identical(mk$class, "packageNotFoundError") && !is.null(mk$package)) return(mk$package)
  pat <- c("there is no package called .([A-Za-z0-9.]+).",
           ".([A-Za-z0-9.]+). \u3068\u3044\u3046\u540d\u524d\u306e\u30d1\u30c3\u30b1\u30fc\u30b8\u306f\u3042\u308a\u307e\u305b\u3093")
  for (p in pat) {
    r <- regmatches(output, regexec(p, output))[[1L]]
    if (length(r) == 2L) return(r[2L])
  }
  NA_character_
}

# The next step for a failure we recognise: `why` the reason
# (.first_error()), `output` the run's output it came from (its marked
# line says the error's class)
.problem_hint <- function(why, output = why, wd = NULL) {
  if (is.na(why)) return("")
  pkg <- .error_package(output)
  if (!is.na(pkg)) {
    return(sprintf(" Install it in the R that runs this app: install.packages(\"%s\").", pkg))
  }
  .profile_note(why, wd)
}

# A personal profile exists (R reads R_PROFILE_USER, else the folder's
# .Rprofile, else the home's: only that the file is there is looked at, never
# its content).  `home`: the place of ~ (a test names its own)
.personal_profile <- function(wd = NULL, home = "~") {
  f <- Sys.getenv("R_PROFILE_USER", NA_character_)
  if (!is.na(f) && nzchar(f)) return(file.exists(path.expand(f)))
  any(file.exists(path.expand(c(if (!is.null(wd)) file.path(wd, ".Rprofile"), file.path(home, ".Rprofile")))))
}

# An error that a personal profile can be the reason of: a function or an
# object the program uses is not found (R's message in English or Japanese);
# not a column, a file or a package
.profile_can_be_reason <- function(error) {
  e <- paste(error[!is.na(error)], collapse = " ")
  grepl("could not find function", e, fixed = TRUE) ||
    grepl("object '[^']*' not found", e) ||
    grepl("\u95a2\u6570.*\u898b\u3064\u3051\u308b\u3053\u3068\u304c\u3067\u304d\u307e\u305b\u3093", e) ||
    grepl("\u30aa\u30d6\u30b8\u30a7\u30af\u30c8.*\u304c\u3042\u308a\u307e\u305b\u3093", e)
}

# The one sentence a preview's error gets when a personal profile exists and
# can be the reason: its R does not read it, as an official run's (4-1-1-2)
.profile_note <- function(error, wd = NULL, home = "~") {
  if (.profile_can_be_reason(error) && .personal_profile(wd, home)) {
    paste0(" ", sprintf(tr("The R that runs a report's programs does not read your personal .Rprofile. Put the library() calls and functions it needs into the study's %s."),
                        .study_user_path()))
  } else ""
}

# `error` (a preview's, as the screen shows it) with that sentence after it
.with_profile_note <- function(error, wd = NULL, home = "~") {
  if (!length(error) || is.na(error[[1L]]) || !nzchar(error[[1L]])) return(error)
  paste0(error, .profile_note(error, wd, home))
}
