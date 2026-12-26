# An R the app starts that has loaded other packages than the session
# (5-6-1-3, 5-6-1-4, 8-7-4-2).
#
# The child checks itself, in inst/child_r/Rprofile.R, in base R: what it
# would load (the first library with the package, its Version and RemoteSha)
# against what the session has, which the parent hands over in
# TFLPLANNER_SESSION_PKGS ("package|version|commit|F|library;..."; F: loaded
# from a folder, load_all).  The check cannot be a function of the packages:
# in just this case the child finds an older tflplanner.  Versions and
# commits are compared, never paths (a library place alone is a line in the
# log).  A package with no commit on one side is not compared.
#
# A difference is written on the child's stderr (lines starting with
# `<<tflplanner-guard>> `) and in a file the parent names; an official run
# (guard "stop") ends with status 97 before it writes anything.  The parent
# shows the sentence: the app's screen (a notification), or R's console.

.guard_status <- 97L

# The session's three packages, one row each, as the child reads them
.session_pkgs <- function(pkgs = c("tflplanner", "tflspec", "rtfreporter")) {
  one <- function(p) {
    loaded <- isNamespaceLoaded(p)
    path <- if (loaded) getNamespaceInfo(p, "path") else find.package(p, quiet = TRUE)[1L]
    if (is.na(path) || !length(path) || !file.exists(file.path(path, "DESCRIPTION"))) return(NULL)
    f <- tryCatch(read.dcf(file.path(path, "DESCRIPTION"), c("Version", "RemoteSha")), error = function(e) NULL)
    if (is.null(f)) return(NULL)
    ver <- if (loaded) as.character(getNamespaceVersion(p)) else unname(f[1L, 1L])
    sha <- if (is.na(f[1L, 2L])) "" else unname(f[1L, 2L])
    folder <- loaded && exists(".__DEVTOOLS__", envir = asNamespace(p), inherits = FALSE)
    # (a folder: its own commit is not what an installed one has)
    paste(p, ver, if (folder) "" else sha, if (folder) "F" else "",
          normalizePath(dirname(path), "/", FALSE), sep = "|")
  }
  paste(unlist(lapply(pkgs, function(p) tryCatch(one(p), error = function(e) NULL))), collapse = ";")
}

# The session's file the children write in (and the others handed out: a
# run's own, one file a run)
.guard_files <- new.env(parent = emptyenv())
.guard_file <- function() file.path(tempdir(), "tflplanner-child-guard.txt")
# `notify` FALSE: the file's sentence is shown by the one who started the
# process in another place (an official run's box on the Runs page): not twice
.guard_register <- function(file, notify = TRUE) {
  if (is.null(.guard_files$seen)) { .guard_files$seen <- character(); .guard_files$done <- list() }
  if (notify) .guard_files$files <- unique(c(.guard_files$files, file))
  file
}

# What the children wrote since the last look: the sentences, each once
.guard_poll <- function() {
  out <- character()
  for (f in .guard_files$files) {
    if (!file.exists(f)) next
    txt <- tryCatch(readLines(f, warn = FALSE, encoding = "UTF-8"), error = function(e) character())
    done <- .guard_files$done[[f]] %||% 0L
    if (length(txt) <= done) next
    .guard_files$done[[f]] <- length(txt)
    new <- paste(txt[seq_along(txt) > done], collapse = "\n")
    # (the same sentence, from another child, is said once)
    if (!new %in% .guard_files$seen) {
      .guard_files$seen <- c(.guard_files$seen, new)
      out <- c(out, new)
    }
  }
  out
}

# Said where the user is: one notification of the open app (a later sentence
# takes its place: it is the same trouble), one line a row; else R's console
.guard_say <- function(x) {
  for (s in x) {
    if (!is.null(shiny::getDefaultReactiveDomain())) {
      lines <- strsplit(s, "\n", fixed = TRUE)[[1L]]
      shiny::showNotification(
        shiny::tagList(lapply(lines, function(l) shiny::tags$div(class = "mb-1", l))),
        type = "warning", duration = NULL, id = "tflplanner-child-guard")
    } else message(s)
  }
  invisible(x)
}

# The sentence of a child's output (the marked lines), or NULL
.guard_from_output <- function(output) {
  x <- grep("<<tflplanner-guard>> ", output, fixed = TRUE, value = TRUE)
  x <- sub("^.*<<tflplanner-guard>> ", "", x)
  x <- x[!grepl("^note: ", x)]
  if (length(x)) x
}
