# The profile of an R process tflplanner starts (.child_r_env()), read in the
# place of the site's profile: that profile itself, then the library paths of the session that started it
local({
  file <- Sys.getenv("TFLPLANNER_SITE_PROFILE")
  if (nzchar(file) && file.exists(file)) {
    # (one expression after the other, where R evaluates this file, as R reads
    # it; but an error is said and the process goes on: the session was started
    # with this profile, so what fails is only this way of reading it)
    env <- parent.env(environment())
    said <- function(e) {
      message("The R profile ", file, ": ", conditionMessage(e))
      NULL
    }
    con <- file(file, "r")
    on.exit(close(con))
    while (length(e <- tryCatch(parse(con, n = 1L, keep.source = FALSE), error = said))) {
      v <- tryCatch(withVisible(eval(e, env)), error = said)
      if (isTRUE(v$visible)) print(v$value)
    }
  }
  libs <- strsplit(Sys.getenv("TFLPLANNER_LIBS"), .Platform$path.sep, fixed = TRUE)[[1L]]
  if (length(libs)) {
    if (identical(Sys.getenv("TFLPLANNER_SITE_LIBS"), "true")) libs <- c(libs, .libPaths())
    .libPaths(libs, include.site = FALSE)
  }
})

# The guard (5-6-1-3, 8-7-4-2): the packages this process would load, against
# the session's (TFLPLANNER_SESSION_PKGS, "package|version|commit|F|library"
# a row, F when the session has it loaded from a folder).  Base R only, so an
# older tflplanner a bad library finds cannot be what runs it.  It loads
# nothing; a difference is said on stderr (lines with the mark below) and in
# the file TFLPLANNER_GUARD_FILE, and with TFLPLANNER_GUARD=stop (an official
# run) the process ends with status 97, before it wrote anything.  A version
# that differs is a difference; the same version with both commits known and
# different is one; a commit not known, a library place only, a package
# loaded from a folder: one line, no stop.  An error of its own stops nothing.
local({
  sess <- Sys.getenv("TFLPLANNER_SESSION_PKGS")
  if (!nzchar(sess)) return(invisible(NULL))
  mark <- "<<tflplanner-guard>> "
  said <- function(...) cat(mark, ..., "\n", sep = "", file = stderr())
  # (a note is for an official run's log; a preview's output is not mixed with it)
  note <- function(...) if (identical(Sys.getenv("TFLPLANNER_GUARD"), "stop")) said("note: ", ...)
  stop_now <- FALSE
  tryCatch({
    ja <- identical(Sys.getenv("TFLPLANNER_GUARD_LANG"), "ja")
    win <- identical(.Platform$OS.type, "windows")
    norm <- function(x) { x <- normalizePath(x, "/", FALSE); if (win) tolower(x) else x }
    short <- function(v, s) paste0(v, if (nzchar(s)) paste0(if (ja) "\uff08" else " (", substr(s, 1L, 8L), if (ja) "\uff09" else ")"))
    differ <- character()
    for (row in strsplit(strsplit(sess, ";", fixed = TRUE)[[1L]], "|", fixed = TRUE)) {
      row <- c(row, rep("", 5L - length(row)))
      p <- row[[1L]]; sv <- row[[2L]]; ss <- row[[3L]]; folder <- identical(row[[4L]], "F")
      d <- find.package(p, quiet = TRUE)[1L]
      if (is.na(d) || !nzchar(d)) { note(p, " not found here; not compared"); next }
      f <- read.dcf(file.path(d, "DESCRIPTION"), c("Version", "RemoteSha"))
      cv <- if (is.na(f[1L, 1L])) "" else unname(f[1L, 1L])
      cs <- if (is.na(f[1L, 2L])) "" else unname(f[1L, 2L])
      if (!nzchar(sv) || !nzchar(cv)) { note(p, " version not known; not compared"); next }
      if (!identical(sv, cv)) {
        if (folder) note(p, " is loaded from a folder in the app; not compared")
        else differ <- c(differ, p, sv, ss, cv, cs)
      } else if (nzchar(ss) && nzchar(cs)) {
        n <- min(nchar(ss), nchar(cs))
        if (!identical(substr(ss, 1L, n), substr(cs, 1L, n))) {
          if (folder) note(p, " is loaded from a folder in the app; not compared")
          else differ <- c(differ, p, sv, ss, cv, cs)
        } else if (!folder && !identical(norm(dirname(d)), norm(row[[5L]]))) {
          note(p, " ", sv, " has the same version and commit, in another library place")
        }
      } else if (nzchar(ss) != nzchar(cs)) {
        note(p, " ", sv, ": the commit is known on one side only; not compared")
      } else if (!folder && !identical(norm(dirname(d)), norm(row[[5L]]))) {
        note(p, " ", sv, " has the same version, in another library place")
      }
    }
    if (length(differ)) {
      stop_now <- identical(Sys.getenv("TFLPLANNER_GUARD"), "stop")
      m <- matrix(differ, ncol = 5L, byrow = TRUE)
      lines <- c(
        if (ja) "\u88cf\u3067\u52d5\u304f R \u304c\u3001\u30a2\u30d7\u30ea\u3068\u306f\u9055\u3046\u7248\u306e\u30d1\u30c3\u30b1\u30fc\u30b8\u3092\u8aad\u307f\u8fbc\u307f\u307e\u3059\u3002" else "An R running in the background loads other packages than the app.",
        vapply(seq_len(nrow(m)), function(i) {
          if (ja) paste0(m[i, 1L], "\uff1a\u30a2\u30d7\u30ea ", short(m[i, 2L], m[i, 3L]), "\u3001\u88cf\u306e R ", short(m[i, 4L], m[i, 5L]), "\u3002")
          else paste0(m[i, 1L], ": app ", short(m[i, 2L], m[i, 3L]), ", background R ", short(m[i, 4L], m[i, 5L]), ".")
        }, ""),
        if (stop_now) { if (ja) "\u5b9f\u884c\u306f\u3001\u4f55\u3082\u66f8\u304d\u8fbc\u3080\u524d\u306b\u6b62\u3081\u307e\u3057\u305f\u3002" else "The run was stopped before it wrote anything." },
        if (!stop_now) { if (ja) "\u30d7\u30ec\u30d3\u30e5\u30fc\u3084\u691c\u67fb\u306e\u7d50\u679c\u304c\u3001\u30a2\u30d7\u30ea\u306e\u7248\u3067\u4f5c\u308b\u7269\u3068\u9055\u3046\u3053\u3068\u304c\u3042\u308a\u307e\u3059\u3002" else "Previews and check results may differ from what the app's own version makes." },
        if (ja) "\u30a2\u30d7\u30ea\u3092\u8d77\u52d5\u3057\u76f4\u3057\u3066\u3082\u51fa\u308b\u6642\u306f\u3001\u7ba1\u7406\u8005\u306b\u3001R \u306e\u8a2d\u5b9a\uff08Rprofile.site\uff09\u306e\u30d1\u30c3\u30b1\u30fc\u30b8\u306e\u5834\u6240\u3092\u78ba\u304b\u3081\u3066\u3082\u3089\u3063\u3066\u304f\u3060\u3055\u3044\u3002" else "If it still shows after restarting the app, ask your administrator to check the package locations set in the R settings (Rprofile.site).")
      for (l in lines) said(l)
      file <- Sys.getenv("TFLPLANNER_GUARD_FILE")
      if (nzchar(file)) try(cat(lines, file = file, sep = "\n", append = TRUE), silent = TRUE)
    }
  }, error = function(e) note("the check itself failed: ", conditionMessage(e), "; nothing is stopped"))
  if (stop_now) quit(save = "no", status = 97L, runLast = FALSE)
})
