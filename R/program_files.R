# The study's program files as the Study tab's Program files shows them
# (1-9-2 to 1-9-4): which there are, read, written, added and deleted.
# Checked for size and speed: 2027-01-02
#
# Every program runs programs/company_setup.R and programs/study_user.R; a file
# added goes to programs/user/ and is run by a source() line at the end of
# study_user.R.  A report's own programs (ard/<id>.R, tfl/<id>.R) are not listed:
# they are seen where the report is made.  Nothing here waits for the study's
# save: a file is written when it is saved on its screen.

# The files: `path` from the study folder and `group`: "user" (the study's
# code), "functions" (its ARD functions), "company", or "made" (tflplanner
# writes it at every save: read only)
.program_files <- function(root) {
  dir <- dirname(.study_setup_path())
  lay <- study_layout()
  f <- list.files(file.path(root, dir), "[.][Rr]$", recursive = TRUE)
  f <- file.path(rep(dir, length(f)), f)
  made <- basename(f) %in% setdiff(.generated_program_files(), c(.company_setup_file, .study_user_file)) &
    dirname(f) %in% c(dir, lay[["programs_ard"]], lay[["programs_tfl"]])
  group <- ifelse(f == .company_setup_path(), "company", ifelse(made, "made", ifelse(
    startsWith(f, paste0(.study_fun_dir, "/")), "functions", "user")))
  f <- data.frame(path = f, group = as.character(group), stringsAsFactors = FALSE)
  # (the reports' own programs)
  f <- f[f$group != "user" | !dirname(f$path) %in% lay[c("programs_ard", "programs_tfl")], ]
  f <- f[order(match(f$group, c("user", "functions", "company", "made")), f$path != .study_user_path(), f$path), ]
  rownames(f) <- NULL
  f
}

# One file: its `text` (the lines ended by "\n", as an entry field gives them),
# whether the file ends them by "\r\n" (`crlf`), its `md5`, and whether it can
# be written on the screen (`edit`: not one made, nor one whose text is not UTF-8)
.program_file_read <- function(root, path, group) {
  f <- file.path(root, path)
  txt <- .read_bytes(f)
  ok <- validUTF8(txt)
  if (!ok) txt <- iconv(txt, "latin1", "UTF-8")
  list(path = path, group = group, text = gsub("\r\n", "\n", txt, fixed = TRUE), crlf = grepl("\r\n", txt, fixed = TRUE),
       md5 = unname(tools::md5sum(f)), edit = ok && group != "made")
}

# A file's text written over the one that was read (`was`, .program_file_read()):
# the file as read now.  One that R cannot read, and one changed outside since,
# is not written: a "program_file_refused" condition, its `why` "parse" (with
# the `line`; NULL: the code ends before it is whole) or "changed"
.program_file_write <- function(root, was, text) {
  refuse <- function(why, msg, line = NULL) stop(structure(
    class = c("program_file_refused", "error", "condition"), list(message = msg, call = NULL, why = why, line = line)))
  .check_unfinished_save(root)
  f <- file.path(root, was$path)
  if (!identical(unname(tools::md5sum(f)), was$md5)) refuse("changed", was$path)
  msg <- .parse_problem(text, "program")
  if (!is.null(msg)) {
    # ("2:6: words", or "words (<text>:2:6)")
    at <- "^([0-9]+):[0-9]+: *| *[(]<[a-z]+>:([0-9]+):[0-9]+[)]"
    msg <- sub("\n.*", "", msg)
    line <- as.integer(paste(regmatches(msg, regexec(at, msg))[[1L]][-1L], collapse = ""))
    # (code that ends too early: R names a line after the last one, or the string not closed)
    open <- line > lengths(strsplit(text, "\n", fixed = TRUE)) || grepl("INCOMPLETE_STRING", msg, fixed = TRUE)
    refuse("parse", sub(at, "", msg), if (!open) line)
  }
  if (nzchar(text) && !endsWith(text, "\n")) text <- paste0(text, "\n")
  .write_bytes(if (was$crlf) gsub("\n", "\r\n", text, fixed = TRUE) else text, f)
  .program_file_read(root, was$path, was$group)
}

# Why `name` cannot be a new file's name in programs/user/ (words for t()), or
# NULL; `.program_file_name()`: the name with its ".R"
.program_file_name <- function(name) {
  name <- trimws(name)
  if (nzchar(name) && !grepl("[.][Rr]$", name)) name <- paste0(name, ".R")
  name
}
.program_file_name_problem <- function(root, name) {
  if (!grepl("^[A-Za-z][A-Za-z0-9_.-]*[.][Rr]$", name)) return("A name has letters, digits, _, - and . only, and starts with a letter.")
  if (tolower(file.path(.user_dir(), name)) %in% tolower(.user_files(root))) return("There is a file of this name already.")
}

# A new file in programs/user/, run by a line at the end of study_user.R
# (`local`: where study_user.R itself runs).  Its path
.program_file_add <- function(root, name) {
  path <- file.path(.user_dir(), name)
  user <- .program_file_read(root, .study_user_path(), "user")
  line <- sprintf("source(\"%s\", local = environment())\n", path)
  dir.create(file.path(root, .user_dir()), recursive = TRUE, showWarnings = FALSE)
  .write_bytes("", file.path(root, path))
  ok <- FALSE
  on.exit(if (!ok) unlink(file.path(root, path)))
  .program_file_write(root, user, paste0(sub("([^\n])$", "\\1\n", user$text), line))
  ok <- TRUE
  path
}

# The text of study_user.R without the lines that do nothing but source `path`
.without_source <- function(text, path) {
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  its <- vapply(lines, function(l) {
    if (!grepl("source", l, fixed = TRUE)) return(FALSE)
    # safe: a line that is no whole call is not the file's source() line: it stays
    e <- tryCatch(parse(text = l, keep.source = FALSE), error = function(e) NULL)
    length(e) == 1L && is.call(e[[1L]]) && identical(e[[1L]][[1L]], quote(source)) &&
      identical(as.list(match.call(source, e[[1L]]))$file, path)
  }, NA, USE.NAMES = FALSE)
  paste0(lines[!its], rep("\n", sum(!its)), collapse = "")
}

# A file of programs/user/ taken away, with its line in study_user.R; a copy
# of it stays in programs/.edited/.  One the study's code still reads in
# another way is not: an error says so
.program_file_delete <- function(root, path) {
  f <- file.path(root, path)
  user <- .program_file_read(root, .study_user_path(), "user")
  text <- .without_source(user$text, path)
  .back_up_edited(f, root)
  now <- if (identical(text, user$text)) user else .program_file_write(root, user, text)
  undo <- function() if (!identical(now$md5, user$md5)) .program_file_write(root, now, user$text)
  if (path %in% .setup_sourced(root)) {
    undo()
    stop(structure(class = c("program_file_refused", "error", "condition"), list(message = path, call = NULL, why = "read")))
  }
  if (unlink(f) != 0L || file.exists(f)) {
    undo()
    stop(sprintf("Could not delete %s: it is read-only, or open in another program.", path), call. = FALSE)
  }
  invisible(path)
}
