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

# Why a file was not written or deleted: `why` is "parse" (`line`; NULL: the code
# ends before it is whole), "changed" (by another program since it was read),
# "encoding" (its text is not UTF-8) or "read" (the study's code still reads it)
.program_file_refuse <- function(why, file, msg = why, line = NULL) {
  stop(structure(class = c("program_file_refused", "error", "condition"),
                 list(message = msg, call = NULL, why = why, file = file, line = line)))
}

# A file's text written over the one that was read (`was`, .program_file_read()):
# the file as read now, or .program_file_refuse()
.program_file_write <- function(root, was, text) {
  .check_unfinished_save(root)
  f <- file.path(root, was$path)
  if (!was$edit) .program_file_refuse("encoding", was$path)
  if (!identical(unname(tools::md5sum(f)), was$md5)) .program_file_refuse("changed", was$path)
  msg <- .parse_problem(text, "program")
  if (!is.null(msg)) {
    # ("2:6: words", or "words (<text>:2:6)")
    at <- "^([0-9]+):[0-9]+: *| *[(]<[a-z]+>:([0-9]+):[0-9]+[)]"
    msg <- sub("\n.*", "", msg)
    line <- as.integer(paste(regmatches(msg, regexec(at, msg))[[1L]][-1L], collapse = ""))
    # (code that ends too early: R names a line after the last one, or the string not closed)
    open <- line > lengths(strsplit(text, "\n", fixed = TRUE)) || grepl("INCOMPLETE_STRING", msg, fixed = TRUE)
    .program_file_refuse("parse", was$path, sub(at, "", msg), if (!open) line)
  }
  if (nzchar(text) && !endsWith(text, "\n")) text <- paste0(text, "\n")
  .write_bytes_staged(if (was$crlf) gsub("\n", "\r\n", text, fixed = TRUE) else text, f)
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

# Is each of the files `f` (as a source() names it) the study's file `path`?
.is_program_file <- function(root, f, path) {
  key <- function(x) {
    x <- normalizePath(.data_file(root, x), "/", mustWork = FALSE)
    if (.Platform$OS.type == "windows") tolower(x) else x
  }
  key(f) == key(path)
}

# The text of study_user.R without the lines that do nothing but source `path`
.without_source <- function(root, text, path) {
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  its <- vapply(lines, function(l) {
    if (!grepl("source", l, fixed = TRUE)) return(FALSE)
    # safe: a line that is no whole call is not the file's source() line: it stays
    e <- tryCatch(parse(text = l, keep.source = FALSE), error = function(e) NULL)
    if (length(e) != 1L || !is.call(e[[1L]]) || !identical(e[[1L]][[1L]], quote(source))) return(FALSE)
    f <- as.list(match.call(source, e[[1L]]))$file
    is.character(f) && .is_program_file(root, f, path)
  }, NA, USE.NAMES = FALSE)
  paste0(lines[!its], rep("\n", sum(!its)), collapse = "")
}

# A file of programs/user/ taken away, with its line in study_user.R; a copy
# of it stays in programs/.edited/.  One the study's code still reads in
# another way is not (.program_file_refuse())
.program_file_delete <- function(root, path) {
  f <- file.path(root, path)
  user <- .program_file_read(root, .study_user_path(), "user")
  text <- .without_source(root, user$text, path)
  others <- .study_setup_present(root)
  left <- .sourced_files(root, unname(others[names(others) != "user"]), text)$files
  if (any(.is_program_file(root, left, path))) .program_file_refuse("read", path)
  now <- if (identical(text, user$text)) user else .program_file_write(root, user, text)
  .back_up_edited(f, root)
  if (unlink(f) != 0L || file.exists(f)) {
    if (!identical(now$md5, user$md5)) .program_file_write(root, now, user$text)
    stop(sprintf("Could not delete %s: it is read-only, or open in another program.", path), call. = FALSE)
  }
  invisible(path)
}
