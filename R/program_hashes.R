# The checksums of a study's generated programs, kept between R sessions
# (#749).  A save tells a program file that is current from one the
# definition has moved on from by the checksum of the program the
# definition writes now (.program_state()); in a new session the programs
# were made again for that -- every report's and every ARD program, about
# 5 s of a first save, whatever the edit.  The checksum depends only on
# what the program is made from, so it is kept by the md5 of that: the
# report's program key (.program_key()) or the ARD definition, and what
# else the makers read (.code_hash_env()).  A program is made again only
# when its inputs are new; a file the record does not vouch for is
# compared as before.  The record is a cache: losing it costs time only.
# The packages a figure's program attaches are recorded the same way, as
# "<output> libs" (.fig_libs(): programs/tfl/fig_setup.R is written from them).
#
# It lives in the tflplanner home (cache/programs/<md5 of the study
# folder>.rds), never in the study folder.

.code_hash_rec <- new.env(parent = emptyenv())
# (the record keeps this many input md5s per program: the last few states
# of its definition, an undo's among them)
.code_hash_keep <- 3L

# The packages that make the programs, as this session loaded them (their
# build time; reinstalled later, a new session's are new).  Taken when
# tflplanner is loaded.  A package without a build time (load_all()): none
# kept, nothing recorded.
.code_hash_builds <- function() {
  vapply(c("tflplanner", "tflspec", "rtfreporter"), function(p) {
    b <- tryCatch(utils::packageDescription(p, fields = "Built"), error = function(e) NA)
    if (length(b) != 1L || is.na(b)) "" else as.character(b)
  }, "")
}
# The same packages as a study's kept state names them (R/home.R,
# .state_of()): version and build time, as this session loaded them.  The
# version alone may be the same for two builds; one without a build time
# (load_all()) is its version.
.made_by <- function() {
  b <- .code_hash_rec$builds
  as.list(stats::setNames(trimws(paste(.code_hash_rec$versions[names(b)], b)), names(b)))
}
# (tflspec's options for tflplanner's home: .tflspec_home_options())
.onLoad <- function(libname, pkgname) {
  .code_hash_rec$builds <- .code_hash_builds()
  .code_hash_rec$versions <- vapply(names(.code_hash_rec$builds), function(p)
    tryCatch(as.character(utils::packageVersion(p)), error = function(e) ""), "")
  .tflspec_home_options()
  # (shiny is a suggested package: the package loads without it, and the
  # handler is there as soon as shiny is)
  form_input <- function(...) shiny::registerInputHandler("rp.form", .form_values, force = TRUE)
  if (isNamespaceLoaded("shiny")) form_input() else
    setHook(packageEvent("shiny", "onLoad"), form_input)
  invisible()
}

# What makes the programs and the titles whatever the study: the makers'
# builds, R and the locale, the packages installed, the template series' files
# and tflspec's and rtfreporter's options
.maker_env <- function() {
  dirs <- .program_series_dirs()
  dirs <- dirs[dir.exists(dirs)]
  series <- unlist(lapply(dirs, function(d) {
    f <- list.files(d, recursive = TRUE, full.names = TRUE)
    stats::setNames(unname(tools::md5sum(f)), f)
  }))
  o <- options()
  # (tflspec.ai_home, the folder of the company's references for the AI, is
  # read by the AI's screens alone (R/ai_reference.R, R/ai_style.R), by no maker
  # of a program.  It is set from the home known when the package is loaded, and
  # follows another only at its setup or in the app: a session that names its
  # home later had another text here, and made every ARD program again)
  o$tflspec.ai_home <- NULL
  # (the makers ask which packages are installed and what they export: a
  # library folder's time changes when a package is installed, updated or
  # removed in it)
  libs <- .libPaths()
  list(builds = .code_hash_rec$builds, r = R.version.string, locale = Sys.getlocale(),
       libs = stats::setNames(as.character(file.mtime(libs)), libs), series = series,
       options = o[sort(grep("^(tflspec|rtfreporter)[.]", names(o), value = TRUE))])
}

# What a program is made from besides its own inputs: .maker_env(), the
# study's code context and layout, and the company's inputs.  NULL: not
# recorded (no study, or a package without a build time).  The date is not in
# it: it is only in the banner's "Generated" line, which the checksum leaves out.
.code_hash_env <- function() {
  b <- .code_hash_rec$builds
  if (is.null(.code_context$root) || !length(b) || !all(nzchar(b))) return(NULL)
  c(.maker_env(), list(opts = .code_context$opts, layout = study_layout(), generator = .setup_generator(),
                       standards = .report_standards(), ard = .ard_standards()))
}

# `expr` evaluated as one pass over a study's programs: what else they are
# made from (.code_hash_env(), the study's copy of its series) read once for it,
# when first asked for, then the record written when the pass worked out new checksums
.code_hash_pass <- function(expr) {
  if (!is.null(.code_hash_rec$pass)) return(expr)
  .code_hash_forget()
  on.exit({
    .code_hash_rec$pass <- NULL
    .code_hash_flush()
  }, add = TRUE)
  expr
}

# What a pass has read is read again (it wrote some of it itself)
.code_hash_forget <- function() .code_hash_rec$pass <- list()
.code_hash_env_now <- function() {
  if (is.null(.code_hash_rec$pass)) return(.code_hash_env())
  if (!"env" %in% names(.code_hash_rec$pass)) .code_hash_rec$pass["env"] <- list(.code_hash_env())
  .code_hash_rec$pass$env
}

# The md5 of an R object (its serialized bytes)
.code_hash_md5 <- function(x) .md5_raw(serialize(x, NULL, xdr = FALSE))

# The md5 of bytes.  md5sum()'s `bytes` argument is R 4.5 and later only
# (tflplanner runs on R 4.3): there the bytes are hashed as they are, else
# written to a file of the session's first -- a file for each md5 took
# milliseconds on Windows, seconds for a study's reports.
.md5_raw <- function(bytes) {
  if (.md5_of_bytes()) return(unname(tools::md5sum(bytes = bytes)))
  f <- .code_hash_rec$tmp
  if (is.null(f)) f <- .code_hash_rec$tmp <- tempfile("tflplanner-md5-")
  writeBin(bytes, f)
  unname(tools::md5sum(f))
}

# The md5 of lines: UTF-8, each ended by "\n" on every platform, so that a
# study made on one is read as it is on another.  `eol`: another line end
.md5_lines <- function(lines, eol = "\n") {
  txt <- paste0(enc2utf8(as.character(lines)), "\n", collapse = "")
  if (!identical(eol, "\n")) txt <- gsub("\n", eol, txt, fixed = TRUE)
  .md5_raw(charToRaw(txt))
}

# The md5 of a text file's bytes in its three forms: as it is, with "\n" for
# every line end, with "\r\n" for every line end.  A file made on Windows
# (lines ended "\r\n") and the same text made on another system differ in
# their bytes only so.  Not a text file: its bytes as they are, three times.
.md5_eol_forms <- function(f) {
  b <- readBin(f, "raw", file.size(f))
  asis <- .md5_raw(b)
  lf <- b[!(b == as.raw(13L) & c(b[-1L] == as.raw(10L), FALSE))]
  if (length(lf) == length(b) && !any(b == as.raw(10L))) return(c(asis, asis, asis))
  nl <- lf == as.raw(10L)
  crlf <- rep(lf, times = 1L + nl)
  at <- which(crlf == as.raw(10L))
  crlf[at[seq(1L, length(at), by = 2L)]] <- as.raw(13L)
  c(asis, .md5_raw(lf), .md5_raw(crlf))
}

# The md5 a record keeps for a text file: that of its text with "\n" line ends
# (so that the file made on another system is the same).  A record of an
# earlier version holds the md5 of the bytes: see .md5_matches().
.md5_text <- function(f) {
  f <- f[!is.na(f)]
  vapply(f, function(p) {
    b <- readBin(p, "raw", file.size(p))
    if (!any(b == as.raw(13L))) return(unname(tools::md5sum(p)))
    .md5_eol_forms(p)[[2L]]
  }, "", USE.NAMES = FALSE)
}

# Is the file `f` the one a record's `md5` is of?  Its bytes or its text with
# either line end: a record made on Windows (or before) and a file made
# anywhere agree, in both directions
.md5_matches <- function(f, md5) {
  if (!length(md5) || is.na(md5) || !file.exists(f)) return(FALSE)
  if (identical(unname(as.character(tools::md5sum(f))), as.character(md5))) return(TRUE)
  as.character(md5) %in% .md5_eol_forms(f)
}

# Does this R's md5sum() take the bytes (`bytes =`, R 4.5)?
.md5_of_bytes <- function() {
  if (is.null(.code_hash_rec$bytes)) .code_hash_rec$bytes <- "bytes" %in% names(formals(tools::md5sum))
  .code_hash_rec$bytes
}

# The md5 of one program's inputs: `kind` (report, ard), the output and
# its own inputs; NULL when nothing is recorded.  (The environment's md5
# kept while it is the same.)
.code_hash_key <- function(kind, id, inputs) {
  env <- .code_hash_env_now()
  if (is.null(env)) return(NULL)
  if (!identical(.code_hash_rec$env, env)) {
    .code_hash_rec$env <- env
    .code_hash_rec$env_md5 <- .code_hash_md5(env)
  }
  .code_hash_md5(list(kind, id, inputs, .code_hash_rec$env_md5))
}

# the record's file for the study whose programs are written now
.code_hash_file <- function() {
  root <- .code_context$root
  if (is.null(root)) return(NULL)
  file.path(tflplanner_home(), "cache", "programs",
            paste0(.code_hash_md5(root), ".rds"))
}

# the record of the study now (read once a session; another study's when
# the context changes)
.code_hash_entries <- function() {
  f <- .code_hash_file()
  if (is.null(f)) return(NULL)
  if (!identical(.code_hash_rec$file, f)) {
    # (the last study's record written first)
    .code_hash_flush()
    .code_hash_rec$file <- f
    .code_hash_rec$dirty <- FALSE
    e <- if (file.exists(f)) tryCatch(readRDS(f), error = function(err) NULL)
    .code_hash_rec$entries <- if (is.list(e)) e else list()
  }
  .code_hash_rec$entries
}

# The record's file as another R process left it (.runs_state_bg_start(),
# #1204) taken in: its entries added to this session's (of one key the
# session's own), then written -- not the session's alone written over it
.code_hash_take_file <- function() {
  f <- .code_hash_rec$file
  if (is.null(f) || !file.exists(f)) return(invisible())
  disk <- tryCatch(readRDS(f), error = function(e) NULL)
  if (!is.list(disk)) return(invisible())
  mine <- .code_hash_rec$entries %||% list()
  for (prog in names(disk)) {
    e <- mine[[prog]] %||% list()
    add <- disk[[prog]][setdiff(names(disk[[prog]]), names(e))]
    # (its newest first: it was made for the study as it is now, and must not
    # fall off behind the older ones of a full record)
    mine[[prog]] <- utils::head(c(utils::head(add, 1L), e, add[-1L]), .code_hash_keep)
  }
  .code_hash_rec$entries <- mine
  .code_hash_rec$dirty <- TRUE
  .code_hash_flush()
}

# The checksum recorded for a program's inputs (`key`, .code_hash_key()),
# or NULL
.code_hash_get <- function(prog, key) {
  if (is.null(key)) return(NULL)
  e <- .code_hash_entries()[[prog]]
  h <- e[[key]]
  if (is.character(h) && length(h) == 1L) h else NULL
}

# a program's checksum recorded for its inputs (written to disk by
# .code_hash_flush())
.code_hash_put <- function(prog, key, hash) {
  if (is.null(key) || is.null(.code_hash_entries())) return(invisible())
  e <- .code_hash_rec$entries[[prog]] %||% list()
  if (identical(e[[key]], hash) && identical(names(e)[1L], key)) return(invisible())
  e[[key]] <- NULL
  e <- c(stats::setNames(list(hash), key), e)
  .code_hash_rec$entries[[prog]] <- e[seq_len(min(length(e), .code_hash_keep))]
  .code_hash_rec$dirty <- TRUE
  invisible()
}

# the record written, when it changed (a file of its own, then renamed: a
# reader never sees half of it)
.code_hash_flush <- function() {
  f <- .code_hash_rec$file
  if (!isTRUE(.code_hash_rec$dirty) || is.null(f)) return(invisible())
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile("programs-", tmpdir = dirname(f), fileext = ".rds")
  ok <- tryCatch({
    saveRDS(.code_hash_rec$entries, tmp)
    .rename_retry(tmp, f)
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!isTRUE(ok)) unlink(tmp)
  .code_hash_rec$dirty <- FALSE
  invisible()
}

# The checksum of a generated program file whose body is the one its banner
# was written for (written by tflplanner, untouched since); else NA
.program_file_hash <- function(f) {
  if (!file.exists(f)) return(NA_character_)
  have <- readLines(f, warn = FALSE, encoding = "UTF-8")
  chk <- sub("^#  Checksum   : *", "", grep("^#  Checksum   :", have, value = TRUE))
  if (!.body_intact(have, chk)) NA_character_ else .body_hash(have)
}
