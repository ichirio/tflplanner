# The state of a report program: checksums, edited copies, caches.
# Split from R/study.R by section; no code changed.

# ------------------------------------------------------------ the state

# A generated program carries a checksum of its own body in its banner.  A
# program whose body still matches it has not been touched since tflplanner
# wrote it; one that does not match was edited by hand.  Either is written
# again from the definition (a program is never edited: design 13-00), the
# edited one first copied to programs/.edited/.
.gen_line <- "^#  (Generated|Checksum|Definition)  *:"

.body_hash <- function(lines) .md5_lines(lines[!grepl(.gen_line, lines)])

# A program edited by hand, copied to programs/.edited/ before it is
# written again: named after its place under programs/ and the time
# (tfl_T-14-1-1_20261006-153000.R)
.edited_dir <- file.path("programs", ".edited")
.back_up_edited <- function(f, root) {
  dir <- file.path(root, .edited_dir)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  rel <- if (startsWith(f, root)) substring(f, nchar(root) + 2L) else basename(f)
  rel <- sub("^programs/", "", rel)
  dest <- file.path(dir, paste0(sub("[.][Rr]$", "", gsub("/", "_", rel, fixed = TRUE)),
                                "_", format(Sys.time(), "%Y%m%d-%H%M%S"), ".R"))
  file.copy(f, dest, overwrite = TRUE)
  invisible(dest)
}

.write_program <- function(code, f, def = NULL) {
  at <- grep("^#  Generated  :", code)[1L]
  code <- append(code, c(paste("#  Checksum   :", .body_hash(code)),
                         if (!is.null(def)) paste("#  Definition :", def)), at)
  writeLines(enc2utf8(code), f, useBytes = TRUE)
}

# A report's program says in its banner what it was written from: the md5
# of its definition (.program_key(): the report, the study's rows and
# settings it reads, the study's copy of its series) and the study's code
# options.  Its state is then the file and the definition only -- the
# program is not made again to compare (#1204; 200 s of a first open, 49 s
# of a save on 100 reports).  The md5 follows the study's definition only:
# not R's version (the serialization's header, which names it, is left
# out), not the packages'.
.program_def_md5 <- function(p, id) {
  b <- serialize(list(.program_key(p, id), .code_context$opts), NULL, xdr = FALSE, version = 3)
  .md5_raw(b[-seq_len(.ser_head())])
}
# (a current program's banner given the definition it is current for: the
# line put under its checksum, or set; its body as it is.  The file is
# written only when the line changes)
.program_def_set <- function(f, def) {
  have <- readLines(f, warn = FALSE, encoding = "UTF-8")
  if (identical(.program_def_of(have), def)) return(invisible(FALSE))
  have <- have[!grepl("^#  Definition :", have)]
  at <- grep("^#  Checksum   :", have)[1L]
  if (is.na(at)) return(invisible(FALSE))
  writeLines(enc2utf8(append(have, paste("#  Definition :", def), at)), f, useBytes = TRUE)
  invisible(TRUE)
}
# (whether a report's program file says, in its banner, it was written from
# the definition the planner has now)
.program_banner_current <- function(p, id, root) {
  if (!is.character(root) || length(root) != 1L || is.na(root)) return(FALSE)
  f <- file.path(root, study_layout()[["programs_tfl"]], report_info(p, id)$program)
  if (!file.exists(f)) return(FALSE)
  identical(.program_def_of(readLines(f, warn = FALSE, encoding = "UTF-8")), .program_def_md5(p, id))
}
.ser_head <- function() length(serialize(NULL, NULL, xdr = FALSE, version = 3)) - 4L
.program_def_of <- function(lines) {
  d <- sub("^#  Definition : *", "", grep("^#  Definition :", lines, value = TRUE))
  if (length(d)) d[1L] else NA_character_
}

# missing   no file yet
# current   untouched, and what tflplanner would write now
# todo      untouched, still the TODO data part
# generated untouched, but the definition has moved on: saving rewrites it
# edited    changed by hand: saving writes it again (the edited one kept
#           in programs/.edited/)
# A report's program as the definition writes it, kept while the
# definition is the same: the runs table asks for every report's again at
# each refresh (study_status()), and the definition rarely changed between
.program_cache <- new.env()
.program_code_last <- function(p, id) {
  .program_cache_fresh()
  # (kept report by report: an edit of one report -- a card of the table
  # builder -- writes the others' programs from the cache, #417)
  key <- .program_key(p, id)
  if (is.null(.program_cache$code[[id]]) || !identical(.program_cache$key[[id]], key)) {
    .program_cache$code[[id]] <- program_code(p, id)
    .program_cache$key[[id]] <- key
  }
  .program_cache$code[[id]]
}

# (the programs made on another day, or in another study's context: none)
.program_cache_fresh <- function() {
  if (!identical(.program_cache$date, Sys.Date()) ||
      !identical(.program_cache$opts, .code_context$opts)) {
    .program_cache$date <- Sys.Date()
    .program_cache$opts <- .code_context$opts
    .program_cache$code <- list()
    .program_cache$key <- list()
  }
  invisible()
}

# What a report's program is written from: the planner with the other
# reports' own rows of the sheets, listings, figures and spec left out
# (the study's rows, the patterns', the ARD definition and the report
# list kept whole), and whether its spec is in step with the sheets
.program_key <- function(p, id) {
  # (the planner cut by report once for all its reports)
  if (!identical(.program_cache$cut_of, p)) {
    cut <- function(d) {
      if (!is.data.frame(d) || !"output_id" %in% names(d)) return(list(all = d))
      o <- d$output_id
      shared <- is.na(o) | startsWith(o, "@")
      c(list(shared = d[shared, , drop = FALSE]),
        split(d[!shared, , drop = FALSE], o[!shared]))
    }
    q <- p
    q$sheets <- q$lf <- q$fig_designs <- q$spec <- NULL
    q$study <- .program_key_study(p$study)
    .program_cache$cut <- list(sheets = lapply(p$sheets, cut), lf = lapply(p$lf, cut), rest = q,
                               in_step = !is.null(p$spec) && !is.null(p$spec$base) &&
                                 .same_planner(p$spec$base, p))
    .program_cache$cut_of <- p
  }
  ct <- .program_cache$cut
  mine <- function(parts) lapply(parts, function(x) list(x$all, x$shared, x[[id]]))
  list(ct$rest, sheets = mine(ct$sheets), lf = mine(ct$lf),
       fig = p$fig_designs[intersect(id, names(p$fig_designs))],
       spec_output = p$spec$outputs[[id]], spec_study = .program_key_spec_study(p$spec$study),
       series_copy = .program_key_series(p),
       in_step = ct$in_step)
}

# The study's copy of its series (spec/series/<series>/): each file's md5.
# A report is resolved on the copy's templates (its style, the study's
# look), which tflspec reads from the study folder, so an edit of the copy
# -- the Study tab's plan_cells, the Page dialog's style -- makes the
# report's program again (review 2026-12-06, finding 1).  Read at each
# call: the files change on disk without the planner changing.
.program_key_series <- function(p) {
  dir <- .code_context$root %||% p$spec$study$dir
  if (!is.character(dir) || length(dir) != 1L || is.na(dir) || !nzchar(dir)) return(NULL)
  .series_copy_md5(dir)
}

# The study keys a report's program is written from (#738): the planner's
# own study keys, .study_keys -- rounding (the study's, forced: options.yml
# `rounding:`), output_path (programs.R, the RTF's place), program_dir.
# The study's own settings (treatment, sd_missing, adam_levels) reach a
# program through the spec's study.yml settings: (kept whole below).
.program_key_study <- function(study) {
  if (is.null(study)) return(NULL)
  study[intersect(unlist(.study_keys, use.names = FALSE), names(study))]
}

# The study's spec as a program reads it: study.yml without the study's
# description fields and the save's stamps.  tflspec writes a report's code
# from study.yml's settings: (spec_report.R, spec_setup.R, table_spec.R,
# template defaults settings.<key>), tokens: and the rest
# of the spec (defaults, styles, patterns, data); none of these fields.
# Their values reach a page as tflspec's STUDY_* tokens (canon 12-01),
# which only the study setup's options(rtfreporter.tokens =) says (a
# report's code leaves the study's tokens to it): the setup is written at
# each save, no report's program again.
# (the fields from tflspec's list, .study_fields(): study_id is read)
.program_key_unread <- function() {
  c(setdiff(.study_fields(), "study_id"), "created", "updated", "tflplanner")
}
.program_key_spec_study <- function(st) {
  if (is.list(st) && is.list(st$study)) {
    st$study <- st$study[setdiff(names(st$study), .program_key_unread())]
  }
  st
}

# its checksum, kept with it.  A program not made in this session for its
# key: the checksum recorded for the same inputs in an earlier one
# (R/program_hashes.R), without making it (#749)
.program_hash_last <- function(p, id) {
  .program_cache_fresh()
  key <- .program_key(p, id)
  made <- !is.null(.program_cache$code[[id]]) && identical(.program_cache$key[[id]], key)
  rec <- NULL
  if (!made) {
    rec <- .code_hash_key("report", id, key)
    h <- .code_hash_get(id, rec)
    if (!is.null(h)) return(h)
  }
  code <- .program_code_last(p, id)
  if (is.null(.program_cache$hash)) .program_cache$hash <- list()
  if (is.null(.program_cache$hash[[id]]) ||
      !identical(.program_cache$hash[[id]]$code, code)) {
    .program_cache$hash[[id]] <- list(code = code, hash = .body_hash(code))
    .code_hash_put(id, rec %||% .code_hash_key("report", id, key), .program_cache$hash[[id]]$hash)
  }
  .program_cache$hash[[id]]$hash
}

.program_state <- function(p, id, f) {
  if (!file.exists(f)) return("missing")
  # (the file as last read, the definition the same: its state again,
  # without reading it)
  md5 <- unname(tools::md5sum(f))
  def <- .program_def_md5(p, id)
  hit <- .state_cache[[f]]
  if (!is.null(hit) && identical(hit$md5, md5) && identical(hit$def, def)) return(hit$state)
  have <- readLines(f, warn = FALSE, encoding = "UTF-8")
  rec <- .program_def_of(have)
  # (written from this very definition: current or todo -- or edited --
  # read from the banner.  Else -- a definition that moved on, or a banner
  # an earlier tflplanner wrote -- compared with the program made again,
  # as before: the definition's md5 takes in more than the program reads,
  # so a new one does not by itself mean a new program)
  state <- if (identical(rec, def)) .program_state_def(have, rec, def) else
    .program_state_read(f, .program_hash_last(p, id))
  .state_cache[[f]] <- list(md5 = md5, def = def, state = state)
  state
}
# (the state from the banner: edited when its body is not its checksum's;
# current when written from this definition; else the definition moved on)
.program_state_def <- function(have, rec, def) {
  chk <- sub("^#  Checksum   : *", "", grep("^#  Checksum   :", have, value = TRUE))
  if (!length(chk) || !identical(chk[1L], .body_hash(have))) return("edited")
  if (!identical(rec, def)) return("generated")
  if (any(grepl("tflplanner: the data part of", have, fixed = TRUE))) "todo" else "current"
}
.state_cache <- new.env()

# The line a report's program shows for its state (the screens' program_state
# / ard_prog_state): the English text, to be passed to t().  The texts every
# state shares are here; `...` are the states' own wording of the screen
# (missing = , generated = , todo = ), a state with none being an error.
.program_state_text <- function(st, ...) {
  own <- list(...)
  switch(st,
    current = "The saved program is the one below.",
    edited = "The saved program was edited by hand. Saving writes it again from the definition (the edited one is kept in programs/.edited/).",
    own[[st]] %||% stop("No text for the program state ", st, ".", call. = FALSE))
}
.program_state_read <- function(f, last) {
  have <- readLines(f, warn = FALSE, encoding = "UTF-8")
  chk <- sub("^#  Checksum   : *", "",
             grep("^#  Checksum   :", have, value = TRUE))
  h <- .body_hash(have)
  if (!length(chk) || !identical(chk[1L], h)) return("edited")
  if (identical(h, last)) {
    if (any(grepl("tflplanner: the data part of", have, fixed = TRUE))) {
      return("todo")
    }
    return("current")
  }
  "generated"
}

.mtime <- function(f) {
  if (length(f) && file.exists(f)) file.mtime(f) else as.POSIXct(NA)
}

# The lines of a preview's log, or NULL when it cannot be read now.  While
# the program runs, Windows keeps its log locked ("Permission denied"): that
# is "not ready yet", read again when the run ends (the status is read again
# then), not a warning in the R console.  Only this one read is quiet.
.read_log_lines <- function(f) {
  tryCatch(readLines(f, warn = FALSE, encoding = "UTF-8"),
           warning = function(w) NULL, error = function(e) NULL)
}

# Did the log stop with an error (a log not readable yet: no)
.log_failed <- function(f) {
  x <- .read_log_lines(f)
  !is.null(x) && any(grepl("^Error|Execution halted", x))
}
