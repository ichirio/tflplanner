# The state of a report program: checksums, edited copies, caches.
# Split from R/study.R by section; no code changed.

# ------------------------------------------------------------ the state

# A generated program carries a checksum of its own body in its banner.  A
# program whose body still matches it has not been touched since tflplanner
# wrote it; one that does not match was edited by hand.  Either is written
# again from the definition (a program is never edited: design 13-00), the
# edited one first copied to programs/.edited/.
.gen_line <- "^#  (Generated|Checksum)  *:"

.body_hash <- function(lines) .md5_lines(lines[!grepl(.gen_line, lines)])
# Is `chk`, the checksum a program's banner says, its body's?  (A program
# written on Windows before has the one of lines that end in "\r\n".)
.body_intact <- function(lines, chk) {
  if (!length(chk) || is.na(chk[1L])) return(FALSE)
  body <- lines[!grepl(.gen_line, lines)]
  identical(chk[1L], .md5_lines(body)) || identical(chk[1L], .md5_lines(body, "\r\n"))
}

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
  .keep_copy(f, dest, overwrite = TRUE)
}

# (its checksum, invisibly)
.write_program <- function(code, f) {
  at <- grep("^#  Generated  :", code)[1L]
  chk <- .body_hash(code)
  code <- append(code, paste("#  Checksum   :", chk), at)
  .save_write(f, .write_lf(code, f))
  invisible(chk)
}

# What each report's program was written from, kept beside the programs
# (programs/tfl/.definitions.csv: the program's file, its checksum, the md5
# of its definition -- .program_key(): the report, the study's rows and
# settings it reads, the study's copy of its series -- and the study's code
# options).  A program whose checksum and definition are the ones recorded
# is current, or todo, read from its file: the program is not made again to
# compare (#1204; 200 s of a first open, 49 s of a save on 100 reports).
# The md5 follows the study's definition only: not R's version (the
# serialization's header, which names it, is left out), not the packages'.
# (Beside the programs, not in their banners: a program's file changes only
# when its code does -- a run's md5 of it stays the run's.
# "3:<md5>:<names>": the code lists of the study the program asked for when it
# was made, found or not (.program_lists()): their content alone is in the md5)
.program_def_md5 <- function(p, id) {
  paste0("3:", .program_md5_of(.program_key(p, id)), ":", paste(.program_lists(p, id) %||% "*", collapse = "\t"))
}
.program_md5_of <- function(key) {
  b <- serialize(list(key, .code_context$opts), NULL, xdr = FALSE, version = 3)
  .md5_raw(b[-seq_len(.ser_head())])
}
# (the definition as the records had it with every code list of the study in it:
# such a record counts as today's, and is then written as today's,
# .program_def_current())
.program_def_md5_old <- function(p, id) {
  # safe: a report whose definition is not told has no such record
  tryCatch(paste0("2:", .program_md5_of(.program_key(p, id, lists = NULL))), error = function(e) NULL)
}

# The study's code lists report `id`'s program asked for when it was last made
# (tflspec notes them, .lists_asked()): made in this session, else as the record
# beside the programs says, or the home's (R/program_hashes.R); NULL: not known,
# every list counts
.program_lists <- function(p, id) {
  .program_cache_fresh()
  root <- .code_context$root
  at <- paste0(root, "\r", id)
  hit <- .program_cache$lists[[at]]
  if (!is.null(hit)) return(hit)
  if (is.null(root)) return(NULL)
  x <- .program_defs(file.path(root, study_layout()[["programs_tfl"]]))
  d <- x$definition[x$program == report_info(p, id)$program]
  said <- if (length(d) == 1L && startsWith(d, "3:")) sub("^3:[^:]*:", "", d) else
    .code_hash_get(paste(id, "lists"), "last")
  if (is.null(said)) return(NULL)
  .program_cache$lists[[at]] <- strsplit(said, "\t", fixed = TRUE)[[1L]]
}
# The study's lists a report's own code lists refer to ({list: SEX})
.list_refs <- function(o) {
  unlist(lapply(names(o$codelists), function(v) {
    x <- o$codelists[[v]]
    if (is.list(x) && any(c("list", "codes") %in% names(x))) x$list %||% v
  }))
}
# The lists `names` of `cl` as a key has them: each one's codes, labels and looks,
# and whose it is; nothing for one the study has not got
.lists_of_key <- function(cl, names) {
  plain <- .tflspec_fn(".lists_plain")(cl)
  if (is.null(names) || "*" %in% names) return(plain)
  lapply(stats::setNames(nm = names), function(nm) {
    list(plain[[nm]], attr(plain, "display")[[nm]], attr(plain, "unlabelled")[[nm]], attr(plain, "from")[nm] %in% "study")
  })
}
.ser_head <- function() length(serialize(NULL, NULL, xdr = FALSE, version = 3)) - 4L
.def_file_name <- ".definitions.csv"
.def_file <- function(dir) file.path(dir, .def_file_name)
.def_memo <- new.env()
# (the folder's records: a data frame program, checksum, definition; read
# again only when the file changed)
.program_defs <- function(dir) {
  df <- .def_file(dir)
  none <- data.frame(program = character(), checksum = character(),
                     definition = character(), stringsAsFactors = FALSE)
  if (!file.exists(df)) return(none)
  k <- unname(tools::md5sum(df))
  hit <- .def_memo[[df]]
  if (!is.null(hit) && identical(hit$k, k)) return(hit$x)
  x <- tryCatch(utils::read.csv(df, colClasses = "character"), error = function(e) NULL)
  if (!is.data.frame(x) || !all(names(none) %in% names(x))) x <- none
  x <- x[names(none)]
  .def_memo[[df]] <- list(k = k, x = x)
  x
}
# (records put: a named list program = c(checksum, definition); the file
# written once, only when a record changed)
.program_defs_put <- function(dir, recs) {
  if (!length(recs) || !dir.exists(dir)) return(invisible(FALSE))
  x <- .program_defs(dir)
  new <- data.frame(program = names(recs), checksum = vapply(recs, `[[`, "", 1L),
                    definition = vapply(recs, `[[`, "", 2L), stringsAsFactors = FALSE)
  y <- rbind(x[!x$program %in% new$program, , drop = FALSE], new)
  y <- y[order(y$program), , drop = FALSE]
  rownames(y) <- NULL
  if (identical(y, x)) return(invisible(FALSE))
  .save_write(.def_file(dir), .write_csv_lf(y, .def_file(dir)))
  invisible(TRUE)
}
.program_checksum <- function(lines) {
  chk <- sub("^#  Checksum   : *", "", grep("^#  Checksum   :", lines, value = TRUE))
  if (length(chk)) chk[1L] else NA_character_
}
# (whether a program's record is for this checksum and definition; `def_old`,
# the definitions of before -- .program_def_md5_old() -- are worked out only
# for a record of before, which is then written as today's)
.program_def_current <- function(f, chk, def, def_old = NULL) {
  x <- .program_defs(dirname(f))
  k <- match(basename(f), x$program)
  if (is.na(k) || is.na(chk) || !identical(x$checksum[k], chk)) return(FALSE)
  if (identical(x$definition[k], def)) return(TRUE)
  old <- !startsWith(x$definition[k], "3:") && x$definition[k] %in% def_old
  # (as today's record of one whose lists are not known: every list in its key)
  # safe: a look at a study that cannot be written to does not stop: its record stays the one of before
  if (old) tryCatch(.program_defs_put(dirname(f), stats::setNames(list(c(chk, paste0("3:", sub("^2:", "", def_old), ":*"))), basename(f))), error = function(e) NULL)
  old
}
# (whether a report's program is recorded as written from the definition
# the planner has now)
.program_banner_current <- function(p, id, root) {
  if (!is.character(root) || length(root) != 1L || is.na(root)) return(FALSE)
  f <- file.path(root, study_layout()[["programs_tfl"]], report_info(p, id)$program)
  if (!file.exists(f)) return(FALSE)
  .program_def_current(f, .program_checksum(readLines(f, warn = FALSE, encoding = "UTF-8")),
                       .program_def_md5(p, id), .program_def_md5_old(p, id))
}

# missing   no file yet
# current   untouched, and what tflplanner would write now
# todo      untouched, a part of it not defined yet
# generated untouched, but the definition has moved on: saving rewrites it
# unwritten not the definition's, and no program can be written from that
#           (attribute `why`: the error): the file is of an earlier one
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
    made <- .tflspec_fn(".lists_asked")(function() program_code(p, id))
    .program_cache$code[[id]] <- made$value
    .program_cache$lists[[paste0(.code_context$root, "\r", id)]] <- sort(unique(c(made$asked, .rv_lists(p, .program_reads(p, id)))))
    .program_cache$key[[id]] <- .program_key(p, id)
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
    .program_cache$lists <- list()
  }
  invisible()
}

# What a report's program is written from: its object and those of the reports
# it reads (a figure printing a table's numbers takes its code lists,
# .fig_codelists()), the study's own, the study's copy of its series
.program_key <- function(p, id, lists = .program_lists(p, id)) {
  ids <- .program_reads(p, id)
  q <- .program_key_beside(p)
  st <- .program_key_spec_study(p$spec$study, ids)
  if (!is.null(st)) st["codelists"] <- list(.lists_of_key(st$codelists, lists))
  list(q, outputs = p$spec$outputs[ids], study = st,
       series_copy = .program_key_series(p), ard_ok = .program_key_ard_ok(p))
}
# (what waits beside the spec, the study's own settings)
.program_key_beside <- function(p) {
  q <- unclass(p)
  attributes(q) <- list(names = names(q))
  structure(c(list(study = .program_key_study(p$study)), q[names(q) != "spec"]), class = "tflplanner")
}
# (whether the ARD definition holds: a table's program is written without it
# when it does not, whichever report's rows stop it)
.program_key_ard_ok <- function(p) {
  .rv_once(.rv_made(p$spec), "ard_ok", !is.null(tryCatch(.ard_spec_last(p$ard), error = function(e) NULL)))
}

# The reports a report's program is made from: itself, and the table a
# figure prints the numbers of (ard_source table:<id>)
.program_reads <- function(p, id) {
  src <- tryCatch(.fig_ard_source(p, id), error = function(e) NULL)
  unique(c(id, if (identical(src$kind, "table")) src$id))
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
  # (a pass over every report -- .code_hash_pass() -- reads the copy once:
  # its files do not change during it)
  pass <- .code_hash_rec$pass
  if (is.null(pass)) return(.series_copy_md5(dir))
  m <- pass$series[[dir]]
  if (is.null(m)) {
    m <- .series_copy_md5(dir)
    .code_hash_rec$pass$series[[dir]] <- m
  }
  m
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
# (nor the values of the study's tokens, #749: programs/study_setup.R says
# them, options(rtfreporter.tokens = ), and a program leaves them to it --
# its names only, whether a line of its page has a value.  The value stays
# in the key where it reaches a program or its lines: a token of the
# report's own words (OUTPUT_KIND_TABLE makes OUTPUT_LABEL "Table 14.1.1"), one
# that prints nothing (its line is left out), and any value while the
# programs are written without the study's setup)
.program_key_tokens <- function(tk) {
  if (!isTRUE((.code_context$opts %||% options())[["tflspec.study_setup"]])) return(tk)
  nm <- names(tk)
  if (is.null(nm)) return(tk)
  for (i in seq_along(tk)) {
    v <- tk[[i]]
    if (is.na(nm[i]) || startsWith(nm[i], "OUTPUT_") || !is.character(v) || is.object(v) || length(v) != 1L || is.na(v) ||
        !grepl("[^[:space:][:punct:]]", gsub("\\n", "\n", v, fixed = TRUE)) || trimws(v) %in% c("(none)", "(empty)", "NA")) next
    tk[[i]] <- "a value"
  }
  tk
}
# (and of the TOC, the report's own entry: another report's description
# edited made every report's key new, and a save made all their programs
# again -- #1203 G3)
.program_key_spec_study <- function(st, id = NULL, with_dir = FALSE) {
  # (the study's folder is no part of what a program is written from -- a
  # program holds no path of it: a study moved, copied or taken in elsewhere
  # keeps its definitions, and no program is made again to compare)
  if (is.list(st) && !with_dir) st$dir <- NULL
  if (is.list(st) && is.list(st$study)) {
    st$study <- st$study[setdiff(names(st$study), .program_key_unread())]
    if (length(st$study$tokens)) st$study$tokens <- .program_key_tokens(st$study$tokens)
  }
  if (is.list(st) && is.list(st$options) && length(st$options$tokens)) {
    st$options$tokens <- .program_key_tokens(st$options$tokens)
  }
  # (the R of a dataset, `then:`, is run by programs/study_setup.R: no report's
  # program has it, and an ARD's definition counts it on its own)
  if (is.list(st) && is.list(st$data$datasets) && isTRUE((.code_context$opts %||% options())[["tflspec.study_setup"]])) {
    st$data$datasets <- lapply(st$data$datasets, function(d) if (is.list(d)) d[names(d) != "then"] else d)
  }
  # (a report with no entry of its own -- a part taking its number's
  # entry -- keeps the whole TOC)
  if (!is.null(id) && is.list(st) && is.list(st$toc) && is.list(st$toc$outputs)) {
    own <- Filter(function(e) e$id %in% id, st$toc$outputs)
    if (length(own)) st$toc$outputs <- own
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
  if (!made) {
    h <- .code_hash_get(id, .code_hash_key("report", id, key))
    if (!is.null(h)) return(h)
  }
  code <- .program_code_last(p, id)
  if (is.null(.program_cache$hash)) .program_cache$hash <- list()
  if (is.null(.program_cache$hash[[id]]) ||
      !identical(.program_cache$hash[[id]]$code, code)) {
    .program_cache$hash[[id]] <- list(code = code, hash = .body_hash(code))
    # (its key as it is now: the lists it asked for are known once it is made)
    .code_hash_put(id, .code_hash_key("report", id, .program_key(p, id)), .program_cache$hash[[id]]$hash)
    .code_hash_put(paste(id, "lists"), "last", paste(.program_lists(p, id), collapse = "\t"))
  }
  .program_cache$hash[[id]]$hash
}

# (`def`: its definition's md5, when the caller has it)
.program_state <- function(p, id, f, def = .program_def_md5(p, id)) {
  if (!file.exists(f)) return("missing")
  # (the file as last read, the definition the same: its state again,
  # without reading it)
  md5 <- unname(tools::md5sum(f))
  hit <- .state_cache[[f]]
  if (!is.null(hit) && identical(hit$md5, md5) && identical(hit$def, def)) return(hit$state)
  have <- readLines(f, warn = FALSE, encoding = "UTF-8")
  chk <- .program_checksum(have)
  # (recorded as written from this very definition: current or todo -- or
  # edited -- read from the file.  Else -- a definition that moved on, a
  # program without a record -- compared with the program made again, as
  # before: the definition's md5 takes in more than the program reads, so
  # a new one does not by itself mean a new program)
  known <- .program_def_current(f, chk, def, .program_def_md5_old(p, id)) && !.program_asks_no_ard(p, id, have)
  state <- if (known) .program_state_file(have, chk) else
    tryCatch(.program_state_read(f, .program_hash_last(p, id)), error = function(e) structure("unwritten", why = e))
  # (not kept: what stopped it may be mended with the definition the same)
  if (state == "unwritten") return(state)
  # (made to compare: its definition names the lists it asked for now)
  .state_cache[[f]] <- list(md5 = md5, def = if (known) def else .program_def_md5(p, id), state = state)
  state
}
# A report's program as its file in the open study has it, when that is what
# its definition gives; NULL: no such file, or another program
.program_code_saved <- function(p, id) {
  root <- .code_context$root
  if (is.null(root)) return(NULL)
  f <- file.path(root, study_layout()[["programs_tfl"]], report_info(p, id)$program)
  if (.program_state(p, id, f) %in% c("current", "todo")) readLines(f, warn = FALSE, encoding = "UTF-8")
}
# (the state from the file: edited when its body is not its checksum's)
.program_state_file <- function(have, chk) {
  if (!.body_intact(have, chk)) return("edited")
  if (.program_todo(have)) "todo" else "current"
}
# (whether a program stops because a part of its report is not defined yet:
# the line tflspec writes for it)
.program_todo <- function(have) any(grepl("^ *stop\\(\"tflplanner: the .* is still to be written\\.\"\\)", have))
# (whether a program of before asks for an ARD no program makes: its table has
# no analyses, so it is not defined yet and its program is written anew)
.program_asks_no_ard <- function(p, id, have) {
  any(grepl("The study ARD has no rows for", have, fixed = TRUE)) && .no_ard(p, id)
}
.no_ard <- function(p, id) !id %in% .ard_report_ids(p) && is.null(.ard_import_of(p, id))
# (whether a table whose program is to be saved is not defined yet: no analyses,
# and the program it gets stops for that)
.report_undefined <- function(p, id, type) {
  identical(type, "table") && .no_ard(p, id) && .program_todo(.program_code_last(p, id))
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
  if (!.body_intact(have, chk)) return("edited")
  if (identical(.body_hash(have), last)) {
    if (.program_todo(have)) {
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

# A log's own error lines, for a reader who does not look to its end:
# logrx's "Errors:" section, else (a preview's log) the first error R wrote
# (.first_error()); none: character()
.log_error_lines <- function(x) {
  at <- grep("Errors and Warnings", x, fixed = TRUE)
  if (length(at)) {
    rest <- x[seq_along(x) > at[length(at)]]
    from <- which(trimws(rest) == "Errors:")
    if (length(from)) {
      rest <- rest[seq_along(rest) > from[1L]]
      to <- grep("^(Warnings:|-{10,})", rest)
      if (length(to)) rest <- rest[seq_len(to[1L] - 1L)]
      return(trimws(rest[nzchar(trimws(rest))]))
    }
  }
  e <- .first_error(x)
  if (is.na(e) || !nzchar(e)) character() else e
}

# Did the log stop with an error (a log not readable yet: no); R's error
# line in any language the app speaks (.first_error(), #1299)
.log_failed <- function(f) {
  x <- .read_log_lines(f)
  !is.null(x) && (!is.na(.first_error(x)) || any(grepl("Execution halted", x, fixed = TRUE)))
}
