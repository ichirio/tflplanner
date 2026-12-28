# The ARD programs: one per output, in programs/ard/.  Each sources the
# study's setup, programs/study_setup.R, whose ARD section holds what they
# all use: cards, the statistics tflplanner computes, stat_fmt, and the
# option that makes save_ard() record the study setup (tflspec#1038).
#
#   programs/ard/<output_id>.R    one output's analyses: its data, its analysis
#                                 sets, one cards / cardx call per analysis;
#                                 it saves that output's ARD to its own file,
#                                 output/ard/report/<output_id>.rds, and
#                                 records the build in <output_id>.csv there
#   programs/ard/autoexec_ard.R   the official run of them all: a batch
#                                 folder with each program's log (logrx),
#                                 the study ARD (collect_ard() of the
#                                 reports' files, at the run's end) and the
#                                 code (programs/batch.R)
#
# Run on its own -- from the app or in RStudio -- an ARD program is a
# preview: it updates the study's working ARD, so tables can be made from
# it, and keeps no log.  The report programs are in programs/tfl/.
#
# Like the report programs, a generated ARD program carries a checksum, and
# follows the definition on every save: one edited by hand is written again
# too, its edited copy first put in programs/.edited/.
#
# The text of each output's program is tflspec's (tflspec::tfl_ard_program(),
# tflspec#910 G5-1c), and so is study_setup.R's ARD section
# (tflspec::tfl_setup_program()).  A study's ard_setup.R of before is removed
# on its next save (it has a checksum).

.ard_prog_name <- function(output_id) {
  paste0(gsub("[^A-Za-z0-9._-]", "_", output_id), ".R")
}

.ard_autoexec_file <- "autoexec_ard.R"

#' The ARD programs of a study
#'
#' `ard_program_code()` is one output's program, `programs/ard/<output_id>.R`.
#' It sources the study's setup (`programs/study_setup.R`, see
#' [study_setup_code()]), whose ARD section holds cards, the statistics
#' tflplanner computes ([tflspec::tfl_ard_statistics()], the company
#' standards' catalog), the stat_fmt formats, and the option that makes
#' `save_ard()` (the study's `programs/study_helpers.R`, see
#' [study_helpers_code()]) record the study setup each ARD was built with.
#' `ard_autoexec_code()` is
#' `programs/ard/autoexec_ard.R`, which runs them from the study folder --
#' all, or the ones named (`Rscript programs/ard/autoexec_ard.R T-14-1-1`)
#' -- each in its own R process with its log in `logs/ard/`.
#'
#' @param spec An [tflspec::tfl_ard_spec()].
#' @param output_id The output.
#' @param date The date stamped in the banner.
#' @param dir The study folder: the fingerprint recorded with the ARD reads
#'   the study's own analysis functions (its key `source`) from it.
#' @param codelists The reports' code lists (the table definition's
#'   `codelists` sheet, every row a report's), or `NULL`: each column the
#'   report's analyses read that its code lists list becomes a factor in
#'   their order before the analyses, so the ARD keeps the order and counts
#'   a value no record has (0) ([tflspec::tfl_ard_code()]).  They are part of
#'   the fingerprint.
#' @return The code, one element per line.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it makes the sample study)
#' s <- create_sample_study(run = FALSE)
#' spec <- tflspec::tfl_ard_spec(s$planner$ard)
#' head(ard_program_code(spec, spec$analyses$output_id[1]), 12)
#' }
#' options(old)
#' @export
ard_program_code <- function(spec, output_id, date = Sys.Date(), dir = ".",
                             codelists = NULL) {
  .with_study_code(.ard_program_code(spec, output_id, date, dir, codelists))
}

# The company's ARD catalogs, as tflspec's ARD programs and study_setup.R's
# ARD section take them
.ard_standards <- function() {
  list(ard_statistics = .std_ard_statistics(), ard_methods = .std_ard_methods())
}

.ard_program_code <- function(spec, output_id, date = Sys.Date(), dir = ".",
                              codelists = NULL) {
  ctx <- .live_context_args()
  tflspec::tfl_ard_program(spec, output_id, standards = .ard_standards(), dir = dir,
                           codelists = codelists, attached = ctx$attached,
                           study_code = ctx$study_code, layout = study_layout(),
                           date = date, generator = .setup_generator())
}

#' @rdname ard_program_code
#' @export
ard_autoexec_code <- function(spec, date = Sys.Date()) {
  lay <- study_layout()
  c(.autoexec_banner(file.path(lay[["programs_ard"]], .ard_autoexec_file),
                     "Official run of the ARD programs, one per output.",
                     "T-14-1-1         only these", date),
    .autoexec_body("ard"))
}

# missing / current / generated / edited, as a report program's
.ard_program_state <- function(code, f) {
  if (!file.exists(f)) return("missing")
  have <- readLines(f, warn = FALSE, encoding = "UTF-8")
  chk <- sub("^#  Checksum   : *", "",
             grep("^#  Checksum   :", have, value = TRUE))
  # an earlier tflplanner wrote its autoexec without a checksum
  if (!length(chk) && any(grepl("^#  Generated  : tflplanner", have))) {
    return("generated")
  }
  if (!.body_intact(have, chk)) return("edited")
  if (identical(.body_hash(have), .body_hash(code))) "current" else "generated"
}

# write a generated program (one edited by hand copied to
# programs/.edited/ first); the file's row of what the save did
.put_program <- function(code, f, root) {
  # (the same code over the file it wrote, untouched since: unchanged --
  # without reading the file again; #417, a save after a card's edit)
  md5 <- if (file.exists(f)) unname(tools::md5sum(f))
  hit <- .put_cache[[f]]
  if (!is.null(md5) && !is.null(hit) && identical(hit$md5, md5) && identical(hit$code, code)) {
    return("unchanged")
  }
  state <- .ard_program_state(code, f)
  if (state != "current") {
    if (state == "edited") .back_up_edited(f, root)
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    .write_program(code, f)
  }
  .put_cache[[f]] <- list(md5 = unname(tools::md5sum(f)), code = code)
  switch(state, current = "unchanged", edited = "rewritten", "written")
}
.put_cache <- new.env()

.ard_prog_cache <- new.env()

# An output's ARD program; one whose analyses make no ARD (only the object
# named `ard` joins the study ARD, tflspec#1037) a program that stops with
# tflspec's message, which it keeps as attribute `no_ard`: its run fails
# saying why, and the other outputs' programs are written as ever
.ard_program_or_stop <- function(spec, id, root, codelists) {
  tryCatch(ard_program_code(spec, id, dir = root, codelists = codelists),
           tflspec_no_report_ard = function(e) {
             msg <- conditionMessage(e)
             rule <- paste0("# ", strrep("=", 76L))
             structure(c(
               rule,
               paste("#  Program    :", file.path(study_layout()[["programs_ard"]], .ard_prog_name(id))),
               paste0("#  Output     : ", id, " -> no ARD: its analyses make no object named `ard`"),
               paste("#  Generated  :", .setup_generator(), format(Sys.Date())),
               rule, "",
               sprintf("stop(%s, call. = FALSE)", .r_string(msg)), ""),
               no_ard = msg)
           })
}

# The rows of a table (an ARD sheet, the code lists) by report: a function
# of an output ID giving its own rows and those of no report (blank, a
# pattern's), in their order.  One without output IDs is every report's.
.ard_rows_by_report <- function(d) {
  if (!is.data.frame(d) || !"output_id" %in% names(d)) return(function(id) d)
  o <- as.character(d$output_id)
  every <- which(is.na(o) | !nzchar(o) | startsWith(o, "@"))
  own <- split(seq_along(o), o)
  function(id) {
    x <- d[sort(union(every, own[[id]])), , drop = FALSE]
    rownames(x) <- NULL
    x
  }
}

# The ARD definition tflspec makes from the object, for one report or (NULL)
# the whole study: kept there for the last few, so asking again is a lookup.
# An object that cannot be made stops, naming the report.
# What a report's ARD definition is made from, as a key (the study, the
# report, the files besides the reports): the inner form itself is not made
# to ask whether it is the same.  A planner with sheets only: the form.
.ard_own_key <- function(obj, id) {
  if (!is.list(obj) || is.null(obj$study) || is.null(obj$outputs)) return(.ard_inner_form(obj, id))
  # (what is the same for every report of one study object -- the study as
  # text, its files by md5 -- made once; only the report's part for each id)
  common <- .own_common$value
  if (is.null(common) || !identical(.own_common$study, obj$study)) {
    ns <- asNamespace("tflspec")
    files <- get0(".ard_inner_files_key", envir = ns, mode = "function", inherits = FALSE)
    # (the study by the md5 of its files, not where it is read from -- a view
    # folder differs by session)
    k <- if (!is.null(files)) files(obj$study$dir)
    # (study.yml says when it was saved and by which versions: no part of what
    # the definition is made from; its keys are in the study object)
    if (!is.null(k)) k$md5 <- k$md5[basename(k$files) != "study.yml"]
    st <- obj$study
    st[c("dir", "created", "updated", "tflplanner", "packages")] <- NULL
    if (is.list(st$study) && !is.data.frame(st$study)) st$study[c("created", "updated", "tflplanner", "packages")] <- NULL
    common <- list(.ard_text_md5(st), k$md5)
    .own_common$study <- obj$study
    .own_common$value <- common
  }
  # (the report as written out as text, which a new session makes the same,
  # as an object's serialisation does not)
  rel <- attr(obj, "where")[[id]]
  file_text <- if (!is.null(rel)) attr(obj, "text")[[rel]]
  list(if (!is.null(file_text)) file_text else .ard_text_md5(obj$outputs[[id]]), common[[1L]], common[[2L]])
}
.own_common <- new.env()
.ard_text_md5 <- function(x) .code_hash_md5(deparse(x, control = c("keepNA", "keepInteger", "niceNames", "showAttributes")))
.ard_inner_form_or_error <- function(x, id = NULL) {
  tryCatch(.ard_inner_form(.ard_hand_over(x), id), error = function(e) e)
}
.ard_inner_form <- function(obj, id = NULL) {
  get0(".ard_given", envir = asNamespace("tflspec"), mode = "function", inherits = FALSE)(obj, id, "the ARD programs", asked = !is.null(id))$spec
}

# The fingerprint of each report's ARD definition (tflspec's
# tfl_ard_spec_hash()), kept by the report's own part of the definition: an
# edit of one report made every report's again, twice (#1203).  Kept for the
# study folder and the files it reads besides: the series' methods file and
# the source files the definition names.  `tag`: which reading of the
# definition (the fingerprint's variants, .ard_hash_variants()), each kept
# on its own
.ard_hash_cache <- new.env()
.ard_hashes <- function(obj, ids, dir, codelists, tag = "", rounding = TRUE, adam_meta = TRUE) {
  # (the report's ARD definition as tflspec makes it from the object; the
  # variants of the fingerprint leave the study's rounding or its adam_meta out)
  inner_of <- function(id) .ard_own_key(obj, id)
  inner_form <- function(id) {
    sp <- .ard_inner_form(obj, id)
    if (!rounding && is.data.frame(sp$study)) sp$study <- sp$study[!sp$study$key %in% "rounding", , drop = FALSE]
    if (!adam_meta) sp$adam_meta <- NULL
    sp
  }
  methods <- file.path(tflspec::tfl_series_dir(tflspec::.style_series_default), "ard_methods.yml")
  of <- list(dir, methods, as.numeric(file.mtime(methods)), .ard_source_md5(.ard_inner_form(obj, if (length(ids)) ids[[1L]]), dir))
  if (!identical(.ard_hash_cache$of, of)) {
    .ard_hash_cache$of <- of
    .ard_hash_cache$by <- list()
  }
  lists_of <- .ard_rows_by_report(codelists)
  vapply(ids, function(id) {
    own <- list(list(inner_of(id), rounding, adam_meta), lists_of(id))
    key <- paste(tag, id)
    k <- .ard_hash_cache$by[[key]]
    if (!is.null(k) && identical(k$own, own)) return(k$hash)
    h <- tflspec::tfl_ard_spec_hash(inner_form(id), id, dir = dir, codelists = own[[2L]])
    .ard_hash_cache$by[[key]] <- list(own = own, hash = h)
    h
  }, "")
}

# The study's own ARD function files (study key `source`) in the study folder
# `dir`: the md5 of each, named by its path.  Every report's fingerprint
# holds their content
.ard_source_md5 <- function(ard, dir) {
  st <- ard$study
  src <- if (is.data.frame(st) && all(c("key", "value") %in% names(st))) st$value[st$key %in% "source"]
  src <- trimws(unlist(strsplit(as.character(src[!is.na(src)]), "|", fixed = TRUE)))
  src <- file.path(dir, gsub("\\", "/", src[nzchar(src)], fixed = TRUE))
  stats::setNames(unname(tools::md5sum(src)), src)
}

# the ARD programs, written with the study: one per output, the autoexec
# (their setup is study_setup.R's ARD section); a program of an output no
# longer defined goes, and an ard_setup.R of before (one edited by hand
# copied to programs/.edited/ first)
# (`ids`: the reports that have one, .ard_report_ids())
# (`look`: a function(code, f) given each program in place of the write; no
# file is written or taken away then, R/run_programs.R)
# The part of a report's ARD program's key that is the study's fingerprint of
# its own function files (a program names it): from the first report's form
.ard_src_md5 <- function(obj, ids, root) {
  if (!length(ids)) return(NULL)
  tryCatch(.ard_source_md5(.ard_inner_form(obj, ids[[1L]]), root), error = function(e) NULL)
}

# Whether a report's ARD program on disk is the one recorded for what it is
# made from (its key: the report's file as text, the study's, its files by md5,
# the code lists, the libraries' versions): it held when it was recorded, and
# it is not made again
.ard_program_recorded <- function(obj, id, root, lists_of, src) {
  if (is.null(src)) return(FALSE)
  own <- list(.ard_own_key(obj, id), root, lists_of(id), src)
  h <- .code_hash_get(paste0("ard:", id), .code_hash_key("ard", id, own))
  !is.null(h) && identical(.program_file_hash(file.path(root, study_layout()[["programs_ard"]], .ard_prog_name(id))), h)
}

.save_ard_programs <- function(obj, root, codelists = NULL, ids, look = NULL, src = NULL, keep_ids = character()) {
  lay <- study_layout()
  dir <- file.path(root, lay[["programs_ard"]])
  out <- data.frame(file = character(), status = character(),
                    stringsAsFactors = FALSE)
  put <- function(code, name) {
    f <- file.path(dir, name)
    if (!is.null(look)) return(look(code, f))
    out[nrow(out) + 1L, ] <<- list(f, .put_program(code, f, root))
  }
  no_ard <- list()
  # (an output's ARD program kept while its own part of the ARD definition,
  # the code lists and the day are the same: a save after an edit of a table
  # writes the same programs, #417.  Its own part: one report's analysis
  # edited made every report's program again, 6 s of a save, #1203 G3)
  key <- list(root, Sys.Date(), .code_context$opts)
  if (!identical(.ard_prog_cache$key, key)) {
    .ard_prog_cache$key <- key
    .ard_prog_cache$code <- list()
    .ard_prog_cache$own <- list()
  }
  lists_of <- .ard_rows_by_report(codelists)
  # (a program names its report's fingerprint, which holds the content of
  # the study's own function files: one edited, the programs are made again)
  if (is.null(src)) src <- .ard_src_md5(obj, ids, root)
  for (id in ids) {
    # (made from what it is kept by: nothing else can change it)
    own <- list(.ard_own_key(obj, id), root, lists_of(id), src)
    if (!identical(.ard_prog_cache$own[[id]], own)) {
      .ard_prog_cache$own[[id]] <- own
      .ard_prog_cache$code[[id]] <- NULL
    }
    if (is.null(.ard_prog_cache$code[[id]])) {
      # (not made in this session: a file whose checksum is the one
      # recorded for the same inputs in an earlier session is current, and
      # its program is not made again -- R/program_hashes.R, #749)
      rec <- .code_hash_key("ard", id, own)
      prog <- paste0("ard:", id)
      h <- .code_hash_get(prog, rec)
      f <- file.path(dir, .ard_prog_name(id))
      if (!is.null(h) && identical(.program_file_hash(f), h)) {
        out[nrow(out) + 1L, ] <- list(f, "unchanged")
        next
      }
      .ard_prog_cache$code[[id]] <- .ard_program_or_stop(obj, id, root, own[[3L]])
      .code_hash_put(prog, rec, .body_hash(.ard_prog_cache$code[[id]]))
    }
    put(.ard_prog_cache$code[[id]], .ard_prog_name(id))
    if (!is.null(attr(.ard_prog_cache$code[[id]], "no_ard"))) {
      no_ard[[length(no_ard) + 1L]] <- attr(.ard_prog_cache$code[[id]], "no_ard")
    }
  }
  # (the reports whose analyses make no `ard`: the save says them)
  if (length(no_ard)) attr(out, "no_ard") <- paste(unlist(no_ard), collapse = "\n")
  put(ard_autoexec_code(obj), .ard_autoexec_file)
  if (!is.null(look)) return(out)
  keep <- c(.ard_autoexec_file, vapply(c(ids, keep_ids), .ard_prog_name, ""))
  for (f in setdiff(list.files(dir, "\\.[Rr]$"), keep)) {
    p <- file.path(dir, f)
    have <- readLines(p, warn = FALSE, encoding = "UTF-8")
    chk <- sub("^#  Checksum   : *", "",
               grep("^#  Checksum   :", have, value = TRUE))
    # a program tflplanner wrote (with a checksum); a file of one's own,
    # never written by it, is not its to remove
    if (!length(chk)) next
    if (!.body_intact(have, chk)) .back_up_edited(p, root)
    file.remove(p)
    out[nrow(out) + 1L, ] <- list(p, "removed")
  }
  out
}

#' Preview one output's ARD
#'
#' Runs the output's saved ARD program (`programs/ard/<output_id>.R`) on its
#' own, from the study folder: it replaces the output's rows of the study's
#' working ARD, so its table can be made, and keeps no log.  A program that
#' fails leaves the ARD alone and records its error ([ard_status()]).  The
#' official run is [run_batch()].  A program that is not made from the SPEC
#' as it is on file is written again first, as [run_study()] does.
#'
#' @param study An `rtfstudy` (saved: the program runs from disk).
#' @param output_id The output.
#' @param timeout Seconds to allow.
#' @return A list: `ok`, `rows`, `error`, `output` (what the program
#'   printed).
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (about 10 seconds: it saves the sample study and runs one ARD program)
#' s <- save_study(create_sample_study(run = FALSE))
#' r <- update_study_ard(s, "14.1.1")
#' r$ok
#' r$rows  # its rows in the study's working ARD
#' }
#' options(old)
#' @export
update_study_ard <- function(study, output_id, timeout = 600) {
  if (is.null(study$ard_problem)) {
    study$ard_problem <- .programs_in_step(study, output_id, tfl = FALSE)$problem
  }
  .update_study_ard(study, output_id, timeout)
}

# (its program in step with the SPEC already: R/run_programs.R)
.update_study_ard <- function(study, output_id, timeout = 600) {
  prog <- file.path(study_layout()[["programs_ard"]], .ard_prog_name(output_id))
  if (!file.exists(file.path(study$path, prog))) {
    stop("No ", prog, " yet: save the study first.", call. = FALSE)
  }
  # (a definition that does not hold: no ARD program was written for it --
  # save_study()'s ard_problem -- and the one there is of the one before:
  # not run, an error)
  if (!is.null(study$ard_problem)) {
    out <- strsplit(study$ard_problem, "\r?\n")[[1L]]
    px <- list(status = 1L)
  } else {
    # (what it is made from, before it runs: R/ard_fresh.R)
    print <- tryCatch(.ard_print(study, output_id), error = function(e) NULL)
    px <- .run_rscript(NULL, study$path, timeout, file = prog)
    out <- strsplit(px$stdout, "\r?\n")[[1L]]
    .keep_work_ard(study, output_id, if (identical(px$status, 0L)) print)
  }
  ok <- identical(px$status, 0L)
  if (!ok) {
    # (the program's error in any language the app speaks, #1299)
    err <- if (is.null(study$ard_problem)) .first_error(out) else NA_character_
    note <- if (!is.na(err)) err else if (!is.null(study$ard_problem)) out[1L] else "failed"
    # (its ARD file is left as it is; its record says the error)
    .write_ard_record(study, data.frame(
      output_id = output_id, definition = "",
      built = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), rows = "", error = note,
      stringsAsFactors = FALSE))
  }
  st <- ard_status(study)
  st <- st[st$output_id == output_id, , drop = FALSE]
  list(ok = ok, rows = if (nrow(st)) st$rows[1L] else NA_integer_,
       error = if (!ok) paste(utils::tail(out, 15L), collapse = "\n"),
       output = out)
}
