# The print method, save_study() and moving the programs of an old study.
# Split from R/study.R by section; no code changed.

#' @export
print.rtfstudy <- function(x, ...) {
  cat("<rtfstudy> ", x$meta$study_id, sep = "")
  if (!is.na(x$meta$title)) cat(" --", x$meta$title)
  cat("\n  ", x$path, "\n  ", sep = "")
  st <- x$spec$status
  if (!is.null(st) && st %in% c("adopted", "invalid")) {
    cat(if (st == "adopted") "definition files changed outside tflplanner: loaded" else
          "definition files changed outside tflplanner: they do not read (reload_from_spec() / write_spec())",
        "\n  ", sep = "")
  }
  print(x$planner)
  invisible(x)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

#' Save a study
#'
#' Writes the study folder, then saves the study's state in tflplanner's
#' home (the copy [open_study()] reads; the one before goes to its
#' history).  In the folder: the YAML spec in `spec/` and `study.yml`, the
#' report programs, `autoexec_report.R`, `programs/study_setup.R` (made
#' when missing; otherwise its tflplanner part only, see
#' [study_setup_code()]), and `study.yml`.  The programs
#' are the definition's: each is written from it whenever it changes.  One
#' edited by hand since (its banner's checksum no longer matches) is
#' written again too, its edited copy first put in `programs/.edited/`
#' (named after its place and the time) -- what it changed belongs in the
#' definition (the data code, a user-code report, a custom analysis,
#' where / derive).
#'
#' While it saves, the folder holds a journal (`.tflplanner-saving.rds`:
#' the files as they were), removed once the state is saved too.  When R
#' ends before that, the next open (or save) of the study on the same
#' computer puts the files back as they were, keeps the replaced ones in
#' `.unfinished-save/` and says that the save's changes are lost.  While
#' another process is saving the study, opening and saving stop (class
#' `tflplanner_save_unfinished`).  A journal of another computer stops them
#' for an hour, then counts as ended; a save whose
#' journal is taken away meanwhile stops, writing nothing more (class
#' `tflplanner_save_overtaken`).
#'
#' @param study An `rtfstudy`.
#' @param home tflplanner's home.
#' @param base The study as it was opened (or last saved) by whoever saves
#'   now.  Given it, the save merges: a part (a study field, a key of a
#'   study-wide file, a report) this person did not change keeps what is
#'   saved now -- someone else may have changed it --, a report both changed
#'   in different places has both changes, and one both changed in the same
#'   place is a conflict that stops the save (class `tflplanner_conflict`).
#'
#' The definition files are the study's source (#274): a save never writes
#' over one changed outside tflplanner since it last wrote or read them.
#' Such a save stops (class `tflplanner_spec_changed`, its `files` the
#' files changed): open the study again, or [reload_from_spec()], to take
#' the files in; or write them back from the last save ([write_spec()]).
#' A study whose files do not read (open as it was last saved) is not
#' saved either (class `tflplanner_spec_invalid`): put them right, then
#' [reload_from_spec()].
#'
#' @param spec `"check"` (the default) stops when a definition file was
#'   changed outside tflplanner; `"overwrite"` writes over it, after copying
#'   it to `spec/.rejected/` (what [write_spec()] does).
#' @param fill_widths `TRUE` (the app's save): a report new or changed in
#'   this save that says no column widths gets the default ones
#'   ([tflspec::tfl_fill_widths()]), and a table whose columns changed has
#'   its old widths replaced.
#' @return The study, invisibly, with `files`: what was written (status
#'   `written`, `rewritten` for a program edited by hand, `unchanged`, ...).
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it writes the study's spec files)
#' s <- create_sample_study(run = FALSE)
#' s <- save_study(s)  # writes the definition files and the programs
#' head(s$files)
#' }
#' options(old)
#' @export
save_study <- function(study, home = tflplanner_home(), base = NULL,
                       spec = c("check", "overwrite"), fill_widths = FALSE) {
  study$planner <- .rows_by_hand(study$planner, .read_state(study$meta$study_id, home))
  .save_study(study, home, base, match.arg(spec), fill_widths)
}

# A script's planner before its save.  A save writes the study's object
# (`p$spec`); the rows (p$sheets, p$ard, p$outputs ...) are only a view of it.
# Rows a script changed by hand are therefore no edit: they are named in a
# warning and made again from the object, so that neither the programs nor the
# state the save writes say what the definition files do not.  (The app's own
# save does not ask: its rows are only ever made from the object.)  `st`: the
# study's state, what the rows were at the last save.
.rows_by_hand <- function(p, st) {
  if (is.null(p$spec)) stop("The planner has no study definition: make it with new_planner() or open_study().", call. = FALSE)
  # (a study whose files do not read: refused by the save itself)
  what <- if (!isTRUE(p$spec$unread)) .hand_rows(p, st)
  if (!length(what)) return(p)
  warning("Rows of the planner were changed by hand (", paste(what, collapse = ", "), "): a save writes the ",
          "study's definition, not its rows, so these changes are not saved. Use the package's functions ",
          "(set_ard_rows(), set_card_arg(), set_page_line() ...), which change the definition.", call. = FALSE)
  b <- .planner_body(.planner_of_spec(p$spec, p$spec$meta))
  for (k in names(b)) p[[k]] <- b[[k]]
  p
}

# The reports, and the study's own parts and sheets, whose rows differ in two planners
.rows_that_differ <- function(p, q) {
  a <- .planner_body(p)
  b <- .planner_body(q)
  # (a sheet's rows of no report: the study's tokens, datasets, sets)
  no_report <- function(x, s) {
    d <- .sheet_rows_of(x[[s]], reports = FALSE)
    rownames(d) <- NULL
    d
  }
  unique(c(.body_changed_reports(a, b, own = TRUE),
           Filter(function(k) !identical(a[[k]], b[[k]]), c("study", "setup")),
           unlist(lapply(c("sheets", "ard", "lf"), function(g) {
             Filter(function(s) {
               # (a column that a report's rows need is no difference)
               d <- .sheet_optional_even(list(no_report(a[[g]], s), no_report(b[[g]], s)), s)
               !identical(d[[1L]], d[[2L]])
             }, names(a[[g]]))
           }))))
}
# A sheet's rows that are of a report, or those that are of none (no id, or a
# page pattern's); a sheet with no `output_id` as it is
.sheet_rows_of <- function(d, reports) {
  if (!"output_id" %in% names(d)) return(d)
  of <- !is.na(d$output_id) & nzchar(d$output_id) & !.is_pattern_id(d$output_id)
  d[of == reports, , drop = FALSE]
}

# What of the rows is not what the object says: reports, the study's own parts, the
# reports' order.  Seen without making all the rows again (5 s for 37 reports): the
# study's own, and those of a report whose rows or file differ from the last save's,
# are made again and compared; the others are as they were saved
.hand_rows <- function(p, st) {
  text <- p$spec$text
  q <- if (length(st$text)) {
    # (both as a state gives them back)
    now <- .planner_from_state(.from_json(.json(list(planner = .planner_state(p)))))
    same <- vapply(p$spec$where, function(f) identical(as.character(text[[f]]), as.character(unlist(st$text[[f]]))), NA)
    ids <- union(.body_changed_reports(now, .planner_from_state(st), own = TRUE), names(p$spec$where)[!same])
    study <- p
    # safe: rows to compare with, never written back
    for (g in c("sheets", "ard", "lf")) study[[g]] <- lapply(p[[g]], .sheet_rows_of, reports = TRUE)
    Reduce(.spec_view_output, ids, .study_spec_keys(.spec_view_study_page(.spec_view_study(study))))
  } else {
    .planner_of_spec(p$spec, p$spec$meta)
  }
  toc <- .toc_ids(p$spec$study$toc$outputs)
  # safe: the order is compared, never written back
  now <- p$outputs$output_id
  c(.rows_that_differ(p, q), if (!identical(intersect(now, toc), intersect(toc, now))) "the order of the reports")
}

# `first`: what the caller itself writes in the study's spec/ (an import's
# series), done as the save's first write, so that it is put back with it;
# `stops`: "ask" stops a save that would make programs newly stop
# (R/save_stops.R); `hold`: a report whose program cannot be written stays as
# it was saved, the rest is saved (.hold_back(); the result's `held`).
# One pass (.code_hash_pass()) from the first look at a program to the last
.save_study <- function(...) .code_hash_pass(.save_study_run(...))
.save_study_run <- function(study, home, base = NULL, spec = "check", fill_widths = FALSE,
                            first = NULL, stops = "save", hold = FALSE) {
  # (a save of this folder that did not finish is put back first; one going
  # on stops this one)
  .check_unfinished_save(study$path)
  # the state now on disk (another session may have saved since) and its
  # record of the definition files: one changed outside stops the save before
  # any is read
  root <- study$path
  rec <- .read_state(study$meta$study_id, home)$files
  diff <- if (!is.null(rec)) .spec_diff(rec, .spec_fingerprints(root, rec))
  outside <- any(diff$status != "same")
  if (outside && spec == "check") stop(.spec_changed_condition(diff))
  # (the copy of its series is not written by a save: nothing of it to put away)
  diff <- diff[!.is_series_file(diff$file), , drop = FALSE]
  .check_spec_read(study)
  if (!is.null(base)) study <- .merge_saved(study, base, home)
  # (a study made before: its copies of the study's fields as tokens go)
  p <- .study_field_tokens_out(.study_spec_keys(study$planner))
  study$planner <- p
  study$held <- study$unwritten <- NULL
  meta <- study$meta[.study_fields()]
  old_meta <- tryCatch(.read_meta(root), error = function(e) list())
  meta$created <- old_meta$created %||% format(Sys.Date())
  p <- .spec_put_study(p, meta)
  # (a study.yml that is written anyway says the study's two places too)
  if (!identical(p$spec$text[[.study_file()]], .study_yml_lines(file.path(root, .study_file())))) {
    p$spec <- .study_places(p$spec)
  }
  study$planner <- p
  # its programs as its setup has it (its folders' variables, its packages)
  .use_study(root)
  # (an import's was read with the copy it brings, `first`)
  if (is.null(first)) study$planner <- p <- .view_of_copy(p, meta, root)
  # (what it found of each program, for what is written below)
  looked <- NULL
  if (hold) {
    study <- .hold_back(study)
    looked <- study$looked
    study$looked <- NULL
    p <- study$planner
  }
  lay <- study_layout()
  progs <- vapply(p$outputs$output_id, function(id)
    report_info(p, id)$program, "")
  # (before anything is written: a program name that is a generated file's,
  # or one another report's, stops the save)
  bad <- .program_name_problems(p)
  if (length(bad)) {
    stop(paste(vapply(bad, .program_name_message, ""), collapse = "
"),
         call. = FALSE)
  }
  # A save that stops part way (a report whose program cannot be written
  # ...) writes nothing: the files it wrote before it stopped are put back
  # as they were, and the record of what is on disk is not touched -- the
  # next save does not take its own half-written files for changes made
  # outside the app (#751).  And when R ends during the save, the next open
  # puts them back from the journal (#1125): armed before the first write or
  # unlink in the folder, removed after the state is written.  The state is
  # the commit: until then an error rolls the folder back.  Another computer
  # may count a save an hour old as ended and put the files back: before
  # each group of writes the journal is still this save's, or it stops.
  snap <- .save_snapshot(root)
  job <- .journal_new(study$meta$study_id, snap, home)
  key <- .journal_key(root)
  .saving[[key]] <- TRUE
  on.exit(rm(list = key, envir = .saving), add = TRUE)
  .journal_arm(root, job)
  stamp <- .journal_stamp(root)
  still_mine <- function() .journal_check(root, job, stamp)
  done <- FALSE
  # (first: the save is still "going on" while it is put back)
  on.exit(if (!done) .save_abort(root, job), add = TRUE, after = FALSE)
  .save_step("armed")
  if (!is.null(first)) first()
  if (outside) {
    .back_up_rejected(root, diff$file[diff$status %in% c("changed", "added")])
    # a file added outside tflplanner is not the last save's: it goes
    # (its copy is in spec/.rejected/)
    unlink(file.path(root, diff$file[diff$status == "added"]))
    rec <- rec[names(rec) %in% diff$file[diff$status == "same"]]
  }
  # a file is what the last save wrote when its fingerprint is the one
  # recorded
  as_recorded <- function(rel) {
    f <- file.path(root, rel)
    !is.null(rec[[rel]]) && file.exists(f) &&
      .md5_matches(f, as.character(rec[[rel]]$md5))
  }
  still_mine()
  # the YAML spec: each file written only when its text changed
  # (the reports' files as they were: those the save writes of tables that
  # have widths, read just before it writes them)
  before <- NULL
  files <- .save_yaml_spec(p, meta, root, own = as_recorded,
                           before_write = if (isTRUE(fill_widths)) function(q) {
                             before <<- .widths_before(root, .widths_files(q, .spec_to_write(q, root)))
                           })
  # (the planner and its spec in step: what was saved)
  p <- attr(files, "planner")
  attr(files, "planner") <- NULL
  # (the study's copy of its series written here: what the check of the programs
  # read of it is read again)
  wrote <- substring(files$file[files$status != "unchanged"], nchar(root) + 2L)
  if (!is.null(first) || outside || any(.is_series_file(wrote))) {
    .code_hash_forget()
    looked <- NULL
  }
  # the reports saved here say their column widths (R/save_widths.R)
  # (the planner as saved before them: what the app compares its own with)
  if (isTRUE(fill_widths)) {
    still_mine()
    study$planner_saved <- p
    p <- .save_fill_widths(p, root, files, before)
  }
  study$planner <- p
  still_mine()
  for (d in lay) dir.create(file.path(root, d), recursive = TRUE,
                            showWarnings = FALSE)
  defs <- list()
  rec <- function(f, chk, def) defs[[dirname(f)]][[basename(f)]] <<- c(chk, def)
  # (anything a program is written from another than when it was looked at --
  # widths filled in: every one is looked at again)
  if (!.same_for_programs(looked$p, p)) looked <- NULL
  for (id in setdiff(names(progs), names(study$unwritten))) {
    x <- looked$due[[id]]
    # (its file written by someone since: looked at again)
    if (is.null(x) || !identical(x$md5, unname(tools::md5sum(x$file)))) x <- .program_due(p, id, root)
    f <- x$file
    if (!x$due) {
      # (recorded as current for this definition: the next state needs no
      # program made again)
      rec(f, .program_checksum(readLines(f, warn = FALSE, encoding = "UTF-8")), x$def)
      files[nrow(files) + 1L, ] <- list(f, "unchanged")
      next
    }
    still_mine()
    if (x$state == "edited") .back_up_edited(f, root)
    rec(f, .write_program(.program_code_last(p, id), f), x$def)
    .save_step("program")
    files[nrow(files) + 1L, ] <- list(f, if (x$state == "edited") "rewritten" else "written")
  }
  still_mine()
  # (a report no longer there: its program stays, the user's to take away)
  .save_unused(file.path(root, lay[["programs_tfl"]]),
               list.files(file.path(root, lay[["programs_tfl"]]), "[.][Rr]$"), unname(progs))
  for (d in names(defs)) .program_defs_put(d, defs[[d]])
  ard_files <- .save_ard(p, root)
  .save_step("ard")
  ard_problem <- attr(ard_files, "problem")
  if (!is.null(ard_problem)) {
    message("The ARD definition does not hold, so no ARD program was written ",
            "(the rest is saved):\n", ard_problem)
  }
  # (reports whose analyses make no `ard`: their programs stop, saying so)
  ard_no_ard <- attr(ard_files, "no_ard")
  if (!is.null(ard_no_ard)) message(ard_no_ard)
  files <- rbind(files, ard_files)
  still_mine()
  si <- .study_setup_inputs(p, spec = attr(ard_files, "spec"))
  setup_files <- .save_study_setup(study$meta, root, si$study, ard = si$ard, setup = si$setup)
  # (an old study_setup.R kept as it was: why, for the save's message)
  study$setup_note <- attr(setup_files, "note")
  .save_step("setup")
  files <- rbind(files, setup_files,
                 .save_study_helpers(root),
                 .save_batch_programs(p, root))
  # (before the commit: stopped here, the folder is put back as it was)
  if (identical(stops, "ask")) {
    s <- .newly_stopping(root, files, snap, progs)
    if (nrow(s)) stop(.save_stops_condition(s))
  }
  study$meta <- .read_meta(root)[.study_fields()]
  # (the programs' checksums by their inputs, for the next session's first
  # save: R/program_hashes.R)
  .code_hash_flush()
  .save_step("before commit")
  still_mine()
  study$refused <- as.character(c(names(study$unwritten), setdiff(names(study$held$why), names(study$unwritten))))
  .write_state(study, home, save = job$id)
  done <- TRUE
  .save_step("committed")
  if (.journal_mine(root, job, stamp)) .journal_done(root, job)
  .set_config("last_study", study$meta$study_id, home)
  study$files <- files
  # why no ARD program was written, or NULL (the app says it)
  study$ard_problem <- ard_problem
  # the reports with no `ard`, said one a line, or NULL (the app says it)
  study$ard_no_ard <- ard_no_ard
  invisible(study)
}

# A report's program in a save: list(file, def, state, due = whether it is written
# again, md5 = the file as it was looked at): its definition's md5 and state worked
# out once
.program_due <- function(p, id, root) {
  f <- file.path(root, study_layout()[["programs_tfl"]], report_info(p, id)$program)
  md5 <- unname(tools::md5sum(f))
  def <- .program_def_md5(p, id)
  state <- .program_state(p, id, f, def)
  list(file = f, def = def, state = state, due = !state %in% c("current", "todo"), md5 = md5)
}

# Are the programs of two planners the same, for all .program_due() asks of
# them: all of the view, and of the spec all but the save's records (its texts,
# its stamps, where the study is)
.same_for_programs <- function(a, b) {
  if (is.null(a) || is.null(b)) return(FALSE)
  view <- function(p) {
    sp <- p$spec
    if (!is.null(sp)) {
      sp <- sp[c("where", "outputs", "study")]
      sp$study$dir <- NULL
      sp$study$study[c("created", "updated", "tflplanner")] <- NULL
    }
    p <- unclass(p)
    attributes(p) <- list(names = names(p))
    p["spec"] <- list(sp)
    p
  }
  identical(view(a), view(b))
}

# The errors of the programs a save of `p` would write and cannot, by the reports'
# ids.  Looked at is every report whose program is due: one edited, and all those
# a shared thing changed for (a set, a dataset, a code list, a setting, a template).
# (attribute `due`: what .program_due() said of each)
.programs_refused <- function(p, root, ids = all) {
  # safe: only which reports there are is read
  all <- p$outputs$output_id
  due <- list()
  why <- lapply(stats::setNames(nm = intersect(ids, all)), function(id) tryCatch({
    x <- .program_due(p, id, root)
    if (x$due) .program_code_last(p, id)
    due[[id]] <<- x
    NULL
  }, error = identity))
  structure(Filter(Negate(is.null), why), due = due)
}

# The study with each changed report whose program cannot be written as its file has it (one
# that is new: without it), so that the others are saved.
# `held`: list(why = the errors, by the reports' ids; units, ids, renamed = what
# was held, for .put_units()).  When the error is not of a changed report alone,
# or nothing else changed, the save stops with it.
# `unwritten`: the errors of the reports whose program cannot be written as their
# files are either: no doing of this save, so their programs stay as they are
.hold_back <- function(study) {
  root <- study$path
  p <- study$planner
  why <- .programs_refused(p, root)
  if (!length(why)) {
    study$looked <- list(p = p, due = attr(why, "due"))
    return(study)
  }
  # (files that do not read: nothing to keep the report as -- the save stops with its error)
  on_file <- tryCatch(.spec_load(root), error = function(e) stop(why[[1L]]))
  file_meta <- .read_meta(root)
  there <- tryCatch(.study_units(list(meta = file_meta), on_file), error = function(e) stop(why[[1L]]))
  now <- .study_units(study)
  renamed <- .renames(p)
  changed <- .changed_units(there, now)
  whole <- .unit_wholes(c(paste0("report:", names(why)), changed), renamed)
  k <- changed[whole[-seq_along(why)] %in% whole[seq_along(why)]]
  # (the error says whose it is)
  refuse <- function(i) stop(`[[<-`(why[[i]], "refused_report", names(why)[i]))
  if (length(k) && setequal(k, changed) && !length(unlist(.other_edits(p)))) refuse(1L)
  study$unwritten <- why[names(why) %in% names(.programs_refused(.planner_of_spec(on_file, file_meta[.study_fields()]), root, names(why)))]
  # (a report with no change of its own, written as the files are: refused for a
  # shared thing changed here)
  shared <- !whole[seq_along(why)] %in% whole[-seq_along(why)] & !names(why) %in% names(study$unwritten)
  if (any(shared)) refuse(which(shared)[1L])
  if (!length(k)) return(study)
  study <- .put_units(study, stats::setNames(there[k], k), attr(there, "ids"), renamed = renamed)
  study$held <- list(why = why, units = stats::setNames(now[k], k), ids = attr(now, "ids"), renamed = renamed)
  study
}

# The files a save may write: study.yml, and what is under spec/ and
# programs/ (paths relative to the study).  Another file at the study's top
# is the user's own: not kept, not put back.  Nor the folders a save only
# adds copies to: nothing in them is ever taken away by putting a save back.
.save_files_now <- function(root) {
  top <- .study_file()[file.exists(file.path(root, .study_file()))]
  sub <- unlist(lapply(c("spec", "programs"), function(d) {
    if (!dir.exists(file.path(root, d))) return(character())
    file.path(d, list.files(file.path(root, d), recursive = TRUE, all.files = TRUE))
  }))
  sub <- sub[!grepl("^(spec/[.]rejected|spec/[.]backup|programs/[.]edited)/", sub)]
  c(top, sub)
}
# them as they are now (their bytes)
.save_snapshot <- function(root) {
  rel <- .save_files_now(root)
  stats::setNames(lapply(rel, function(r) {
    f <- file.path(root, r)
    readBin(f, "raw", file.size(f))
  }), rel)
}
# them put back as the snapshot had them: a file the save made goes.  The
# files that could not be (all the others are)
.save_rollback <- function(root, snap) {
  extra <- setdiff(.save_files_now(root), names(snap))
  unlink(file.path(root, extra))
  failed <- extra[file.exists(file.path(root, extra))]
  for (r in names(snap)) {
    f <- file.path(root, r)
    if (.same_bytes(f, snap[[r]])) next
    if (!.put_bytes(snap[[r]], f)) failed <- c(failed, r)
  }
  invisible(failed)
}

# ---- program names no report or ARD program may have ----------------------

# The sentences, by kind (the English is the key of inst/i18n/strings/)
.program_name_templates <- c(
  reserved = "Report %s: the program %s is the name of a file tflplanner writes itself. Give the report another program name (step 4 page, File names).",
  duplicate = "Reports %s and %s share the program %s (names that differ only in case are one file). Give each its own program name (step 4 page, File names).",
  ard_reserved = "The ARD program of the output ID %s would be %s, the name of a file tflplanner writes itself. Use another output ID.",
  ard_duplicate = "The output IDs %s and %s make the same ARD program %s (names that differ only in case are one file). Use output IDs whose ARD programs differ.")

# What stops a save, from the report list alone: a list of problems, each
# list(id, kind, args, sheet, field).  tflspec checks the names
# (tfl_study_program_files(): in lower case, as Windows and macOS keep one
# file for T1.R and t1.R; a report's program against programs/tfl/'s, an ARD
# program against programs/ard/'s, both against every name tflplanner
# writes, in any folder of programs/); the cell each kind points at is
# tflplanner's.
.program_name_where <- list(
  reserved = c("report", "program"), duplicate = c("report", "program"),
  ard_reserved = c("_tflplanner", "output_id"),
  ard_duplicate = c("_tflplanner", "output_id"))

.program_name_problems <- function(p) {
  ids <- p$outputs$output_id
  ids <- ids[!is.na(ids) & nzchar(ids)]
  prog <- vapply(ids, function(id)
    tryCatch(report_info(p, id)$program, error = function(e) NA_character_), "")
  names(prog) <- ids
  files <- tflspec::tfl_study_program_files(prog, reserved = .generated_program_files(),
                                            layout = study_layout())
  lapply(attr(files, "problems"), function(x) {
    w <- .program_name_where[[x$kind]]
    list(id = x$id, kind = x$kind, args = x$args, sheet = w[1L], field = w[2L])
  })
}

.program_name_message <- function(x) {
  do.call(sprintf, c(list(.program_name_templates[[x$kind]]), as.list(x$args)))
}
