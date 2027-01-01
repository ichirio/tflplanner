# Before a run: its programs are those of the SPEC as it is on file.
#
# open_study() takes in definition files changed outside tflplanner, but only
# a save writes programs: a run without one ran the programs of the SPEC
# before, and said nothing.

# The programs of a run that are not what the SPEC on file gives: a list of
# list(file, code, state, def, id: its report's, NULL for a shared one).
# Looked at are, of the reports `ids`, the ARD program and, with `tfl`, the
# report's own; with `batch`, what an official run runs them by; with `shared`,
# the study's setup and helpers.  `study`: as on file.
# state: "missing", "generated" (made from an earlier definition), or for one
# edited by hand "kept" (the SPEC has not changed for it since it was
# written), "changed", or "unknown" (that cannot be told); "unwritten": the
# SPEC gives no program (its code stops; `why`).
# Attribute `problem`: why the ARD definition makes no program, or NULL.
.programs_behind <- function(study, ids, tfl = TRUE, batch = FALSE, shared = TRUE) {
  p <- .study_field_tokens_out(study$planner)
  root <- study$path
  lay <- study_layout()
  ids <- intersect(ids, p$outputs$output_id)
  behind <- list()
  ard_of <- stats::setNames(ids, vapply(ids, .ard_prog_name, ""))
  look <- function(code, f, state = .ard_program_state(code, f), def = NULL, id = NULL) {
    if (state %in% c("current", "todo")) return(invisible())
    if (is.null(id) && dirname(f) == file.path(root, lay[["programs_ard"]]) &&
        basename(f) %in% names(ard_of)) {
      id <- ard_of[[basename(f)]]
    }
    if (state == "edited") {
      state <- .edited_state(f, code, def, .program_def_md5_old(p, id),
                             if (is.null(def) && !is.null(id)) .ard_hash_accepted(study, id))
    }
    behind[[length(behind) + 1L]] <<- list(file = f, code = code, state = state, def = def, id = id)
  }
  .code_hash_pass({
    if (tfl) for (id in ids) {
      x <- .program_due(p, id, root)
      if (!x$due) next
      code <- tryCatch(.program_code_last(p, id), error = identity)
      if (inherits(code, "error")) {
        behind[[length(behind) + 1L]] <- list(file = x$file, state = "unwritten", id = id, why = conditionMessage(code))
      } else look(code, x$file, x$state, x$def, id)
    }
    ard <- .save_ard(p, root, ids = ids, look = look)
    if (batch) .save_batch_programs(p, root, look = look)
    if (shared) {
      si <- .study_setup_inputs(p, spec = attr(ard, "spec"))
      f <- file.path(root, .study_setup_path())
      # (one of an earlier form is the save's to split or keep)
      if (!file.exists(f) || !.is_old_setup(f)) {
        look(study_setup_code(study$meta, study = si$study, ard = si$ard, setup = si$setup), f)
      }
      look(study_helpers_code(), file.path(root, .study_helpers_path()))
    }
  })
  attr(behind, "problem") <- if (any(ids %in% .ard_report_ids(p))) attr(ard, "problem")
  behind
}

# A program edited by hand: has the SPEC changed for it since it was written?
# Its banner still says the checksum it was written with: that of the program
# the SPEC gives now -- it has not.  A program of another version is told by
# what it was made from: the definition recorded with that checksum (`def`,
# a report's; `def_old`: .program_def_current()'s), or the fingerprint an ARD program names (`prints`, those of its
# definition now).  Without these it cannot be told.
.edited_state <- function(f, code, def = NULL, def_old = NULL, prints = NULL) {
  have <- readLines(f, warn = FALSE, encoding = "UTF-8")
  chk <- .program_checksum(have)
  if (is.na(chk)) return("unknown")
  if (identical(chk, .body_hash(code))) return("kept")
  if (length(prints)) {
    at <- grep("^save_ard\\(.*definition = \"[0-9a-f]{32}\"", have, value = TRUE)
    if (length(at) != 1L) return("unknown")
    now <- sub(".*definition = \"([0-9a-f]{32})\".*", "\\1", at) %in% prints
    return(if (now) "kept" else "changed")
  }
  if (is.null(def)) return("unknown")
  if (.program_def_current(f, chk, def, def_old)) return("kept")
  x <- .program_defs(dirname(f))
  if (chk %in% x$checksum[x$program == basename(f)]) "changed" else "unknown"
}

# The study as it is on file, or NULL (none kept: nothing to compare with).
# Its definition files changed since: stopped, as a save does.
.study_on_file <- function(study, home = tflplanner_home()) {
  st <- .read_state(study$meta$study_id, home)
  if (is.null(st) || is.null(st$files) ||
      !identical(normalizePath(st$path, "/", FALSE), normalizePath(study$path, "/", FALSE))) {
    return(NULL)
  }
  diff <- .spec_diff(st$files, .spec_fingerprints(st$path, st$files))
  if (any(diff$status != "same")) stop(.spec_changed_condition(diff))
  # (its reports' own files too, as when it is opened)
  s <- .spec_attach(.study_from_state(st))
  s
}

# The programs of a run brought in step with the SPEC on file: those behind
# are written again and named, one edited by hand on which the SPEC does not
# bear is left and named; one of which that cannot be told stops its report
# (and those that read its ARD), the others run.  Only programs are written -- no SPEC file, no
# state -- and none when none is behind; when they cannot be, the run stops.
# A list: `said` (what was said, character()), `stopped` (the reports not to
# run), `problem` (why the ARD
# definition makes no program: the ones there are of the definition before,
# and the caller does not run them).
.programs_in_step <- function(study, ids, tfl = TRUE, batch = FALSE, home = tflplanner_home()) {
  .with_study_context(study$path, {
    s <- .study_on_file(study, home)
    if (!is.null(s)) .check_spec_read(study)
    behind <- if (!is.null(s)) .programs_behind(s, ids, tfl, batch)
    problem <- attr(behind, "problem")
    if (!length(behind) || !is.null(problem)) {
      return(list(said = character(), stopped = character(), problem = problem))
    }
    state <- vapply(behind, `[[`, "", "state")
    files <- vapply(behind, function(b) sub(paste0(s$path, "/"), "", b$file, fixed = TRUE), "")
    unknown <- state %in% c("unknown", "unwritten")
    not_run <- lapply(stats::setNames(nm = c("unknown", "unwritten")), function(k) files[state == k])
    # (with the reason: the Check lists those of the last save alone)
    not_run$unwritten <- sprintf("%s (%s)", not_run$unwritten, unlist(lapply(behind, `[[`, "why")))
    of <- lapply(behind, `[[`, "id")
    stopped <- unique(unlist(of[unknown]))
    if (length(stopped)) {
      reads <- .batch_report_reads(s$planner)
      stopped <- union(stopped, reads$report[reads$reads %in% stopped])
    }
    # (one every report runs by, or no report left: nothing runs)
    if (any(unknown & vapply(of, is.null, NA)) || (any(unknown) && all(ids %in% stopped))) {
      stop(.programs_unknown_condition(not_run))
    }
    write <- state != "kept" & !unknown &
      !vapply(of, function(id) !is.null(id) && id %in% stopped, NA)
    if (any(write)) {
      tryCatch(.write_programs(s, behind[write], home), error = function(e) {
        if (inherits(e, "tflplanner_save_unfinished")) stop(e)
        stop(structure(class = c("tflplanner_programs_unwritten", "error", "condition"), list(
          message = sprintf(.run_programs_unwritten[["r"]], paste(files[write], collapse = ", "),
                            conditionMessage(e)),
          call = NULL, files = files[write], why = conditionMessage(e))))
      })
    }
    written <- files[write & state != "changed"]
    # (what a run runs the programs by, no report's program: an update of
    # tflplanner writes these anew)
    own <- basename(written) %in% c(.batch_file, .autoexec_all_file, .ard_autoexec_file,
                                    .autoexec_report_file, basename(.study_helpers_path()))
    own <- if (length(own) && all(own)) written
    list(said = .say_programs(c(not_run, list(
      own = own, written = if (is.null(own)) written, changed = files[write & state == "changed"],
      kept = files[state == "kept"],
      stopped = setdiff(intersect(ids, stopped), unlist(of[unknown]))))),
      stopped = intersect(ids, stopped), problem = NULL)
  })
}

# What a run did with the programs not as the SPEC gives them (the English is
# the key of inst/i18n/strings/data_run.csv)
.run_programs_msg <- c(
  own = "The run's own files were written anew by this version of tflplanner.",
  written = "Written again from the SPEC before the run: %s.",
  changed = "Edited by hand, and the SPEC changed since: written again from the SPEC, the edited one kept in programs/.edited/: %s.",
  kept = "Edited by hand, run as it is: %s.",
  unknown = "Not run: %s was edited by hand, and it can't be told whether the SPEC changed since. Save the study with save_study(): the program is written anew, and the edited one is kept in programs/.edited/.",
  unwritten = "Not run, for they can't be written from the SPEC: %s.",
  stopped = "Not run: %s, which reads the ARD of a report that was not run.")
# (on the screen: the button's name)
.run_programs_unknown_ui <- "Not run: %s was edited by hand, and it can't be told whether the SPEC changed since. Press [Save]: the program is written anew, and the edited one is kept in programs/.edited/."
.run_programs_unwritten <- c(
  r = "Not run: these programs are not made from the SPEC as it is on file, and could not be written again: %s. %s Make them writable, then run again, or save the study with save_study().",
  ui = "Not run: these programs are not made from the SPEC as it is on file, and could not be written again: %s. %s Make them writable, then run again, or press [Save].")
.run_programs_text <- function(files, t = identity, ui = FALSE) {
  msg <- .run_programs_msg
  if (ui) msg[["unknown"]] <- .run_programs_unknown_ui
  k <- names(msg)[lengths(files[names(msg)]) > 0L]
  vapply(k, function(i) {
    if (i == "own") t(msg[[i]]) else sprintf(t(msg[[i]]), paste(files[[i]], collapse = ", "))
  }, "", USE.NAMES = FALSE)
}

# (the end of a run, and of its reports combined; NULL: none was left out)
.left_out_text <- function(ids, t = identity) {
  if (length(ids)) sprintf(t("%d report(s) left out of the run: %s."), length(ids), paste(ids, collapse = ", "))
}

# (one message, of class tflplanner_programs with the files: the app says it
# in its language)
.say_programs <- function(files) {
  said <- .run_programs_text(files)
  message(structure(class = c("tflplanner_programs", "message", "condition"),
                    c(list(message = paste0(paste(said, collapse = "\n"), "\n"), call = NULL), files)))
  said
}

# (nothing run: an error with the files, said on the screen in its words)
.programs_unknown_condition <- function(files) {
  structure(class = c("tflplanner_programs_unknown", "error", "condition"),
            c(list(message = paste(.run_programs_text(files), collapse = "\n"), call = NULL), files))
}

# Programs written (.programs_behind()'s list), under a save's journal: all
# of them or none, also when R ends part way (#1125)
.write_programs <- function(study, behind, home) {
  root <- study$path
  .check_unfinished_save(root)
  job <- .journal_new(study$meta$study_id, .save_snapshot(root), home)
  key <- .journal_key(root)
  .saving[[key]] <- TRUE
  on.exit(rm(list = key, envir = .saving), add = TRUE)
  .journal_arm(root, job)
  stamp <- .journal_stamp(root)
  done <- FALSE
  on.exit(if (!done) .save_abort(root, job), add = TRUE, after = FALSE)
  for (b in behind) {
    .journal_check(root, job, stamp)
    if (file.exists(b$file) && b$state %in% "changed") .back_up_edited(b$file, root)
    dir.create(dirname(b$file), recursive = TRUE, showWarnings = FALSE)
    chk <- .write_program(b$code, b$file)
    if (!is.null(b$def)) {
      .program_defs_put(dirname(b$file), stats::setNames(list(c(chk, b$def)), basename(b$file)))
    }
    .save_step("program")
  }
  .journal_check(root, job, stamp)
  done <- TRUE
  .journal_done(root, job)
  invisible()
}
