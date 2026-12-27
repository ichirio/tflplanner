# ============================================================================
#  The agent's instruction files and the package versions that made them
# ----------------------------------------------------------------------------
#  The instruction files in a study's ai/ (ai/AGENTS.md, ai/instructions-*.md,
#  the know-how copies, run.R, ...) are the package's (6-2-7-1).  Each time
#  they are made again -- tfl_ai_refresh_agents(), tfl_ai_prepare(), the AI
#  tab's "Update" -- all of them come from the installed version, the old
#  ones kept in ai/.backup/<stamp>/ (6-2-7-2).  The versions that made them
#  are kept in ai/agent_inputs.yml (and prepare.yml's head); when the
#  installed ones differ, the AI tab says so (6-2-7-3), and run.R and the
#  API's send make them again before they run (6-2-7-4).
#
#    .ai_kit_versions()       recorded and installed versions, differ or not
#    .ai_kit_note()           the difference as a message (NULL: none)
#    .ai_kit_remake()         made again before a run or a send, one line
#    .ai_kit_snapshot()       the package-made files as they are now
#    .ai_kit_backup()         the changed ones' old text to ai/.backup/<stamp>/
#    .ai_kit_edited()         of the files as they were, those edited by hand
#    .ai_instructions_remake() ai/instructions-*.md from the study's settings
# ============================================================================

# The installed versions, named
.ai_kit_installed <- function() {
  v <- function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_)
  c(tflplanner = v("tflplanner"), tflspec = v("tflspec"))
}

# Whether the study has the agent's files at all (prepared by some version)
.ai_kit_prepared <- function(dir) {
  file.exists(file.path(dir, "ai", "AGENTS.md")) || file.exists(file.path(dir, "run.R")) ||
    length(list.files(file.path(dir, "ai"), "^instructions-.*[.]md$")) > 0L
}

# The versions recorded with the instruction files: ai/agent_inputs.yml's,
# else prepare.yml's head (an older study: its tflspec only)
.ai_kit_recorded <- function(dir) {
  one <- function(x) if (length(x) && !is.na(x[[1L]]) && nzchar(x[[1L]])) as.character(x[[1L]]) else NA_character_
  rd <- function(f) if (file.exists(f)) tryCatch(tflspec::.yaml_read(f), error = function(e) NULL)
  a <- rd(file.path(dir, "ai", "agent_inputs.yml"))
  if (!is.null(a$tflplanner) || !is.null(a$tflspec)) {
    return(c(tflplanner = one(a$tflplanner), tflspec = one(a$tflspec)))
  }
  p <- rd(.ai_prepare_file(dir))
  c(tflplanner = one(p$tflplanner), tflspec = one(p$tflspec))
}

# Recorded and installed versions: list(recorded, installed, differ); NULL
# for a study with no agent's files.  No tflplanner version recorded counts
# as different (6-2-7-3).
.ai_kit_versions <- function(dir) {
  if (is.null(dir) || !.ai_kit_prepared(dir)) return(NULL)
  rec <- .ai_kit_recorded(dir)
  now <- .ai_kit_installed()
  list(recorded = rec, installed = now,
       differ = is.na(rec[["tflplanner"]]) || !identical(rec[["tflplanner"]], now[["tflplanner"]]) ||
         !identical(rec[["tflspec"]], now[["tflspec"]]))
}

# The difference in words, for the AI tab's strip and for run.R and the API
# run (the same text): the versions, how to make the files again -- the
# "Update" button, or with `dir` the call -- and what stays.  `t`
# translates (the app's tr()).
.ai_kit_text <- function(v, t = tr, dir = NULL) {
  rec <- v$recorded
  now <- v$installed
  what <- if (is.na(rec[["tflplanner"]])) {
    sprintf(t("The AI instruction files were made by a different package version (made by: unknown / installed: tflplanner %s, tflspec %s)."),
            now[["tflplanner"]], now[["tflspec"]])
  } else {
    sprintf(t("The AI instruction files were made by a different package version (made by: tflplanner %s, tflspec %s / installed: tflplanner %s, tflspec %s)."),
            rec[["tflplanner"]], ifelse(is.na(rec[["tflspec"]]), "?", rec[["tflspec"]]),
            now[["tflplanner"]], now[["tflspec"]])
  }
  how <- if (is.null(dir)) t('"Update" makes them again.') else
    sprintf(t("%s makes them again."), sprintf("tfl_ai_refresh_agents(\"%s\")",
                                              normalizePath(dir, winslash = "/", mustWork = FALSE)))
  # (Japanese sentences run on with no space)
  sep <- if (grepl("\u3002$", what)) "" else " "
  paste(c(what, how, t("Requests, decisions and draft specs do not change. The old files stay in ai/.backup/.")),
        collapse = sep)
}

# The difference as a message (NULL when the versions are the same): what
# a run says when it does not make the files again itself -- one inside
# the API's send, whose start made them (6-2-7-4)
.ai_kit_note <- function(dir) {
  v <- .ai_kit_versions(dir)
  if (is.null(v) || !isTRUE(v$differ)) return(NULL)
  .ai_kit_text(v, dir = dir)
}

# 6-2-7-4: before run.R's run (tfl_ai_run()) and the API's send
# (tfl_ai_api_start(), tfl_ai_api_run() called by itself), files of another
# version made again as tfl_ai_refresh_agents() does (6-2-7-2: the old ones
# in ai/.backup/<stamp>/), then one line naming the backup.  Requests,
# decisions and draft specs do not change.  The backup folder (from the
# study folder) invisibly; NULL when the versions are the same.  When the
# files cannot be made again, the difference is said and the run goes on.
.ai_kit_remake <- function(dir) {
  v <- .ai_kit_versions(dir)
  if (is.null(v) || !isTRUE(v$differ)) return(invisible(NULL))
  w <- tryCatch(suppressMessages(tfl_ai_refresh_agents(dir)), error = function(e) e)
  if (inherits(w, "error")) {
    message(.ai_kit_text(v, dir = dir))
    return(invisible(NULL))
  }
  now <- v$installed
  bk <- attr(w, "backup")
  message(if (is.null(bk)) {
    sprintf(tr("AI instruction files remade for tflplanner %s / tflspec %s."), now[["tflplanner"]], now[["tflspec"]])
  } else {
    sprintf(tr("AI instruction files remade for tflplanner %s / tflspec %s; the old ones are in %s/"),
            now[["tflplanner"]], now[["tflspec"]], bk)
  })
  invisible(bk %||% "")
}

# A kit file's checksum, of its text: line ends and blank lines at the end
# aside (an editor on Windows writes other ones).  `bytes`: the file's
.ai_kit_md5 <- function(bytes) {
  f <- tempfile("kit")
  on.exit(unlink(f), add = TRUE)
  text <- gsub("\r\n?", "\n", rawToChar(bytes[bytes != as.raw(0L)]), useBytes = TRUE)
  writeBin(charToRaw(sub("\n+$", "", text, useBytes = TRUE)), f)
  unname(tools::md5sum(f))
}

# Of the files of `snap` (.ai_kit_snapshot(), before they are made again)
# those a person edited: their checksum is not the one recorded when the
# package wrote them.  One with no record (a study prepared before it was
# kept) is not known, so not named; nor is any when the checksums are not of
# the versions that wrote the files last (`made_by`): an older tflplanner
# writes the files and its versions, and leaves the checksums as they were.
.ai_kit_edited <- function(dir, snap) {
  f <- file.path(dir, "ai", "agent_inputs.yml")
  x <- if (file.exists(f)) tryCatch(tflspec::.yaml_read(f), error = function(e) NULL)
  if (!identical(as.character(x$kit_md5$made_by), .ai_kit_made_by(x))) return(character())
  was <- x$kit_md5
  Filter(function(r) length(was[[r]]) == 1L && !identical(as.character(was[[r]]), .ai_kit_md5(snap[[r]])), names(snap))
}

# The versions of ai/agent_inputs.yml (`x`) as one text
.ai_kit_made_by <- function(x) paste("tflplanner", x$tflplanner, "tflspec", x$tflspec)

# The installed versions, and the checksums of the files they made, written to
# ai/agent_inputs.yml (the other keys kept); the versions to prepare.yml's head
# when there is one
.ai_kit_record <- function(dir) {
  now <- .ai_kit_installed()
  f <- file.path(dir, "ai", "agent_inputs.yml")
  x <- if (file.exists(f)) tryCatch(tflspec::.yaml_read(f), error = function(e) NULL)
  if (!is.list(x)) x <- list()
  x$tflplanner <- now[["tflplanner"]]
  x$tflspec <- now[["tflspec"]]
  # (among the checksums, not a key of its own: an older version reads the
  # file's keys, .ai_agent_inputs_read())
  # (the checksums of the files made from the data are kept as they were: .ai_written_record())
  kept <- x$kit_md5[intersect(c("written", "renewed"), names(x$kit_md5))]
  x$kit_md5 <- c(lapply(.ai_kit_snapshot(dir), .ai_kit_md5), list(made_by = .ai_kit_made_by(x)), kept)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  tryCatch(tflspec::.yaml_write(x, f), error = function(e) NULL)
  p <- .ai_prepare_file(dir)
  if (file.exists(p)) {
    l <- readLines(p, warn = FALSE, encoding = "UTF-8")
    for (k in names(now)) {
      line <- sprintf("%s: \"%s\"", k, now[[k]])
      at <- grep(sprintf("^%s:", k), l)
      if (length(at)) {
        l[at[1L]] <- line
      } else {
        after <- c(grep("^tflspec:", l), grep("^written:", l))[1L]
        l <- append(l, line, after = if (is.na(after)) length(l) else after)
      }
    }
    tflspec::.ai_write_text(l, p)
  }
  invisible(f)
}

# The package-made files of a study, from its folder (6-2-7-1): those the
# kit writes and the person does not edit
.ai_kit_made_files <- function(dir) {
  ai <- file.path(dir, "ai")
  rel <- c(file.path("ai", "AGENTS.md"), "AGENTS.md", file.path(".github", "copilot-instructions.md"),
           file.path("ai", ".github", "copilot-instructions.md"), file.path("ai", "CLAUDE.md"),
           file.path("ai", ".claude", "settings.json"), "run.R", file.path("ai", "agent_prompt.md"),
           file.path("ai", list.files(ai, "^instructions-.*[.]md$")),
           file.path("ai", "knowledge", list.files(file.path(ai, "knowledge"), "[.]md$")))
  unique(rel)
}

# The package-made files there now: their bytes, named by the path from the
# study folder
.ai_kit_snapshot <- function(dir) {
  rel <- .ai_kit_made_files(dir)
  rel <- rel[file.exists(file.path(dir, rel))]
  stats::setNames(lapply(rel, function(r) {
    f <- file.path(dir, r)
    readBin(f, "raw", file.size(f))
  }), rel)
}

# After the files were made again: the old text of each one that changed (or
# is gone) to ai/.backup/<stamp>/, at its path from the study folder; a
# message names them.  The paths from the study folder replaced, with the
# backup folder as the attribute `backup` (NULL when nothing changed).
.ai_kit_backup <- function(dir, snap, fn) {
  changed <- vapply(names(snap), function(r) {
    f <- file.path(dir, r)
    !file.exists(f) || !identical(readBin(f, "raw", file.size(f)), snap[[r]])
  }, NA)
  rel <- names(snap)[changed]
  if (!length(rel)) return(structure(character(), backup = NULL))
  stamp <- format(Sys.time(), "%Y%m%d-%H%M%S")
  to <- file.path(dir, "ai", ".backup", stamp)
  i <- 1L
  while (dir.exists(to)) {
    i <- i + 1L
    to <- file.path(dir, "ai", ".backup", paste0(stamp, "-", i))
  }
  for (r in rel) {
    f <- file.path(to, r)
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    writeBin(snap[[r]], f)
  }
  at <- .ai_check_rel(to, dir) %||% to
  message(sprintf("%s: made again from the installed version, %d file%s replaced (the old ones are in %s/): %s.",
                  fn, length(rel), if (length(rel) == 1L) "" else "s", at, paste(rel, collapse = ", ")))
  structure(rel, backup = at)
}

# ai/instructions-<task>.md made again from the study's settings alone: the
# bare instructions of each task whose file is there (tfl_ai_prompt()'s
# system text, as tfl_ai_write_requests() writes it), then the skeleton's
# section (.ai_instructions_spec(), which skips a file that has it already).
# The language and templates from ai/prepare.yml and ai/agent_inputs.yml,
# else the defaults.
.ai_instructions_remake <- function(dir) {
  st <- tryCatch(tfl_ai_prepare_settings(dir), error = function(e) NULL)
  inp <- .ai_agent_inputs_read(dir)
  lang <- st$language
  if (!length(lang)) lang <- NULL
  templates <- if (!is.null(inp)) isTRUE(inp$templates) else !isFALSE(st$templates)
  have <- list.files(file.path(dir, "ai"), "^instructions-.*[.]md$")
  tasks <- intersect(sub("^instructions-(.*)[.]md$", "\\1", have), c("table", "figure"))
  out <- character()
  for (task in tasks) {
    ctx <- if (identical(task, "figure")) {
      tfl_ai_context(task, output_id = "X-0", language = lang)
    } else tfl_ai_context(task, language = lang)
    ctx$study_dir <- dir
    ctx$ai_templates <- templates
    ctx$ai_files <- TRUE
    f <- file.path(dir, .ai_instructions_file(task))
    tflspec::.ai_write_text(tfl_ai_prompt(task, ctx)$system, f)
    out <- c(out, f)
  }
  .ai_instructions_spec(dir)
  out
}

# ---- the files tfl_ai_prepare() writes from the data and the workbooks, edited by hand ----
#
#  Some files of ai/ are what a send reads and are made from the data, the
#  workbooks and the SPEC: the ADaM summary (a person may take out a value
#  that should not go and save it), the study's facts, the templates and the
#  sheets' texts, the documents' texts, the requests.  Making them again
#  replaces an edited one.  So the file as it was is kept in
#  ai/.backup/<stamp>/ at its path first, and named (the screen, in both
#  languages), when it was edited: its checksum is not the one recorded when
#  the app wrote it (agent_inputs.yml, kit_md5's `written`); a study with no
#  record: any one that is changed.  A data file that changed leaves the
#  summary as it was: tfl_ai_prepare() alone makes it again.

# The files, from the study folder
.ai_written_files <- function(dir) {
  ai <- file.path(dir, "ai")
  rel <- c("adam_summary.md", "study_facts.md", "templates.md", "general_sheets.md",
           list.files(ai, "^toc_shell.*[.]md$"),
           file.path("docs", list.files(file.path(ai, "docs"), "[.]md$")),
           file.path("requests", list.files(file.path(ai, "requests"), "[.]md$")))
  rel <- rel[file.exists(file.path(ai, rel))]
  file.path("ai", unique(rel))
}

.ai_written_snapshot <- function(dir) {
  rel <- .ai_written_files(dir)
  x <- stats::setNames(lapply(rel, function(r) {
    f <- file.path(dir, r)
    readBin(f, "raw", file.size(f))
  }), rel)
  # (the checksums as they are now: tfl_ai_prepare() writes their file anew)
  structure(x, mtime = stats::setNames(as.numeric(file.mtime(file.path(dir, rel))), rel),
            written = .ai_written_recorded(dir))
}

.ai_written_recorded <- function(dir) {
  f <- file.path(dir, "ai", "agent_inputs.yml")
  x <- if (file.exists(f)) tryCatch(tflspec::.yaml_read(f), error = function(e) NULL)
  x$kit_md5$written
}

# After they were made again: the files `snap` held that are changed (or
# gone) and were edited, to ai/.backup/<stamp>/; named in a message.  Gives
# list(files, backup) -- the paths from the study folder -- or NULL
.ai_written_keep <- function(dir, snap, fn) {
  rec <- attr(snap, "written")
  rel <- Filter(function(r) {
    f <- file.path(dir, r)
    changed <- !file.exists(f) || !identical(readBin(f, "raw", file.size(f)), snap[[r]])
    changed && (is.null(rec[[r]]) || !identical(as.character(rec[[r]]), .ai_kit_md5(snap[[r]])))
  }, names(snap))
  if (!length(rel)) return(NULL)
  stamp <- format(Sys.time(), "%Y%m%d-%H%M%S")
  to <- file.path(dir, "ai", ".backup", stamp)
  i <- 1L
  while (dir.exists(to)) {
    i <- i + 1L
    to <- file.path(dir, "ai", ".backup", paste0(stamp, "-", i))
  }
  for (r in rel) {
    f <- file.path(to, r)
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    writeBin(snap[[r]], f)
  }
  at <- .ai_check_rel(to, dir) %||% to
  message(sprintf(paste0("%s: made again from the data and the workbooks, %d file%s not as this version had written %s ",
                         "(changed by hand, or by an earlier version); the old in %s/: %s."),
                  fn, length(rel), if (length(rel) == 1L) "" else "s", if (length(rel) == 1L) "it" else "them", at,
                  paste(rel, collapse = ", ")))
  list(files = rel, backup = at)
}

# The checksums of those files as written, kept with the kit's: of the files
# a step wrote (`snap` is how they were before: a new file, or another
# time, even when the text did not change); the others' stay as they were -- a file edited and not made again is
# still the edited one
.ai_written_record <- function(dir, snap) {
  a <- file.path(dir, "ai", "agent_inputs.yml")
  if (!file.exists(a)) return(invisible(NULL))
  x <- tryCatch(tflspec::.yaml_read(a), error = function(e) NULL)
  if (!is.list(x)) return(invisible(NULL))
  if (!is.list(x$kit_md5)) x$kit_md5 <- list()
  was <- x$kit_md5$written %||% attr(snap, "written")
  rel <- .ai_written_files(dir)
  mt <- attr(snap, "mtime")
  new <- Filter(function(r) !r %in% names(mt) || !isTRUE(as.numeric(file.mtime(file.path(dir, r))) == mt[[r]]), rel)
  keep <- was[setdiff(names(was), new)]
  keep <- keep[names(keep) %in% rel]
  got <- lapply(stats::setNames(new, new), function(r) {
    f <- file.path(dir, r)
    .ai_kit_md5(readBin(f, "raw", file.size(f)))
  })
  x$kit_md5$written <- c(keep, got)
  tryCatch(tflspec::.yaml_write(x, a), error = function(e) NULL)
  invisible(NULL)
}

# `expr` (a step that makes some of those files again), the edited ones kept
.ai_written_guard <- function(dir, expr, fn) {
  snap <- .ai_written_snapshot(dir)
  kept <- NULL
  # (kept too when the step stops half-way)
  tryCatch(force(expr), finally = {
    kept <- .ai_written_keep(dir, snap, fn)
    .ai_written_record(dir, snap)
  })
  invisible(kept)
}

# The ADaM summary of an earlier version may list the values of single subjects,
# and every send has it.  One that no version since has written (no checksum
# of it recorded) is made again from the data with the settings kept
# (ai/prepare.yml), the old one kept in ai/.backup/ and named: with the
# instruction files when the study is opened (tfl_ai_refresh_agents()), when a
# send's dialog opens, else at the start of a send or a run by R.  Never in a
# send under way: the person hears of it before anything goes out
# (.ai_summary_said(), in each dialog before a send, until the next send starts)

.ai_summary_rel <- "ai/adam_summary.md"

.ai_summary_old <- function(dir) {
  file.exists(file.path(dir, .ai_summary_rel)) && file.exists(.ai_prepare_file(dir)) &&
    is.null(.ai_written_recorded(dir)[[.ai_summary_rel]])
}

# Was it changed after the study was prepared (by the times: no checksum of an
# old one is kept)?  Not known: it may have been
.ai_summary_edited <- function(dir) {
  at <- tryCatch(as.POSIXct(attr(tfl_ai_prepare_settings(dir), "written")), error = function(e) NA)
  is.na(at) || file.mtime(file.path(dir, .ai_summary_rel)) > at + 2
}

# Its text made anew; an error when the data or the settings cannot be read
.ai_summary_again <- function(dir) {
  x <- tfl_ai_prepare_settings(dir)
  a <- list(path = x$adam %||% file.path(dir, "adam"))
  for (k in intersect(c("datasets", "max_levels", "define", "adam_spec"), names(x))) if (length(x[[k]])) a[[k]] <- x[[k]]
  format(suppressMessages(suppressWarnings(do.call(tfl_ai_adam_summary, a))))
}

# What is said of one made again until the next send starts, with the
# checksums: list(edited, backup), NULL for none.  `note` writes it, NULL takes it out
.ai_summary_note <- function(dir, note) {
  f <- file.path(dir, "ai", "agent_inputs.yml")
  x <- if (file.exists(f)) tryCatch(tflspec::.yaml_read(f), error = function(e) NULL)
  if (missing(note)) return(x$kit_md5$renewed)
  if (!is.list(x) || (is.null(note) && is.null(x$kit_md5$renewed))) return(invisible(NULL))
  if (!is.list(x$kit_md5)) x$kit_md5 <- list()
  x$kit_md5$renewed <- note
  tryCatch(tflspec::.yaml_write(x, f), error = function(e) NULL)
  invisible(NULL)
}

# Before a send or a run by R; where it cannot be made again, `stop` says what
# to do.  An edited one replaced for a person at the console: the send waits
# for them to look at the new one (`look`)
.ai_summary_renew <- function(dir, fn, stop = tflspec::.ard_stop, look = FALSE) {
  if (!.ai_summary_old(dir)) return(invisible(NULL))
  text <- tryCatch(.ai_summary_again(dir), error = function(e) e)
  if (inherits(text, "error")) {
    stop(sprintf(paste0("%s: nothing was sent or built. ai/adam_summary.md was written by an earlier version, which may list values of ",
                        "single subjects, and it could not be made again from the data (%s). Put the study's ADaM files back where they ",
                        "were, or prepare the study again (tfl_ai_prepare(), step 1)."),
                 fn, tflspec::.ai_one_line(conditionMessage(text))))
  }
  note <- list(edited = .ai_summary_edited(dir))
  kept <- .ai_written_guard(dir, tflspec::.ai_write_text(text, file.path(dir, .ai_summary_rel)), fn)
  if (is.null(kept)) return(invisible(NULL))
  note$backup <- kept$backup
  .ai_summary_note(dir, note)
  if (look && note$edited && interactive() && is.null(shiny::getDefaultReactiveDomain())) {
    stop(sprintf(paste0("%s: nothing was sent yet. ai/adam_summary.md was made again from the data. The old one may have been changed after the ",
                        "study was prepared; it is kept as it was in %s. Look at the new one, then send again."), fn, note$backup))
  }
  invisible(note)
}

# When a dialog before a send opens: made again if it is an old one; what is to
# be said, or `error`, why it could not be made
.ai_summary_ready <- function(dir) {
  got <- tryCatch(suppressMessages(.ai_summary_renew(dir, "tfl_ai_api_start()")), error = function(e) list(error = conditionMessage(e)))
  if (is.null(got$error)) return(.ai_summary_note(dir))
  got$unread <- setdiff(tryCatch(.ai_subject_ids(dir)$unread, error = function(e) character()), .ai_no_data)
  got
}

# The buttons of a dialog before a send: where nothing can go, none to send
.ai_send_footer <- function(id, t, summary = NULL) {
  if (!is.null(summary$error)) return(shiny::modalButton(t("Close")))
  shiny::tagList(
    shiny::modalButton(t("Cancel")),
    shiny::actionButton(id, t("Send"), class = "btn-primary",
                        onclick = "var b = this; setTimeout(function() { b.disabled = true; }, 0);"))
}

# Said in the dialogs before a send
.ai_summary_said <- function(note, t) {
  if (is.null(note)) return(NULL)
  shiny::div(class = "alert alert-warning py-2 ai-summary-renewed", role = "alert",
             if (!is.null(note$error)) {
               shiny::tagList(t("The data summary for the AI (ai/adam_summary.md) was written by an earlier version, which may list values of single subjects, and it could not be made again from the data. Put the study's ADaM files back where they were, or prepare the study again in step 1. Until then nothing is sent."),
                              if (length(note$unread)) shiny::div(sprintf(t("Files that could not be read: %s."), paste(note$unread, collapse = ", "))))
             } else if (isTRUE(note$edited)) {
               sprintf(t("The data summary for the AI (ai/adam_summary.md) was made again from the data: the one of the earlier version may list values of single subjects. It may have been changed after the study was prepared; it is kept as it was in %s. Look at the new one before you send."),
                       note$backup)
             } else {
               sprintf(t("The data summary for the AI (ai/adam_summary.md) was made again from the data: the one of the earlier version may list values of single subjects. The old one is in %s."),
                       note$backup)
             })
}
