# A save that did not finish (#1125).  save_study() keeps the files it may
# change, as they were, only in memory: R ending during the save (killed,
# power cut, out of memory) left the study folder with some files of the new
# save and some of the old.  So before its first write or unlink in the
# study folder the save writes its journal there, <study>/.tflplanner-saving.rds
# (who saves, and every file's bytes as before), and removes it after its
# last: a journal that is there with nobody saving is a save that did not
# finish, and its files are put back from it.

.journal_name <- ".tflplanner-saving.rds"
.unfinished_dir <- ".unfinished-save"
.journal_file <- function(root) file.path(root, .journal_name)
.journal_key <- function(root) normalizePath(root, "/", mustWork = FALSE)

# the saves going on in this process, by study folder
.saving <- new.env(parent = emptyenv())

# What a recovery did, or what is to be said of a study folder, kept until
# the app says it (the open may be one the app does not see: planner_app()'s
# own, a save's)
.save_notes <- new.env(parent = emptyenv())
.note_put <- function(root, note) {
  k <- .journal_key(root)
  # (an open that looks twice says it once)
  .save_notes[[k]] <- unique(c(.save_notes[[k]], list(note)))
  invisible()
}
# (a save makes the state the files': nothing of #1126 to say after it)
.note_forget_restated <- function(root) {
  k <- .journal_key(root)
  if (length(.save_notes[[k]])) {
    .save_notes[[k]] <- Filter(function(n) is.null(n$spec), .save_notes[[k]])
  }
  invisible()
}
.take_save_notes <- function(root) {
  k <- .journal_key(root)
  out <- .save_notes[[k]]
  if (length(out)) rm(list = k, envir = .save_notes)
  out
}

# The sentences (the English is the key of inst/i18n/strings/study.csv)
.unfinished_msg <- c(
  dead = "The last save of this study (%s, %s) did not finish. Its files were put back as they were before it; the %d files replaced are kept in %s.",
  nothing = "The last save of this study (%s, %s) did not finish. Its files were as they were before it: nothing was replaced.",
  running = "This study is being saved now by %s on %s (started %s). Open it again in a moment.",
  unknown = "A save of this study by %s on %s, started %s, has not finished. If it is still running, wait for it; if it has ended, put the files back.",
  reopen = "The last save of this study (%s, %s) did not finish. Open the study again.",
  unreadable = "The record of a save that did not finish (%s) cannot be read, so no file was put back.")

.note_text <- function(note, t = identity) do.call(sprintf, c(list(t(note$key)), note$args))

# ------------------------------------------------------------- the journal

.this_machine <- function() {
  s <- Sys.info()
  list(host = s[["nodename"]], sysname = s[["sysname"]],
       boot = tryCatch(as.numeric(ps::ps_boot_time()), error = function(e) NA_real_))
}

.journal_new <- function(study_id, snap) {
  m <- .this_machine()
  now <- Sys.time()
  list(format = 1L, id = sprintf("%d-%.6f", Sys.getpid(), as.numeric(now)),
       study_id = study_id, user = Sys.info()[["user"]], host = m$host, sysname = m$sysname,
       boot = m$boot, pid = Sys.getpid(), created = .proc_created(Sys.getpid()),
       started = format(now, "%Y-%m-%d %H:%M:%S"),
       tflplanner = as.character(utils::packageVersion("tflplanner")), files = snap)
}

# The journal written: there, it is complete.  Stops (nothing changed) when
# it cannot be, or when another save has put one there meanwhile.
.journal_arm <- function(root, job) {
  f <- .journal_file(root)
  tmp <- paste0(f, ".tmp-", Sys.getpid())
  on.exit(unlink(tmp), add = TRUE)
  .save_write(f, saveRDS(job, tmp, compress = FALSE))
  .save_step("journal tmp")
  if (file.exists(f)) {
    u <- .save_unfinished(root) %||% list(state = "unknown", job = job)
    stop(.unfinished_condition(root, u))
  }
  .rename_retry(tmp, f)
}

# The paths a journal may name: inside the study folder, its top's files and
# what is under spec/ and programs/
.journal_paths_ok <- function(rel) {
  if (!is.character(rel) || anyNA(rel) || !all(nzchar(rel))) return(FALSE)
  win <- identical(.Platform$OS.type, "windows")
  parts <- strsplit(rel, if (win) "[/\\\\]" else "/")
  !any(vapply(parts, function(p) any(p %in% c("", ".", "..")), NA)) &&
    !(win && any(grepl(":", rel, fixed = TRUE))) &&
    all(!grepl("/", rel, fixed = TRUE) | grepl("^(spec|programs)/", rel)) &&
    !.journal_name %in% rel
}

# The journal as read, or NULL when it does not read (tried again for a
# moment: a file just written may be held by a scanner)
.journal_read <- function(root, tries = 10L) {
  f <- .journal_file(root)
  for (i in seq_len(tries)) {
    x <- tryCatch(suppressWarnings(readRDS(f)), error = function(e) NULL)
    if (!is.null(x) || !file.exists(f)) break
    if (i < tries) Sys.sleep(0.1)
  }
  ok <- is.list(x) && identical(x$format, 1L) && is.list(x$files) &&
    (!length(x$files) || (!is.null(names(x$files)) && .journal_paths_ok(names(x$files)) &&
       all(vapply(x$files, is.raw, NA)))) &&
    length(x$pid) == 1L && length(x$host) == 1L
  if (ok) x
}

# TRUE when the journal is gone
.journal_remove <- function(root, tries = 20L, wait = 0.1) {
  f <- .journal_file(root)
  for (i in seq_len(tries)) {
    unlink(f)
    if (!file.exists(f)) return(TRUE)
    if (i < tries) Sys.sleep(wait)
  }
  FALSE
}

# The save's last write in the study folder is done: its journal removed.
# Stops (the save then rolls back) when it cannot be, and when it is no
# longer this save's: another session put the files back meanwhile.
.journal_commit <- function(root, job) {
  f <- .journal_file(root)
  now <- if (file.exists(f)) .journal_read(root)
  if (!file.exists(f) || (!is.null(now) && !identical(now$id, job$id))) {
    stop("The files of this study were put back by another session while it was being saved; nothing was saved.",
         call. = FALSE)
  }
  if (!.journal_remove(root)) {
    stop(sprintf("Could not remove %s: another program may be holding it. Nothing was saved; try again.", f),
         call. = FALSE)
  }
  invisible()
}

# A save that stopped with an error: its files put back, then the journal
# removed, only when every file is back
.save_abort <- function(root, job) {
  now <- if (file.exists(.journal_file(root))) .journal_read(root)
  # (another save's journal: it governs the folder)
  if (!is.null(now) && !identical(now$id, job$id)) return(invisible())
  failed <- .save_rollback(root, job$files)
  if (!length(failed)) {
    .journal_remove(root)
  } else {
    message("Some files could not be put back as they were before the save (",
            paste(failed, collapse = ", "), "); they are put back when the study is next opened.")
  }
  invisible()
}

# ----------------------------------------------------- what a journal says

# Is a process of this pid there (when its create time cannot be read)
.pid_there <- function(pid) {
  tryCatch(pid %in% ps::ps_pids(), error = function(e) TRUE)
}
.pid_zombie <- function(pid) {
  isTRUE(tryCatch(ps::ps_status(ps::ps_handle(as.integer(pid))) == "zombie",
                  error = function(e) FALSE))
}

# NULL (no journal), or list(state, job): "dead" (the save ended without
# finishing), "running", "unknown" (another machine, or a process that
# cannot be looked at), "unreadable".  Never decided by age.
.save_unfinished <- function(root) {
  if (!length(root) || is.na(root) || !file.exists(.journal_file(root))) return(NULL)
  job <- .journal_read(root)
  if (is.null(job)) {
    if (!file.exists(.journal_file(root))) return(NULL)
    return(list(state = "unreadable", job = NULL))
  }
  m <- .this_machine()
  same <- identical(job$host, m$host) && identical(job$sysname, m$sysname) &&
    isTRUE(abs(job$boot - m$boot) <= 2)
  state <- if (!same) "unknown" else {
    now <- .proc_created(job$pid)
    if (is.na(now)) {
      if (.pid_there(job$pid)) "unknown" else "dead"
    } else if (.pid_zombie(job$pid)) {
      "dead"
    } else if (!isTRUE(is.finite(job$created))) {
      "unknown"
    } else if (abs(now - job$created) >= 1) {
      "dead"
    } else if (job$pid == Sys.getpid() && !isTRUE(.saving[[.journal_key(root)]])) {
      "dead"
    } else "running"
  }
  list(state = state, job = job)
}

# The condition of a study that cannot be opened, saved or run (class
# `tflplanner_save_unfinished`; `key` and `args`: its sentence, for the app)
.unfinished_condition <- function(root, u) {
  job <- u$job
  # ("dead" stops a run only: an open or a save puts the files back)
  kind <- if (identical(u$state, "dead")) "reopen" else u$state
  args <- switch(kind,
    reopen = list(job$user, job$started),
    unreadable = list(.journal_file(root)),
    list(job$user, job$host, job$started))
  note <- list(key = .unfinished_msg[[kind]], args = args)
  structure(class = c("tflplanner_save_unfinished", "error", "condition"),
    list(message = .note_text(note), call = NULL, state = u$state, job = job[names(job) != "files"],
         path = root, key = note$key, args = args))
}

# --------------------------------------------------------- putting back

# Whether the file `f` holds `bytes`
.same_bytes <- function(f, bytes) {
  file.exists(f) && isTRUE(tryCatch(
    suppressWarnings(identical(readBin(f, "raw", file.size(f)), bytes)),
    error = function(e) FALSE))
}

# `bytes` written to `f`: TRUE when it holds them
.put_bytes <- function(bytes, f) {
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  tryCatch(.write_whole(writeBin(bytes, f)), error = function(e) NULL)
  .same_bytes(f, bytes)
}

# The files of an unfinished save put back as its journal has them.  Every
# file replaced or taken away is first copied to
# <study>/.unfinished-save/<time>/; the journal goes last, only when every
# file is back.  Cut off itself, it is done again with the same result.
.save_recover <- function(root, job) {
  snap <- job$files
  now <- .save_files_now(root)
  extra <- setdiff(now, names(snap))
  back <- names(snap)[!vapply(names(snap), function(r) .same_bytes(file.path(root, r), snap[[r]]), NA)]
  replaced <- c(intersect(back, now), extra)
  keep <- NULL
  if (length(replaced)) {
    base <- file.path(root, .unfinished_dir, format(Sys.time(), "%Y%m%d-%H%M%S"))
    keep <- base
    i <- 1L
    while (file.exists(keep)) {
      i <- i + 1L
      keep <- paste0(base, "-", i)
    }
    # (all copied before any is touched)
    for (r in replaced) {
      f <- file.path(root, r)
      size <- file.size(f)
      bytes <- tryCatch(suppressWarnings(readBin(f, "raw", size)), error = function(e) NULL)
      if (is.null(bytes) || !.put_bytes(bytes, file.path(keep, r))) {
        stop(sprintf("Could not put back %s: close what holds it and open the study again.", f),
             call. = FALSE)
      }
    }
  }
  # (the extra files first: one whose name differs only in case from a file
  # put back is that file on Windows)
  for (r in extra) {
    f <- file.path(root, r)
    unlink(f)
    if (file.exists(f)) {
      stop(sprintf("Could not put back %s: close what holds it and open the study again.", f),
           call. = FALSE)
    }
  }
  for (r in names(snap)) {
    f <- file.path(root, r)
    if (.same_bytes(f, snap[[r]])) next
    if (!.put_bytes(snap[[r]], f)) {
      stop(sprintf("Could not put back %s: close what holds it and open the study again.", f),
           call. = FALSE)
    }
    .save_step("recover")
  }
  if (!.journal_remove(root)) {
    stop(sprintf("Could not put back %s: close what holds it and open the study again.",
                 .journal_file(root)), call. = FALSE)
  }
  note <- if (length(replaced)) {
    list(key = .unfinished_msg[["dead"]],
         args = list(job$user, job$started, length(replaced), keep))
  } else list(key = .unfinished_msg[["nothing"]], args = list(job$user, job$started))
  message(.note_text(note))
  .note_put(root, note)
  invisible(keep)
}

# Before a study folder is read or written: a save that did not finish is
# put back ("dead"), one going on or not known to have ended stops
# (`tflplanner_save_unfinished`).  A journal that does not read is named and
# left (`tell`), and the study goes on as it did before.
.check_unfinished_save <- function(root, tell = TRUE) {
  u <- .save_unfinished(root)
  if (is.null(u)) return(invisible("none"))
  if (identical(u$state, "dead")) {
    .save_recover(root, u$job)
  } else if (identical(u$state, "unreadable")) {
    if (tell) {
      note <- list(key = .unfinished_msg[["unreadable"]], args = list(.journal_file(root)))
      message(.note_text(note))
      .note_put(root, note)
    }
  } else {
    stop(.unfinished_condition(root, u))
  }
  invisible(u$state)
}

# A journal that does not read, moved aside before a save writes its own:
# kept, not written over
.journal_set_aside <- function(root) {
  dir <- file.path(root, .unfinished_dir)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  .rename_retry_keep(.journal_file(root), file.path(dir, paste0(
    "unreadable-", format(Sys.time(), "%Y%m%d-%H%M%S"), "-", Sys.getpid(), ".rds")))
}
.rename_retry_keep <- function(from, to) {
  if (!isTRUE(suppressWarnings(file.rename(from, to)))) {
    stop(sprintf("Could not remove %s: another program may be holding it. Nothing was saved; try again.", from),
         call. = FALSE)
  }
  invisible(to)
}

# What the app's [Put the files back] does, for a save not known to have
# ended.  `job`: the save the person was told of; another one there now
# (or one going on here) is not put back.
.restore_unfinished_save <- function(path, job = NULL) {
  u <- .save_unfinished(path)
  if (is.null(u)) return(invisible(FALSE))
  if (identical(u$state, "running") || identical(u$state, "unreadable") ||
      (!is.null(job) && !identical(u$job$id, job$id))) {
    stop(.unfinished_condition(path, u))
  }
  .save_recover(path, u$job)
  invisible(TRUE)
}
