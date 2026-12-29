# A save that did not finish (#1125).  save_study() keeps the files it may
# change, as they were, only in memory: R ending during the save (killed,
# power cut, out of memory) left the study folder with some files of the new
# save and some of the old.  So before its first write or unlink in the
# study folder the save writes its journal there, <study>/.tflplanner-saving.rds
# (who saves, every file's bytes as before, and a number of its own), and
# removes it after the state is written: the state is the commit.  A journal
# there with nobody saving, the state not of its number, is a save that did
# not finish, and its files are put back from it; the state of its number, the
# save finished and only its journal was left.  Another computer's process
# cannot be looked at: its journal an hour old by the folder's own clock
# counts as ended, so a save makes sure its journal is still there before
# each group of writes.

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
.take_save_notes <- function(root) {
  k <- .journal_key(root)
  out <- .save_notes[[k]]
  if (length(out)) rm(list = k, envir = .save_notes)
  out
}

# The sentences (the English is the key of inst/i18n/strings/study.csv)
.unfinished_msg <- c(
  dead = "The last save of this study (%s, %s) did not finish, and its changes are lost. The files were put back as they were before it; the %d files replaced are kept in %s.",
  nothing = "The last save of this study (%s, %s) did not finish, and its changes are lost. Its files were as they were before it: nothing was replaced.",
  running = "This study is being saved now by %s on %s (started %s). Open it again in a moment.",
  waiting = "A save of this study by %s on %s (started %s) has not finished. It can be opened from %s.",
  unknown = "A save of this study by %s on %s (started %s) has not finished, so it cannot be opened.",
  reopen = "The last save of this study (%s, %s) did not finish. Open the study again.",
  unreadable = "A save of this study did not finish and its record cannot be read, so it cannot be opened: %s. If nobody is saving the study, delete that file and open the study again, then look at its last changes.")

.overtaken_msg <- "This save was stopped: another session has put the study's files back meanwhile. Your changes are still unsaved here; save again."
# how old another computer's journal is before it counts as ended, seconds
.journal_stale <- 3600

.note_text <- function(note, t = identity) do.call(sprintf, c(list(t(note$key)), note$args))

# ------------------------------------------------------------- the journal

.this_machine <- function() {
  s <- Sys.info()
  list(host = s[["nodename"]], sysname = s[["sysname"]],
       boot = tryCatch(as.numeric(ps::ps_boot_time()), error = function(e) NA_real_))
}

.journal_new <- function(study_id, snap, home = tflplanner_home()) {
  state <- .state_file(study_id, normalizePath(home, "/", mustWork = FALSE))
  m <- .this_machine()
  now <- Sys.time()
  list(format = 1L, id = sprintf("%d-%.6f", Sys.getpid(), as.numeric(now)),
       study_id = study_id, user = Sys.info()[["user"]], host = m$host, sysname = m$sysname,
       boot = m$boot, pid = Sys.getpid(), created = .proc_created(Sys.getpid()),
       started = format(now, "%Y-%m-%d %H:%M:%S"),
       tflplanner = as.character(utils::packageVersion("tflplanner")), state = state,
       files = snap)
}

# TRUE when the save of `job` wrote its state: it is committed, its journal
# only left.  The state names the save that wrote it (.write_state()): one
# of another home, or saved by others since, is not this save's.  The
# journal says it too (.journal_done()): another computer cannot see the
# state.
.save_committed <- function(job) {
  isTRUE(job$committed) || file.exists(job$state) && identical(tryCatch(
    jsonlite::fromJSON(job$state, simplifyVector = FALSE)[["save"]], error = function(e) NULL), job$id)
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
    length(x$pid) == 1L && length(x$host) == 1L && is.character(x$state) &&
    length(x$state) == 1L
  if (ok) x
}

# The state written: the journal says so, with no files left in it, then
# goes.  One that cannot be removed (held by a scanner, a sync tool) is then
# a finished save's for every reader.
.journal_done <- function(root, job) {
  f <- .journal_file(root)
  tmp <- paste0(f, ".tmp-", Sys.getpid())
  on.exit(unlink(tmp), add = TRUE)
  job$files <- list()
  job$committed <- TRUE
  tryCatch({
    saveRDS(job, tmp, compress = FALSE)
    .rename_retry(tmp, f, tries = 5L)
  }, error = function(e) NULL)
  .journal_remove(root)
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

# The journal as it was armed, by size and time
.journal_stamp <- function(root) file.info(.journal_file(root))[c("size", "mtime")]

# TRUE when the journal there is still this save's (read only when its size
# or time is not the one armed)
.journal_mine <- function(root, job, stamp = NULL) {
  if (!file.exists(.journal_file(root))) return(FALSE)
  if (!is.null(stamp) && identical(.journal_stamp(root), stamp)) return(TRUE)
  now <- .journal_read(root)
  keys <- c("id", "pid", "created", "started")
  !is.null(now) && identical(now[keys], job[keys])
}

# Before each group of writes: a save whose journal is gone or another's
# stops there, writing nothing more
.journal_check <- function(root, job, stamp) {
  if (!.journal_mine(root, job, stamp)) {
    stop(structure(class = c("tflplanner_save_overtaken", "error", "condition"),
                   list(message = .overtaken_msg, call = NULL)))
  }
  invisible()
}

# A save that stopped with an error: its files put back, then the journal
# removed, only when every file is back.  Its state written: it is committed,
# and only the journal goes.  Its journal gone or another's: another session
# has put the files back, and they stay as that one left them.
.save_abort <- function(root, job) {
  if (!.journal_mine(root, job)) return(invisible())
  failed <- if (!.save_committed(job)) .save_rollback(root, job$files)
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

# The journal's age by the folder's own clock, seconds: its time against that
# of a file written there now.  NA: cannot be told (nothing can be written).
.journal_age <- function(root) {
  probe <- paste0(.journal_file(root), ".tmp-age-", Sys.getpid())
  on.exit(unlink(probe))
  ok <- tryCatch({
    .write_whole(writeLines("", probe))
    TRUE
  }, error = function(e) FALSE)
  if (!ok) return(NA_real_)
  as.numeric(difftime(file.mtime(probe), file.mtime(.journal_file(root)), units = "secs"))
}

# NULL (no journal), or list(state, job, wait): "done" (the save finished,
# whoever is alive; only its journal is left), "dead" (the save ended, or
# counts as ended), "running", "unknown" (`wait`: the seconds until another
# computer's counts as ended), "unreadable".  A journal of this computer is
# never decided by age.
.save_unfinished <- function(root) {
  if (!length(root) || is.na(root) || !file.exists(.journal_file(root))) return(NULL)
  job <- .journal_read(root)
  if (is.null(job)) {
    if (!file.exists(.journal_file(root))) return(NULL)
    return(list(state = "unreadable", job = NULL))
  }
  if (.save_committed(job)) return(list(state = "done", job = job))
  m <- .this_machine()
  same <- identical(job$host, m$host) && identical(job$sysname, m$sysname)
  age <- if (!same) .journal_age(root) else NA_real_
  state <- if (!same) {
    if (isTRUE(age >= .journal_stale)) "dead" else "unknown"
  } else {
    now <- .proc_created(job$pid)
    if (is.na(now)) {
      # (a process that cannot be looked at: not the save's when the
      # computer was started since)
      if (.pid_there(job$pid) && !isTRUE(abs(m$boot - job$boot) > 60)) "unknown" else "dead"
    } else if (.pid_zombie(job$pid)) {
      "dead"
    } else if (!isTRUE(is.finite(job$created))) {
      "unknown"
    } else if (abs(now - job$created) >= 1 &&
                 !isTRUE(abs((now - m$boot) - (job$created - job$boot)) < 1)) {
      # (another process has its number, or the computer was started again.
      # The same time since the start is the same process: the clock was set)
      "dead"
    } else if (job$pid == Sys.getpid() && !isTRUE(.saving[[.journal_key(root)]])) {
      "dead"
    } else "running"
  }
  list(state = state, job = job, wait = .journal_stale - age)
}

# The condition of a study that cannot be opened, saved or run (class
# `tflplanner_save_unfinished`; `key` and `args`: its sentence, for the app)
.unfinished_condition <- function(root, u) {
  job <- u$job
  # ("dead" stops a run only: an open or a save puts the files back)
  kind <- if (identical(u$state, "dead")) "reopen" else u$state
  if (kind == "unknown" && isTRUE(u$wait > 0)) kind <- "waiting"
  args <- switch(kind,
    reopen = list(job$user, job$started),
    unreadable = list(.journal_file(root)),
    # (by this computer's time, to the minute not before it)
    waiting = list(job$user, job$host, job$started, format(Sys.time() + u$wait + 59, "%H:%M")),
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

# An R of its own started from the app that reads a study's files (a
# combining): a save going on meanwhile is waited for, not a fault
.wait_saved <- function(path, secs = 60) {
  until <- Sys.time() + secs
  repeat {
    out <- tryCatch(.check_unfinished_save(path), tflplanner_save_unfinished = function(e) e)
    if (!inherits(out, "tflplanner_save_unfinished")) return(invisible())
    if (!identical(out$state, "running") || Sys.time() >= until) stop(out)
    Sys.sleep(0.5)
  }
}

# Before a study folder is read or written: a save that did not finish is
# put back ("dead"); one going on, or one that cannot be told to have
# ended, stops (`tflplanner_save_unfinished`)
.check_unfinished_save <- function(root) {
  u <- .save_unfinished(root)
  if (is.null(u)) return(invisible("none"))
  # (finished: nothing to put back and nothing to say)
  if (identical(u$state, "done")) {
    .journal_remove(root)
    return(invisible("done"))
  }
  if (!identical(u$state, "dead")) stop(.unfinished_condition(root, u))
  .save_recover(root, u$job)
  invisible(u$state)
}
