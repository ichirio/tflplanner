# A save that did not finish (#1125).  save_study() keeps the files it may
# change, as they were, only in memory: R ending during the save (killed,
# power cut, out of memory) left the study folder with some files of the new
# save and some of the old.  So before its first write or unlink in the
# study folder the save writes its journal there, <study>/.tflplanner-saving.rds
# (who saves, every file's bytes as before, and the state file's md5), and
# removes it after the state is written: the state is the commit.  A journal
# there with nobody saving, the state still the one before, is a save that
# did not finish, and its files are put back from it; the state another, the
# save finished and only its journal was left.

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
  unknown = "A save of this study by %s on %s (started %s) has not finished, so it cannot be opened.",
  reopen = "The last save of this study (%s, %s) did not finish. Open the study again.",
  unreadable = "A save of this study did not finish and its record cannot be read, so it cannot be opened: %s")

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
       state_md5 = unname(tools::md5sum(state)), files = snap)
}

# TRUE when the save of `job` wrote its state: it is committed, its journal
# only left.  A state file not there (another home) says nothing: not.
.save_committed <- function(job) {
  file.exists(job$state) && !identical(unname(tools::md5sum(job$state)), job$state_md5)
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

# Before the state is written: stops (the save then rolls back) when the
# journal is no longer this save's, another session having put the files back
.journal_still_mine <- function(root, job) {
  f <- .journal_file(root)
  now <- if (file.exists(f)) .journal_read(root)
  if (!file.exists(f) || (!is.null(now) && !identical(now$id, job$id))) {
    stop("The files of this study were put back by another session while it was being saved; nothing was saved.",
         call. = FALSE)
  }
  invisible()
}

# A save that stopped with an error: its files put back, then the journal
# removed, only when every file is back.  Its state written: it is committed,
# and only the journal goes.
.save_abort <- function(root, job) {
  now <- if (file.exists(.journal_file(root))) .journal_read(root)
  # (another save's journal: it governs the folder)
  if (!is.null(now) && !identical(now$id, job$id)) return(invisible())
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
# put back ("dead"); one going on, or one that cannot be told to have
# ended, stops (`tflplanner_save_unfinished`)
.check_unfinished_save <- function(root) {
  u <- .save_unfinished(root)
  if (is.null(u)) return(invisible("none"))
  if (!identical(u$state, "dead")) stop(.unfinished_condition(root, u))
  # (the state written: nothing to put back and nothing to say)
  if (.save_committed(u$job)) .journal_remove(root) else .save_recover(root, u$job)
  invisible(u$state)
}
