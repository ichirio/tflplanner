# The kept store of a study, register_study(), unregister_study() and
# list_studies().
# Split from R/study.R by section; no code changed.

# What tflplanner keeps about a study (its home's studies/<id>/: the saved
# state, its history, an unsaved draft) goes into the study folder when the
# study is unregistered, and comes back when the folder is registered again:
# taking a study off the list loses nothing.  A folder that cannot be reached
# (moved, its drive not connected) or written to: it is kept in the home,
# unregistered/<id>/, until the study is registered again.
.kept_dir <- function(path) file.path(path, ".tflplanner")

.kept_home_dir <- function(id, home) file.path(home, "unregistered", id)

# character() once it is kept; else why it is in neither place
.keep_store <- function(id, path, home = tflplanner_home()) {
  why <- character()
  for (to in c(if (nzchar(path) && dir.exists(path)) .kept_dir(path), .kept_home_dir(id, home))) {
    bad <- .copy_store(.store_dir(id, home), to)
    if (!length(bad)) {
      if (length(why)) message("tflplanner: kept in ", to, ", not in ", why)
      return(character())
    }
    why <- c(why, paste0(to, ": ", paste(bad, collapse = ", ")))
  }
  why
}

# A store's files; the ARD fetched for input assistance (ard/) is made again
# when needed
.store_files <- function(dir) {
  f <- list.files(dir, recursive = TRUE, all.files = TRUE)
  f[!startsWith(f, "ard/")]
}

.aside_words <- "What %s had before is set aside in %s."

# The store copied to `to`, whole or not at all: character() when it is, else
# the names of the files that were not copied (by their size), or why the copy
# could not take its place.  The copy is made in `beside` and takes its place
# when it is whole; what `to` had and the copy has not is set aside there, never
# deleted, and said (guarded() shows it on the screen)
.copy_store <- function(from, to, beside = dirname(to)) {
  new <- tempfile(paste0(basename(to), format(Sys.time(), "-%Y%m%d%H%M%S-")), beside)
  dir.create(new, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(new, recursive = TRUE), add = TRUE)
  for (f in setdiff(list.files(from, all.files = TRUE, no.. = TRUE), "ard")) {
    suppressWarnings(file.copy(file.path(from, f), new, recursive = TRUE, copy.date = TRUE))
  }
  f <- .store_files(from)
  bad <- f[!(file.size(file.path(from, f)) == file.size(file.path(new, f))) %in% TRUE]
  if (length(bad)) return(bad)
  # character(), or why not
  move <- function(a, b) tryCatch({
    .rename_retry(a, b)
    character()
  }, error = conditionMessage)
  aside <- NULL
  if (dir.exists(to)) {
    old <- .store_files(to)
    if (all(tools::md5sum(file.path(to, old)) == tools::md5sum(file.path(new, old))) %in% TRUE) {
      unlink(to, recursive = TRUE)
    } else {
      aside <- paste0(new, "-before")
      if (length(why <- move(to, aside))) return(why)
    }
  }
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  if (length(why <- move(new, to))) {
    if (!is.null(aside) && length(move(aside, to))) why <- c(why, sprintf(.aside_words, to, aside))
    return(why)
  }
  if (!is.null(aside)) {
    message(structure(class = c("tflplanner_aside", "tflplanner_said", "message", "condition"), list(
      message = paste0("tflplanner: ", sprintf(.aside_words, to, aside), "\n"), call = NULL,
      words = .aside_words, args = list(to, aside))))
  }
  character()
}

# The kept store back in the home: its saved state, history and draft.
# TRUE: the state is back.
.restore_store <- function(id, path, home = tflplanner_home()) {
  # (the home's is the later one: it is taken when the folder could not be
  # reached, and goes when the study is registered)
  is_its <- function(d) {
    f <- file.path(d, "state.json")
    file.exists(f) &&
      identical(.read_or_say(jsonlite::fromJSON(f, simplifyVector = FALSE))$meta$study_id, id)
  }
  from <- Find(is_its, c(.kept_home_dir(id, home), .kept_dir(path)))
  if (is.null(from)) return(FALSE)
  # the kept store comes back as it was; register_study() then compares
  # the definition files with its record (#274): an edit made while the
  # study was off the list is read and taken in, the kept state going to
  # the history.  The old folder goes only once every file is in the home
  bad <- .copy_store(from, .store_dir(id, home), beside = dirname(.kept_home_dir(id, home)))
  if (length(bad)) {
    stop("Study '", id, "' is not registered: its saved state could not be copied back from ",
         from, " (all of it is still there): ", paste(bad, collapse = ", "), call. = FALSE)
  }
  unlink(from, recursive = TRUE)
  TRUE
}

#' @rdname create_study
#' @export
register_study <- function(path, home = tflplanner_home()) {
  # never a study folder the home is in (#359)
  if (dir.exists(path) && .under(home, path)) {
    stop(sprintf("The home %s is inside the study folder %s.", home,
                 normalizePath(path, "/", mustWork = FALSE)), call. = FALSE)
  }
  # (a save that did not finish, before study.yml is read, #1125)
  if (dir.exists(path)) .check_unfinished_save(path)
  meta <- .read_meta(path)
  .check_one_series(path)
  id <- .check_study_id(meta$study_id)
  st <- .read_state(id, home)
  if (!is.null(st) &&
      !identical(normalizePath(st$path, "/", FALSE),
                 normalizePath(path, "/"))) {
    stop("Study '", id, "' is already registered at ", st$path, ".",
         call. = FALSE)
  }
  # a folder with no RStudio project gets one, as create_study() makes it
  if (!length(list.files(path, "\\.Rproj$", ignore.case = TRUE))) {
    writeLines(.rproj, file.path(path, paste0(id, ".Rproj")))
  }
  # unregistered before: what tflplanner kept comes back as it was, the
  # definition files compared with its record (an edit made while the
  # study was off the list is taken in, #274)
  if (is.null(st)) {
    .restore_store(id, path, home)
    st <- .read_state(id, home)
    if (!is.null(st)) {
      st$path <- normalizePath(path, "/")
      s <- .adopt_spec(st, home, full = .reads_whole(st))
      if (!identical(s$spec$status, "invalid")) .write_state(s, home)
      .spec_note(s)
      .set_config("last_study", id, home)
      return(s)
    }
  }
  # a folder new to tflplanner: its definition files are the study
  s <- .new_study(path, meta[.study_fields()], .planner_with(.empty_spec()))
  r <- .read_spec(s, path)
  problems <- attr(r, "problems")
  attr(r, "problems") <- NULL
  if (.has_errors(problems)) {
    if (isTRUE(attr(r, "old_form"))) .old_names_check(path)
    stop(.spec_invalid_condition(problems))
  }
  .write_state(r, home)
  r$spec <- list(status = "same", files = .spec_diff(NULL, list()))
  .set_config("last_study", id, home)
  r
}

#' @rdname create_study
#' @export
unregister_study <- function(study_id, home = tflplanner_home()) {
  if (length(study_id) != 1L || is.na(study_id) || !nzchar(study_id)) {
    stop("unregister_study() takes one study ID.", call. = FALSE)
  }
  study_id <- .check_study_id(study_id)
  st <- .read_state(study_id, home)
  if (is.null(st)) {
    stop("Study '", study_id, "' is not registered.", call. = FALSE)
  }
  # the folder is not touched but for what tflplanner kept, put in it
  # (.tflplanner/; a folder out of reach: in the home): register_study()
  # takes it back
  why <- .keep_store(study_id, st$path %||% "", home)
  if (length(why)) {
    stop("Study '", study_id, "' stays registered: its saved state, history and draft could not be ",
         "copied to ", paste(why, collapse = "; to "), call. = FALSE)
  }
  unlink(.store_dir(study_id, home), recursive = TRUE)
  if (identical(tflplanner_config(home)$last_study, study_id)) {
    .set_config("last_study", NULL, home)
  }
  invisible(study_id)
}

#' @rdname create_study
#' @export
list_studies <- function(home = tflplanner_home()) {
  .move_old_stores(home)
  ids <- basename(list.dirs(file.path(home, "state"), recursive = FALSE))
  # (each study's row from its summary, not its whole state, and its
  # version from its study.yml's head: .study_summary(), .study_is_old())
  rows <- lapply(ids, function(id) {
    st <- tryCatch(.study_summary(id, home), error = function(e) NULL)
    if (is.null(st)) return(NULL)
    v <- function(k) as.character(st$meta[[k]] %||% NA_character_)
    hd <- .study_yml_head(st$path)
    data.frame(study_id = id, title = v("title"),
               short_title = v("short_title"), compound = v("compound"),
               phase = v("phase"), saved = as.character(st$saved %||% NA),
               path = st$path, folder = dir.exists(st$path),
               description = v("description"),
               reports = as.integer(st$reports %||% 0L),
               analyses = as.integer(st$analyses %||% 0L),
               saved_with = if (is.na(hd$tflplanner)) as.character(st$tflplanner %||% NA) else hd$tflplanner,
               old = .study_is_old(st, hd),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, c(list(data.frame(
    study_id = character(), title = character(),
    short_title = character(), compound = character(),
    phase = character(), saved = character(), path = character(),
    folder = logical(), description = character(), reports = integer(),
    analyses = integer(), saved_with = character(), old = logical())), rows))
  rownames(out) <- NULL
  out
}
