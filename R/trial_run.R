# The trial run ("Trial run"): what is behind the screen's button.
#
# The report builder's one button makes the preview, then runs the report's
# own program in the background, on the study as it is on the screen
# (unsaved changes included), so that the RTF, the R program, the ARD and the
# log are there some seconds later.  The screen knows four functions only:
#
#   .trial_start(study, id, ard, ard_id)  start (ends this session's older run)
#   .trial_state(study, id)          what there is: state, made, started ...
#   .trial_changed(study, id)        is the RTF out of date for the screen
#   .trial_files(study, id, what, run)  the files for a download
#
# What is behind them is a small copy of the study, made the way an official
# run's batch folder is (inst/batch/runner.R): the study folder's
# `trial/[<user>/]<id>/<n>/` holds the program texts made from the screen's
# planner, the study's own code as on file, and a run_paths.R that points the
# study's setup at the study's data (read in place, never written).  The
# study's setup and layout are the study's own: the program runs with that
# folder as its working directory, so its relative `output/` and `logs/` are
# there.  Nothing outside trial/ is written.
#
# A start works in a new folder beside the last one (`<n>`); `latest` says
# which finished folder is the latest.  A report's older folders are taken
# away when that is possible (an RTF open in Word cannot be deleted; it goes
# at the next start or when the study is opened).  A failed or killed run
# leaves the last good RTF as it is, with the error beside it.
#
# Not here: the ARD's record, taking output/ away; the screen: R/srv_trial.R.

# ---- names and folders ------------------------------------------------------

# the registry of this R process: session key -> its runs, one a report (by
# the report's trial folder)
.trial_reg <- new.env()
# an error before a run started, per report (memory only): what the screen asks
.trial_failed <- new.env()
# the study's files as looked at: path -> their print
.trial_seen <- new.env()

.trial_safe <- function(x) gsub("[^A-Za-z0-9._-]", "_", x)

# the user of a server (a name for a folder, short: Windows paths are), or NULL
.trial_user <- function() {
  u <- getOption("tflplanner.trial_user")
  if (is.null(u)) {
    s <- shiny::getDefaultReactiveDomain()
    u <- if (!is.null(s)) s$user
  }
  if (is.null(u) || !nzchar(u)) return(NULL)
  substr(.trial_safe(u), 1L, 20L)
}

# this session's key: the shiny session's, else one for this R
.trial_key <- function() {
  s <- shiny::getDefaultReactiveDomain()
  if (is.null(s)) "local" else s$token %||% "local"
}

.trial_base <- function(study) {
  do.call(file.path, as.list(c(study$path, "trial", .trial_user())))
}
.trial_rd <- function(study, id) file.path(.trial_base(study), .trial_safe(id))
.trial_tag <- function(study, id) paste(normalizePath(.trial_rd(study, id), "/", mustWork = FALSE))

.trial_numbers <- function(rd) {
  d <- list.files(rd, "^[0-9]+$")
  d <- d[dir.exists(file.path(rd, d))]
  sort(as.integer(d))
}

.trial_latest <- function(rd) {
  f <- file.path(rd, "latest")
  if (!file.exists(f)) return(NA_integer_)
  x <- readLines(f, n = 1L, warn = FALSE)
  # (nine digits at most: an integer)
  if (length(x) != 1L || !grepl("^[0-9]{1,9}$", x) || !dir.exists(file.path(rd, x))) NA_integer_ else as.integer(x)
}

.trial_dcf <- function(f) {
  if (!file.exists(f)) return(NULL)
  # (a record that cannot be read -- cut off by a full disk or a killed R --
  # counts as none: its run is shown as not there)
  # safe: a record that cannot be read names no run, shown as not there
  tryCatch(as.list(read.dcf(f)[1L, ]), error = function(e) NULL)
}

.trial_put_dcf <- function(x, f) {
  x <- lapply(x, function(v) gsub("[\r\n]+", " ", as.character(v)[1L]))
  tmp <- paste0(f, ".tmp")
  write.dcf(as.data.frame(x, stringsAsFactors = FALSE, check.names = FALSE), tmp, useBytes = TRUE)
  file.rename(tmp, f)
}

.trial_time <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S")

# Is the folder's run still going -- this session's or another one's on the
# same study?  Waiting: the R that is to start it lives; running: its process
.trial_busy <- function(dir) {
  if (file.exists(file.path(dir, "end.dcf"))) return(FALSE)
  st <- .trial_dcf(file.path(dir, "start.dcf"))
  if (is.null(st)) return(FALSE)
  if (identical(st$state, "waiting")) return(.trial_alive(st$owner %||% "", st$owner_created %||% ""))
  .trial_alive(st$pid, st$created)
}

# Take away the report's folders that are not `keep`, when that can be done
# (one held open, an RTF in Word, stays; so does one whose run is going)
.trial_tidy <- function(rd, keep = integer()) {
  for (n in setdiff(.trial_numbers(rd), keep)) {
    if (.trial_busy(file.path(rd, n))) next
    unlink(file.path(rd, n), recursive = TRUE, force = TRUE)
  }
  invisible()
}

# ---- what a run was made from -----------------------------------------------

.trial_obj_md5 <- function(x) .md5_raw(serialize(x, NULL, xdr = FALSE, version = 3)[-seq_len(.ser_head())])

# The definition's print: answered from the screen's planner alone (the
# page included), so an edit is answered at once
.trial_print <- function(study, id) {
  p <- study$planner
  # (the program's key is of the objects; .preview_print() has the report's own
  # object, the study's and the data files)
  list(def = .with_study_context(study$path, .trial_obj_md5(list(.program_def_md5(p, id),
                                                                .preview_print(study, id)))),
       # safe: only hashed, to see whether the screen has changed
       setup = .trial_obj_md5(list(p$setup, study$meta[.study_fields()])),  # (not the time of a save)
       series = .trial_obj_md5(p$series_edits),
       pkgs = paste(vapply(c("tflspec", "tflplanner", "rtfreporter"), function(k) {
         if (requireNamespace(k, quietly = TRUE)) as.character(utils::packageVersion(k)) else "-"
       }, ""), collapse = " "))
}

# The print of the files a run reads from the study (its data, its own code):
# looked at when a run ends and when the study is opened
.trial_files_print <- function(study) {
  root <- study$path
  fs <- unlist(lapply(c("data", file.path("programs", "ard", "functions")), function(d) {
    if (dir.exists(file.path(root, d))) file.path(d, list.files(file.path(root, d), recursive = TRUE))
  }), use.names = FALSE)
  fs <- c(fs, file.path("programs", c("company_setup.R", "study_user.R"))[
    file.exists(file.path(root, "programs", c("company_setup.R", "study_user.R")))])
  fs <- sort(fs)
  info <- file.info(file.path(root, fs))
  .trial_obj_md5(paste(fs, info$size, format(info$mtime, "%Y%m%d%H%M%OS3")))
}

.trial_look <- function(study) {
  x <- .trial_files_print(study)
  assign(normalizePath(study$path, "/", mustWork = FALSE), x, envir = .trial_seen)
  x
}

# ---- the limit on R processes, for all ---------------------------------------

.trial_max <- function() as.integer(getOption("tflplanner.trial_max", 2L))
.trial_slot_dir <- function(home = tflplanner_home()) file.path(home, "trial_slots")

# a process of ours that is still going: its pid, and the same process (the
# create time); a zombie (ended, not yet collected) is gone
.trial_alive <- function(pid, created) {
  # (an empty or cut record names no process)
  if (!grepl("^[0-9]{1,9}$", pid) || !grepl("^[0-9]+([.][0-9]+)?$", created)) return(FALSE)
  if (!.run_alive(list(pid = pid, created = created))) return(FALSE)
  # (NA: it ended between the two looks, or the system won't say)
  # safe: NA: the process ended between two looks
  st <- tryCatch(ps::ps_status(ps::ps_handle(as.integer(pid))), error = function(e) NA_character_)
  !isTRUE(st %in% c("zombie", "dead"))
}

# the places taken: a record per running process; one whose process ended
# without a word is taken away here, and holds no place
.trial_slots <- function(home = tflplanner_home()) {
  fs <- list.files(.trial_slot_dir(home), "[.]dcf$", full.names = TRUE)
  n <- 0L
  for (f in fs) {
    r <- .trial_dcf(f)
    if (!is.null(r) && .trial_alive(r$pid, r$created)) n <- n + 1L else unlink(f)
  }
  n
}

.trial_slot_put <- function(pid, created, home = tflplanner_home()) {
  dir.create(.trial_slot_dir(home), recursive = TRUE, showWarnings = FALSE)
  .trial_put_dcf(list(pid = pid, created = format(created, digits = 15)),
                 file.path(.trial_slot_dir(home), paste0(pid, ".dcf")))
}

# The places' lock: counting them and taking one is one step, over every R
# that uses this computer's places.  A folder, made in one step; NULL when
# another R holds it (a waiting run is looked at again shortly), one left by
# an R that ended (older than `old` seconds) is taken over.  Else the function
# that lets it go.
.trial_slot_lock <- function(home = tflplanner_home(), old = 60) {
  dir.create(.trial_slot_dir(home), recursive = TRUE, showWarnings = FALSE)
  lock <- file.path(.trial_slot_dir(home), ".lock")
  if (!dir.create(lock, showWarnings = FALSE)) {
    age <- difftime(.ai_decisions_now(dirname(lock)), file.mtime(lock), units = "secs")
    if (!is.na(age) && age > old) unlink(lock, recursive = TRUE)
    if (!dir.create(lock, showWarnings = FALSE)) return(NULL)
  }
  function() unlink(lock, recursive = TRUE)
}

.trial_slot_drop <- function(pid, home = tflplanner_home()) {
  unlink(file.path(.trial_slot_dir(home), paste0(pid, ".dcf")))
}

# ---- the program texts and the folder ----------------------------------------

# The files of the study's programs/ a trial copies as they are on file: not
# the generated ones (those a trial needs, fig_setup.R among them, are made
# from the screen's planner), no dot names, no editor files
.trial_programs_walk <- function(root) {
  d <- file.path(root, "programs")
  if (!dir.exists(d)) return(character())
  f <- file.path("programs", list.files(d, recursive = TRUE, all.files = TRUE))
  f <- f[!grepl("(^|/)[.]", f) & !grepl("(~|[.]tmp)$", f) & !grepl("(^|/)~[$]", f)]
  top <- grepl("^programs/[^/]+$", f)
  f[!grepl("^programs/(tfl|ard)/[^/]+[.][Rr]$", f) &
      !(top & grepl("(^|/)(batch|autoexec_[a-z]+|study_setup|study_helpers)[.]R$", f))]
}

.trial_series_walk <- function(root) {
  d <- file.path(root, "spec", "series")
  if (!dir.exists(d)) return(character())
  f <- file.path("spec", "series", list.files(d, recursive = TRUE, all.files = TRUE))
  f[!grepl("(^|/)[.]", f) & !grepl("(~|[.]tmp)$", f)]
}

# The study's own text of the report's ARD source -- the reports whose ARD
# program the run makes
.trial_reads <- function(p, id) {
  r <- .batch_reads_one(p, id)$reads
  unique(r[!is.na(r)])
}

# The population each analysis of an ARD program is tagged with: its
# tag_ard() calls read (the analysis id, `population =`, the ids of a stack's
# `analyses =`), a named character vector; NA for one with no population
.trial_populations <- function(code) {
  # (a program that does not parse: no tags here; its error is the run's)
  # safe: the program the writer made, parsed to read its tags; nothing is run
  ex <- tryCatch(parse(text = paste(code, collapse = "\n"), keep.source = FALSE),
                 error = function(e) NULL)
  out <- character()
  walk <- function(e) {
    if (!is.call(e)) return(invisible())
    if (identical(e[[1L]], quote(tag_ard))) {
      a <- as.list(e)[-1L]
      nm <- names(a) %||% rep("", length(a))
      lit <- Filter(is.character, a[!nzchar(nm)])
      pop <- if ("population" %in% nm && is.character(a[["population"]])) a[["population"]] else NA_character_
      own <- if ("analyses" %in% nm && is.call(a[["analyses"]])) names(as.list(a[["analyses"]])[-1L])
      ids <- c(if (length(lit)) lit[[1L]], own)
      for (i in ids[nzchar(ids)]) out[i] <<- pop
    }
    for (x in as.list(e)) walk(x)
    invisible()
  }
  for (e in ex) walk(e)
  out
}

# The ARD given by the preview as the run's own file has it: output_id first
# and population_id after analysis_id (the preview's has neither; the report
# program drops both).  `pops`: .trial_populations() of the report's ARD
# program, the population each analysis's rows are tagged with
.trial_ard_file <- function(ard, id, pops = character()) {
  ard$output_id <- NULL
  ard$population_id <- NULL
  pop <- if ("analysis_id" %in% names(ard)) unname(pops[as.character(ard$analysis_id)]) else NULL
  if (is.null(pop) || length(pop) != nrow(ard)) pop <- rep(NA_character_, nrow(ard))
  ard <- dplyr::mutate(ard, output_id = id, population_id = pop, .before = 1L)
  if ("analysis_id" %in% names(ard)) ard <- dplyr::relocate(ard, "population_id", .after = "analysis_id")
  ard
}

# The study's spec as a trial is made from when the series card has unsaved
# values: a temporary mirror of the study's spec/ with the planner's own
# spec texts (its unsaved page and argument edits) and the card's values
# written in, read as a spec (R/programs.R .code_spec() takes it in place of
# the planner's while it is set).  The study's own files are not written.
# Returns the function that puts things back.  Nothing to do without unsaved
# series values.
.trial_series_edited <- function(root, p) {
  if (!length(p$series_edits)) return(function() invisible())
  tmp <- tempfile("trial-series-")
  mir <- file.path(tmp, "mirror")
  dir.create(file.path(mir, "spec"), recursive = TRUE)
  file.copy(list.files(file.path(root, "spec"), full.names = TRUE), file.path(mir, "spec"), recursive = TRUE)
  if (file.exists(file.path(root, "study.yml"))) file.copy(file.path(root, "study.yml"), mir)
  for (r in names(p$spec$text)) {
    if (!identical(.spec_part(r)$kind, "series")) {
      dir.create(dirname(file.path(mir, r)), recursive = TRUE, showWarnings = FALSE)
      writeLines(p$spec$text[[r]], file.path(mir, r), useBytes = FALSE)
    }
  }
  back <- function() {
    .series_override$root <- NULL
    .series_override$spec <- NULL
    .trial_forget_programs()
    unlink(tmp, recursive = TRUE, force = TRUE)
    invisible()
  }
  # (a stop below leaves no other session reading the mirror)
  ok <- FALSE
  on.exit(if (!ok) back())
  .series_save_edits(mir, p$series_edits)
  .series_override$root <- file.path(mir, "spec", "series")
  .series_override$spec <- .spec_load(mir)
  .trial_forget_programs()
  ok <- TRUE
  back
}

# the programs and specs made in memory: not those of the series as they were
.trial_forget_programs <- function() {
  .code_spec_cache$key <- NULL
  rm(list = ls(.program_cache, all.names = TRUE), envir = .program_cache)
}

# The path to refuse: Windows' 260 characters, said before R fails in the middle
.trial_path_check <- function(run, rel) {
  lim <- getOption("tflplanner.trial_path_max", if (.Platform$OS.type == "windows") 250L else Inf)
  if (!is.finite(lim) || !length(rel)) return(invisible())
  longest <- max(nchar(file.path(run, rel)))
  if (longest > lim) {
    stop("The trial run is not started: its folder's path would be ", longest,
         " characters long (Windows allows about 260). Move the study to a ",
         "folder with a shorter path.", call. = FALSE)
  }
  invisible()
}

# The program that runs the programs of a trial, one in its own R as an
# official run does (inst/batch/runner.R, .batch_run()), and writes end.dcf
.trial_driver <- function(progs, rtf) {
  c("# the trial run's runner: each program in its own R, as an official run does",
    sprintf("progs <- c(%s)", paste(encodeString(progs, quote = "\""), collapse = ", ")),
    sprintf("rtf <- %s", encodeString(rtf, quote = "\"")),
    "flags <- c(\"--no-init-file\", \"--no-environ\")",
    "rscript <- file.path(R.home(\"bin\"), \"Rscript\")",
    "first_error <- function(log, err) {",
    "  lines <- if (file.exists(log)) readLines(log, warn = FALSE) else character()",
    "  i <- match(\"Errors:\", lines)",
    "  if (!is.na(i)) {",
    "    e <- trimws(lines[-seq_len(i)][startsWith(lines[-seq_len(i)], \"\\t\")])",
    "    e <- e[nzchar(e)]",
    "    if (length(e)) return(e[1L])",
    "  }",
    "  e <- c(lines, if (file.exists(err)) readLines(err, warn = FALSE))",
    "  e <- grep(\"^(Error|\\u30a8\\u30e9\\u30fc)\", e, value = TRUE)",
    "  if (length(e)) e[length(e)] else \"\"",
    "}",
    "res <- c(state = \"done\", message = \"\", log = \"\", step = \"\")",
    "for (prog in progs) {",
    "  unlink(\"step.txt\")",
    "  part <- if (grepl(\"^programs/ard/\", prog)) \"ard\" else \"tfl\"",
    "  log_dir <- file.path(\"logs\", part)",
    "  dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)",
    "  log <- file.path(log_dir, sub(\"[.][Rr]$\", \".log\", basename(prog)))",
    "  err <- sub(\"[.]log$\", \".err\", log)",
    "  rc <- if (!file.exists(prog)) {",
    "    cat(\"no program\", prog, \"\\n\", file = err)",
    "    1L",
    "  } else if (requireNamespace(\"logrx\", quietly = TRUE)) {",
    "    expr <- sprintf(\"logrx::axecute('%s', log_name = '%s', log_path = '%s')\", prog, basename(log), log_dir)",
    "    system2(rscript, c(flags, \"-e\", shQuote(expr)), stdout = FALSE, stderr = err)",
    "  } else {",
    "    system2(file.path(R.home(\"bin\"), \"R\"), c(\"CMD\", \"BATCH\", \"--no-save\", \"--no-restore\", flags, \"--quiet\", shQuote(prog), shQuote(log)))",
    "  }",
    "  if (!identical(rc, 0L)) {",
    "    m <- first_error(log, err)",
    "    if (!nzchar(m)) m <- if (!file.exists(prog)) paste(\"No program\", prog) else paste(\"The program\", basename(prog), \"stopped (status\", rc, \")\")",
    "    step <- if (file.exists(\"step.txt\")) readLines(\"step.txt\", warn = FALSE) else \"\"",
    "    res <- c(state = \"error\", message = m, log = log, step = paste(step, collapse = \"\"))",
    "    break",
    "  }",
    "  if (file.exists(err) && !file.size(err)) unlink(err)",
    "  res[\"log\"] <- log",
    "}",
    "if (res[[\"state\"]] == \"done\" && !file.exists(rtf)) {",
    "  res[c(\"state\", \"message\")] <- c(\"error\", paste(\"The program made no RTF:\", rtf))",
    "}",
    "x <- data.frame(state = res[[\"state\"]], message = gsub(\"[\\r\\n]+\", \" \", res[[\"message\"]]),",
    "                made = format(Sys.time(), \"%Y-%m-%d %H:%M:%S\"), log = res[[\"log\"]], step = res[[\"step\"]])",
    "write.dcf(x, \"end.dcf.tmp\", useBytes = TRUE)",
    "file.rename(\"end.dcf.tmp\", \"end.dcf\")")
}

# The trial's own copy of a program, saying in step.txt which part it has
# reached: a line before each part whose step of the builder is certain, and
# one that takes the word back before a part where it is not (the page's part
# makes the table's content too, when the RTF is written)
.trial_marks <- function(text) {
  x <- unlist(strsplit(paste(text, collapse = "\n"), "\n", fixed = TRUE))
  step <- rep(NA_character_, length(x))
  step[grepl("^(# ---- |doc <- rtf_document\\()", x)] <- ""
  step[grepl("^# ---- data( ----|: the listing)", x)] <- "data"
  step[grepl("^# ---- analyses ----", x)] <- "analysis"
  step[grepl("^(# ---- plot |lst <- listing_spec\\(|# the table, as )", x)] <- "content"
  mark <- ifelse(is.na(step), "", sprintf("writeLines(\"%s\", \"step.txt\")\n", step))
  paste(paste0(mark, x), collapse = "\n")
}

# ---- start ---------------------------------------------------------------------

# `ard`: the preview's ARD of report `ard_id` (a figure may print a table's
# numbers); NULL: the ARD programs run
.trial_start <- function(study, id, ard = NULL, ard_id = id, made = NULL, stamp = NULL) {
  key <- .trial_key()
  tag <- .trial_tag(study, id)
  rm(list = intersect(tag, ls(.trial_failed, all.names = TRUE)), envir = .trial_failed)
  tryCatch(.trial_begin(study, id, ard, ard_id, key, made, stamp), error = function(e) {
    msg <- trimws(strsplit(conditionMessage(e), "\n", fixed = TRUE)[[1L]][1L])
    assign(tag, list(message = msg, since = .trial_time()), envir = .trial_failed)
  })
  invisible(.trial_state(study, id))
}

# The planner a trial is made from: with the study's fields on the screen, as a
# save takes them in (nothing is written to the study)
.trial_planner <- function(study) .spec_put_study(study$planner, study$meta[.study_fields()])

# What a trial takes from the study's definition: the programs' texts and what
# goes with them.  It takes seconds, so the screen's press has it made in an R
# of its own (.trial_texts_start(), R/trial_texts.R); `given`: the preview's
# ARD of report `ard_id` is there, its program is not run
.trial_made <- function(study, id, given, ard_id) {
  p <- .trial_planner(study)
  # safe: only asks whether the report is listed
  if (!id %in% output_ids(p)) stop("The report ", id, " is not in the study.", call. = FALSE)
  root <- study$path
  # the texts, made from the screen's planner in the study's code context; the
  # series card's unsaved values are in the series the texts are made from
  done <- .trial_series_edited(root, p)
  on.exit(done(), add = TRUE)
  made <- .with_study_context(root, {
    reads <- .trial_reads(p, id)
    need <- if (given) setdiff(reads, ard_id) else reads
    ards <- list()
    # (an ARD given: its own program is made too, for the populations it
    # tags with; it is not run)
    a <- .save_ard(p, root, ids = union(need, intersect(reads, ard_id)), look = function(code, f) {
      ards[[basename(f)]] <<- code
      invisible()
    })
    if (length(need) && !is.null(attr(a, "problem")) && is.null(attr(a, "spec"))) {
      stop("The ARD definition does not hold: ", attr(a, "problem"), call. = FALSE)
    }
    si <- .study_setup_inputs(p, spec = attr(a, "spec"))
    report <- program_code(p, id)
    list(report = report,
         ards = ards[intersect(names(ards), vapply(need, .ard_prog_name, ""))],
         pops = .trial_populations(ards[[.ard_prog_name(ard_id)]]),
         setup = study_setup_code(study$meta, study = si$study, ard = si$ard, setup = si$setup),
         helpers = study_helpers_code(),
         # (the figures' setup, with this report's packages alone)
         fig_setup = if (.sources_fig_setup(report)) stats::setNames(list(.fig_setup_code(p, id)), .fig_setup_path()))
  })
  own <- Filter(function(r) !identical(.spec_part(r)$kind, "series"), names(p$spec$text))
  c(made, list(info = report_info(p, id), own_text = p$spec$text[own],
               series_edits = p$series_edits))
}

# The study's files a trial copies as they are on file
.trial_copies <- function(root) {
  c(.trial_programs_walk(root), .trial_series_walk(root),
    if (file.exists(file.path(root, "study.yml"))) "study.yml")
}

# A study as it was at the press: what the run says it was made from
# (.trial_changed()), and its files the run is to copy, by their content --
# taken at the press, as the run is put together seconds later
.trial_stamp <- function(study, id) {
  list(print = .trial_print(study, id), files = .trial_look(study),
       copied = .trial_copied(study$path))
}
.trial_copied <- function(root) {
  f <- .trial_copies(root)
  stats::setNames(unname(tools::md5sum(file.path(root, f))), f)
}

# `made`: a function giving .trial_made()'s list (NULL: made here); `stamp`:
# the study as it was at the press (.trial_stamp(); NULL: as it is now)
.trial_begin <- function(study, id, ard, ard_id, key, made = NULL, stamp = NULL) {
  .check_spec_read(study)
  root <- study$path
  rd <- .trial_rd(study, id)
  dir.create(rd, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(rd)) stop("The folder ", rd, " cannot be made.", call. = FALSE)
  # an older run of this report ends (its folder goes when it can); another
  # report's goes on
  tag <- .trial_tag(study, id)
  .trial_end(key, tag)
  # (git, if the study is in it, leaves the trial's files alone: a file of
  # trial/ itself, the study's own .gitignore is not touched)
  if (!file.exists(file.path(root, "trial", ".gitignore"))) {
    writeLines("*", file.path(root, "trial", ".gitignore"))
  }
  # (a run that has just finished is the latest before the older ones go)
  .trial_settle(rd, key)
  .trial_tidy(rd, keep = .trial_latest(rd))
  n <- max(c(.trial_numbers(rd), .trial_latest(rd), 0L), na.rm = TRUE) + 1L
  run <- file.path(rd, n)
  made <- if (is.null(made)) .trial_made(study, id, !is.null(ard), ard_id) else made()
  if (!is.null(stamp) && !identical(stamp$copied, .trial_copied(root))) {
    stop("The study's files changed while the RTF was being made ready: press Trial run again.",
         call. = FALSE)
  }
  info <- made$info
  prog <- file.path("programs", "tfl", info$program)
  texts <- c(stats::setNames(list(made$report), prog),
             stats::setNames(made$ards, file.path("programs", "ard", names(made$ards))),
             list("programs/study_setup.R" = made$setup,
                  "programs/study_helpers.R" = made$helpers),
             made$fig_setup)
  copy <- .trial_copies(root)
  # input/: only what the programs read (an imported ARD)
  inp <- if (dir.exists(file.path(root, "input"))) file.path("input", list.files(file.path(root, "input"), recursive = TRUE)) else character()
  if (length(inp)) {
    all_text <- paste(unlist(texts), collapse = "\n")
    inp <- inp[vapply(inp, function(f) grepl(basename(f), all_text, fixed = TRUE), NA)]
  }
  copy <- unique(c(copy, inp))
  rtf <- info$file
  ard_rds <- file.path(.trial_layout("ard"), "report", paste0(ard_id, ".rds"))
  prog_ards <- file.path("programs", "ard", names(made$ards))
  logs <- file.path("logs", c("tfl", rep("ard", length(prog_ards))),
                    c(sub("[.][Rr]$", ".log", basename(prog)), sub("[.][Rr]$", ".log", names(made$ards))))
  .trial_path_check(run, c(names(texts), copy, rtf, ard_rds, logs, "end.dcf.tmp"))
  # (the study as on file is never written: everything below is in `run`)
  if (!dir.create(run, showWarnings = FALSE)) stop("The folder ", run, " cannot be made.", call. = FALSE)
  ok <- FALSE
  on.exit(if (!ok) unlink(run, recursive = TRUE, force = TRUE), add = TRUE)
  # (said at once, with the R that is to run it: another session's tidying
  # leaves the folder alone)
  owner <- list(owner = Sys.getpid(), owner_created = format(.proc_created(Sys.getpid()), digits = 15))
  .trial_put_dcf(c(list(state = "waiting", started = .trial_time()), owner),
                 file.path(run, "start.dcf"))
  for (f in copy) {
    dir.create(file.path(run, dirname(f)), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(file.path(root, f), file.path(run, f), copy.date = TRUE)) {
      stop("The file ", f, " could not be copied into the trial's folder.", call. = FALSE)
    }
  }
  # study.yml and the study's spec files as the object has them, over the
  # copies (the series: copied above, the card's values written below)
  own <- names(made$own_text)
  .trial_path_check(run, own)
  texts <- c(texts[setdiff(names(texts), own)], made$own_text)
  for (f in c(prog, prog_ards)) texts[[f]] <- .trial_marks(texts[[f]])
  for (f in names(texts)) {
    dir.create(file.path(run, dirname(f)), recursive = TRUE, showWarnings = FALSE)
    writeLines(texts[[f]], file.path(run, f), useBytes = FALSE)
  }
  # the series card's unsaved values go into the trial's own copy of the series
  if (length(made$series_edits)) .series_save_edits(run, made$series_edits)
  # the data are read where they are (run_paths.R, as an official run's)
  rootn <- normalizePath(root, "/", mustWork = FALSE)
  writeLines(c(sprintf(".tfl_data_root <- %s", encodeString(rootn, quote = "\"")),
               sprintf(".tfl_study_root <- %s", encodeString(rootn, quote = "\""))),
             file.path(run, "run_paths.R"))
  if (!is.null(ard)) {
    dir.create(file.path(run, dirname(ard_rds)), recursive = TRUE, showWarnings = FALSE)
    saveRDS(.trial_ard_file(ard, ard_id, made$pops), file.path(run, ard_rds))
  }
  writeLines(.trial_driver(c(prog_ards, prog), rtf), file.path(run, "go.R"))
  pr <- stamp$print %||% .trial_print(study, id)
  .trial_put_dcf(c(list(state = "waiting", started = .trial_time(), id = id, prog = prog,
                        rtf = rtf, pid = "", created = "",
                        files = stamp$files %||% .trial_look(study)), owner, pr),
                 file.path(run, "start.dcf"))
  ok <- TRUE
  .trial_run_put(key, tag, list(dir = run, id = id, px = NULL, waiting = TRUE))
  s <- shiny::getDefaultReactiveDomain()
  if (!is.null(s) && !isTRUE(.trial_reg[[paste0(key, ".hooked")]])) {
    assign(paste0(key, ".hooked"), TRUE, envir = .trial_reg)
    s$onSessionEnded(function() .trial_end(key))
  }
  .trial_pump(key)
  invisible(run)
}

.trial_layout <- function(k) study_layout()[[k]]

# the session's runs, and one put in or (NULL) taken out
.trial_runs <- function(key = .trial_key()) .trial_reg[[key]] %||% list()
.trial_run_put <- function(key, tag, e) {
  x <- .trial_runs(key)
  x[[tag]] <- e
  if (length(x)) assign(key, x, envir = .trial_reg) else
    rm(list = intersect(key, ls(.trial_reg, all.names = TRUE)), envir = .trial_reg)
}
.trial_waiting <- function(key = .trial_key()) {
  any(vapply(.trial_runs(key), function(e) isTRUE(e$waiting), NA))
}

# Start the session's waiting runs while a place is free
.trial_pump <- function(key = .trial_key()) {
  for (tag in names(.trial_runs(key))) .trial_pump_run(key, tag)
  invisible()
}

.trial_pump_run <- function(key, tag) {
  e <- .trial_runs(key)[[tag]]
  if (!is.null(e$px)) {
    # (a run that ended: its place is free)
    if (!e$px$is_alive()) {
      .trial_slot_drop(e$px$get_pid())
      e$px <- NULL
      .trial_run_put(key, tag, e)
    }
    return(invisible())
  }
  if (!isTRUE(e$waiting)) return(invisible())
  free <- .trial_slot_lock()
  if (is.null(free)) return(invisible())
  on.exit(free())
  if (.trial_slots() >= .trial_max()) return(invisible())
  px <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    # the same R as an official run's (run_batch()): neither .Rprofile nor
    # .Renviron, the library paths this R's
    c("--no-init-file", "--no-environ", "go.R"),
    wd = e$dir, stdout = file.path(e$dir, "run.out"), stderr = file.path(e$dir, "run.err"),
    env = .child_r_env(site_libs = TRUE),
    cleanup = TRUE, cleanup_tree = TRUE)
  pid <- px$get_pid()
  created <- .proc_created(pid)
  .trial_slot_put(pid, created)
  f <- file.path(e$dir, "start.dcf")
  st <- .trial_dcf(f)
  st$state <- "running"
  st$pid <- pid
  st$created <- format(created, digits = 15)
  st$since <- .trial_time()
  .trial_put_dcf(st, f)
  e$px <- px
  e$waiting <- FALSE
  .trial_run_put(key, tag, e)
  invisible()
}

# End the session's runs, or one report's (`tag`): the process, its place,
# its folder when it can go
.trial_end <- function(key = .trial_key(), tag = NULL) {
  for (g in tag %||% names(.trial_runs(key))) {
    e <- .trial_runs(key)[[g]]
    if (is.null(e)) next
    if (!is.null(e$px)) {
      pid <- e$px$get_pid()
      # (an error here: the process has ended already)
      # safe: the process has ended already
      try(e$px$kill_tree(), silent = TRUE)
      .trial_slot_drop(pid)
    }
    # (a finished folder stays: it may be the latest RTF)
    if (!file.exists(file.path(e$dir, "end.dcf"))) {
      unlink(e$dir, recursive = TRUE, force = TRUE)
    }
    .trial_run_put(key, g, NULL)
  }
  invisible()
}

# ---- state ----------------------------------------------------------------------

# One folder of a report as it is: state "waiting", "running", "done" or "error"
.trial_info <- function(rd, n, live) {
  dir <- file.path(rd, n)
  st <- .trial_dcf(file.path(dir, "start.dcf"))
  if (is.null(st)) return(NULL)
  end <- .trial_dcf(file.path(dir, "end.dcf"))
  out <- list(n = n, dir = dir, started = st$started, since = st$since %||% NA_character_,
              made = NA_character_, message = "", rtf = NA_character_, log = NA_character_,
              state = st$state, st = st, step = "")
  if (!is.null(end)) {
    out$state <- end$state
    out$message <- end$message %||% ""
    out$step <- end$step %||% ""
    out$made <- end$made
    out$log <- if (nzchar(end$log %||% "")) file.path(dir, end$log) else NA_character_
    r <- file.path(dir, st$rtf)
    out$rtf <- if (identical(end$state, "done") && file.exists(r)) r else NA_character_
  } else if (identical(st$state, "waiting")) {
    if (!isTRUE(live) && !.trial_busy(dir)) {
      out$state <- "error"
      out$message <- "The run was not started."
    }
  } else if (!.trial_alive(st$pid, st$created)) {
    # (it may have written its end and gone since end.dcf was read)
    # (one that cannot be read counts as none, .trial_dcf(): not asked again)
    if (!is.null(.trial_dcf(file.path(dir, "end.dcf")))) return(.trial_info(rd, n, live))
    out$state <- "error"
    out$message <- "The run was stopped before it finished."
  }
  out
}

.trial_state_none <- function() {
  list(state = "none", made = NA_character_, started = NA_character_, rtf = NA_character_,
       log = NA_character_, message = "", since = NA_character_, step = "")
}

# The report's folders settled: the newest finished one is the latest, the
# ones before it go when they can
.trial_settle <- function(rd, key) {
  nums <- .trial_numbers(rd)
  if (!length(nums)) return(invisible(FALSE))
  lat <- .trial_latest(rd)
  moved <- FALSE
  for (n in rev(nums)) {
    if (!is.na(lat) && n <= lat) break
    i <- .trial_info(rd, n, .trial_is_live(key, rd, n))
    if (!is.null(i) && identical(i$state, "done")) {
      writeLines(as.character(n), file.path(rd, "latest"))
      lat <- n
      moved <- TRUE
      break
    }
  }
  keep <- c(lat, max(nums))
  .trial_tidy(rd, keep = keep[!is.na(keep)])
  invisible(moved)
}

# whether this session has the folder `n` of the report folder `rd` going
.trial_is_live <- function(key, rd, n) {
  e <- .trial_runs(key)[[normalizePath(rd, "/", mustWork = FALSE)]]
  !is.null(e) && identical(basename(e$dir), as.character(n))
}

.trial_state <- function(study, id) {
  key <- .trial_key()
  rd <- .trial_rd(study, id)
  .trial_pump(key)
  none <- .trial_state_none()
  failed <- .trial_failed[[.trial_tag(study, id)]]
  if (!dir.exists(rd)) {
    return(if (is.null(failed)) none else
      utils::modifyList(none, list(state = "error", message = failed$message, since = failed$since)))
  }
  if (.trial_settle(rd, key)) .trial_look(study)
  nums <- .trial_numbers(rd)
  lat <- .trial_latest(rd)
  good <- if (!is.na(lat)) .trial_info(rd, lat, FALSE)
  newest <- if (length(nums)) max(nums)
  cur <- if (!is.null(newest) && (is.na(lat) || newest > lat))
    .trial_info(rd, newest, .trial_is_live(key, rd, newest))
  # (it ended since .trial_settle() looked: settled now, else neither the
  # latest nor a run still going would be said -- "no RTF yet" for good)
  if (!is.null(cur) && identical(cur$state, "done") && .trial_settle(rd, key)) {
    .trial_look(study)
    lat <- .trial_latest(rd)
    good <- .trial_info(rd, lat, FALSE)
    cur <- NULL
  }
  out <- if (!is.null(good) && identical(good$state, "done")) {
    list(state = "done", made = good$made, started = good$started, rtf = good$rtf,
         log = good$log, message = "", since = NA_character_)
  } else none
  if (!is.null(cur) && cur$state %in% c("waiting", "running")) {
    out$state <- cur$state
    out$since <- cur$since
    if (is.na(out$since)) out$since <- cur$started
  } else if (!is.null(cur) && identical(cur$state, "error")) {
    out$state <- "error"
    out$message <- cur$message
    out$step <- cur$step %||% ""
    out$since <- cur$started
    if (!is.na(cur$log)) out$log <- cur$log
  } else if (is.null(cur) && !is.null(failed)) {
    out$state <- "error"
    out$message <- failed$message
    out$since <- failed$since
  }
  out
}

# ---- changed ----------------------------------------------------------------------

.trial_changed <- function(study, id) {
  # (NA, not known, when anything stops: the screen says it as changed)
  # safe: NA is 'not known', which the screen says as changed
  tryCatch({
    rd <- .trial_rd(study, id)
    lat <- .trial_latest(rd)
    if (is.na(lat)) return(NA)
    st <- .trial_dcf(file.path(rd, lat, "start.dcf"))
    if (is.null(st)) return(NA)
    now <- .trial_print(study, id)
    for (k in names(now)) {
      if (!identical(as.character(st[[k]]), as.character(now[[k]]))) return(TRUE)
    }
    seen <- .trial_seen[[normalizePath(study$path, "/", mustWork = FALSE)]]
    if (is.null(seen)) seen <- .trial_look(study)
    if (is.null(st$files)) return(NA)
    !identical(st$files, seen)
  }, error = function(e) NA)
}

# ---- files ----------------------------------------------------------------------------

.trial_files <- function(study, id, what = c("rtf", "all"), run = NULL) {
  what <- match.arg(what)
  p <- study$planner
  info <- report_info(p, id)
  if (is.null(run)) {
    rd <- .trial_rd(study, id)
    lat <- .trial_latest(rd)
    if (is.na(lat)) return(character())
    root <- file.path(rd, lat)
    st <- .trial_dcf(file.path(root, "start.dcf"))
    prog <- st$prog %||% file.path("programs", "tfl", info$program)
    rtf <- st$rtf %||% info$file
  } else {
    root <- if (dir.exists(run)) run else file.path(study$path, study_layout()[["runs"]], run)
    prog <- file.path("programs", "tfl", info$program)
    rtf <- info$file
  }
  if (!dir.exists(root)) return(character())
  fs <- file.path(root, rtf)
  if (identical(what, "all")) {
    ardp <- file.path("programs", "ard", .ard_prog_name(id))
    fs <- c(fs, file.path(root, prog), file.path(root, ardp),
            file.path(root, .trial_layout("ard"), "report", paste0(id, c(".rds", ".csv"))),
            file.path(root, "logs", "tfl", sub("[.][Rr]$", ".log", basename(prog))),
            file.path(root, "logs", "ard", sub("[.][Rr]$", ".log", basename(ardp))))
  }
  fs[file.exists(fs)]
}
