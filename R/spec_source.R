# The SPEC is the source (#274): the study folder's definition files --
# spec/ and study.yml -- are what the study is.  The saved state in the home
# is a copy of them with a fingerprint of each file (md5 and size), taken
# when tflplanner last wrote or read them.  Opening a study compares the
# fingerprints with the files: the same, the copy is opened (fast); changed
# outside tflplanner, the changed files are read and, when they read
# without problems, taken in (the copy follows); when they do not, the
# study opens as last saved and cannot be saved until the files are fixed
# (reload_from_spec()) or written back (write_spec()).  A save never writes
# over a file changed outside tflplanner.

# ---------------------------------------------------------- fingerprints

# The definition files tflplanner knows, relative to the study folder (as
# they are now; the record may name others, gone since)
.spec_files <- function(root) {
  if (!identical(.study_format(root), "sheets")) return(.spec_files_yaml(root))
  sp <- study_layout()[["spec"]]
  f <- c(.study_file(), file.path(sp, c(.table_file, .report_file)))
  # the ARD definition: its JSON; an exported workbook only when there is
  # no JSON (then it is the source, as register_study() reads it)
  f <- c(f, if (file.exists(file.path(root, sp, .ard_json)))
    file.path(sp, .ard_json) else file.path(sp, .ard_file))
  f <- c(f, file.path(sp, .lf_file))
  fd <- file.path(root, sp, .fig_design_dir)
  f <- c(f, file.path(sp, .fig_design_dir,
                      sort(list.files(fd, "\\.yml$"))))
  f[file.exists(file.path(root, f))]
}

# Each known file's md5 and size, by its path relative to the study folder
.spec_fingerprints <- function(root) {
  if (is.null(root) || !length(root) || is.na(root) || !dir.exists(root)) {
    return(list())
  }
  f <- .spec_files(root)
  full <- file.path(root, f)
  md5 <- unname(tools::md5sum(full))
  size <- file.size(full)
  stats::setNames(lapply(seq_along(f), function(i)
    list(md5 = md5[[i]], size = size[[i]])), f)
}

# The record against the files now: one row a file, its status same /
# changed / added / removed
.spec_diff <- function(rec, now) {
  rec <- rec %||% list()
  # (a record of the version before tflspec #659 lists spec/codelists.yml,
  # which is no definition file now: its file, there or gone, is no change)
  rec[[file.path(study_layout()[["spec"]], "codelists.yml")]] <- NULL
  files <- union(names(rec), names(now))
  status <- vapply(files, function(f) {
    if (is.null(rec[[f]])) "added" else if (is.null(now[[f]])) "removed" else
      if (identical(as.character(rec[[f]]$md5), as.character(now[[f]]$md5)))
        "same" else "changed"
  }, "", USE.NAMES = FALSE)
  size <- function(x, f) {
    v <- x[[f]]$size
    if (is.null(v)) NA_real_ else as.numeric(v)
  }
  data.frame(file = files, status = status,
             size_was = vapply(files, function(f) size(rec, f), 0, USE.NAMES = FALSE),
             size_now = vapply(files, function(f) size(now, f), 0, USE.NAMES = FALSE),
             stringsAsFactors = FALSE)
}

# Which part of the study a file holds: books (the two workbooks, read
# together), ard, lf, meta, or fig:<output_id>
.spec_part_of <- function(file) {
  b <- basename(file)
  # a file of the YAML spec (spec/*.yml, spec/outputs/):
  # the study is read whole
  yaml <- grepl("\\.ya?ml$", b) & b != .study_file() &
    !grepl(paste0("(^|/)", .fig_design_dir, "/"), file)
  ifelse(yaml, "yaml", ifelse(b == .study_file(), "meta",
    ifelse(b %in% c(.table_file, .report_file), "books",
      ifelse(b %in% c(.ard_json, .ard_file), "ard",
        ifelse(b == .lf_file, "lf",
          paste0("fig:", sub("\\.yml$", "", b)))))))
}

# ---------------------------------------------------------------- reading

# A study's definition read from its files: the parts named (books, ard,
# lf, meta, fig:<id>; "fig" all the designs), over `s` (a study; its
# planner and meta are what a part not read keeps).  Problems -- an error
# or a warning of a reader -- are collected, not thrown: the result has
# `problems` (file, sheet, row, message), and the parts with one are left
# as `s` had them.  An error that is one of tflspec's forms of the SPEC it
# does not read (`tflspec_spec_form`: an old form, a key a file does not
# take) also sets the attribute `old_form` (TRUE).
.read_spec <- function(s, root, parts = c("books", "ard", "lf", "meta", "fig"),
                       books_needed = FALSE) {
  sp <- file.path(root, study_layout()[["spec"]])
  problems <- .spec_problems()
  old_form <- FALSE
  p <- s$planner
  meta <- s$meta
  read <- function(file, expr) {
    errs <- character()
    warns <- character()
    out <- withCallingHandlers(
      tryCatch(expr, error = function(e) {
        # (a form of the SPEC tflspec does not read -- an old form, a key a
        # file does not take: every file's, listed at the end, not this one only)
        if (inherits(e, "tflspec_spec_form")) {
          if (isFALSE(old_form)) old_form <<- e
        } else {
          errs <<- c(errs, conditionMessage(e))
        }
        NULL
      }),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      })
    # files read together (the two workbooks): the one a message names
    which_file <- function(msgs) vapply(msgs, function(m) {
      k <- file[vapply(basename(file), grepl, NA, x = m, fixed = TRUE)]
      if (length(k)) return(k[1L])
      if (length(file) > 1L) {
        # the workbook the sheet a message names is in
        sh <- gsub("`", "", regmatches(m, regexpr("`[^`]+`", m)))
        sh <- if (length(sh)) sh else ""
        if (sh %in% report_sheets()) return(file[basename(file) == .report_file][1L])
        if (sh %in% table_sheets()) return(file[basename(file) == .table_file][1L])
      }
      paste(file, collapse = ", ")
    }, "", USE.NAMES = FALSE)
    if (length(warns)) problems <<- rbind(
      problems, .spec_problems(which_file(warns), warns, "warning"))
    if (length(errs)) {
      problems <<- rbind(problems, .spec_problems(which_file(errs), errs))
      return(NULL)
    }
    out
  }
  if (identical(.study_format(root), "sheets")) {
    # a definition in the workbooks of before the YAML spec: converted once
    # by tflspec, then registered
    problems <- rbind(problems, .spec_problems(
      study_layout()[["spec"]],
      paste("The definition is in the workbooks of an earlier tflplanner; convert it",
            "to the YAML spec with tflspec::tfl_convert_sheets_to_yaml(), or import",
            "the workbooks into a study (Import).")))
    attr(s, "problems") <- problems
    return(s)
  }
  if (.has_yaml_spec(root)) {
    # the YAML spec: read whole (small)
    y <- read(.spec_files_yaml(root), .planner_from_yaml(root))
    if (!is.null(y)) {
      p <- .study_spec_keys(y)
      attr(p, "not_converted") <- NULL
    }
  } else if (books_needed) {
    problems <- rbind(problems, .spec_problems(
      file.path(study_layout()[["spec"]], "outputs"), "The definition's files are missing."))
  }
  m <- read(.study_file(), .read_meta(root))
  if (!is.null(m)) {
    if (!identical(m$study_id, s$meta$study_id)) {
      problems <- rbind(problems, .spec_problems(
        .study_file(), sprintf("The study ID is %s, not %s.", m$study_id, s$meta$study_id)))
    } else {
      meta <- m[.study_fields()]
    }
  }
  s$planner <- p
  s$meta <- meta
  if (!isFALSE(old_form)) problems <- rbind(problems, .old_form_problems(old_form, root))
  attr(s, "problems") <- problems
  if (!isFALSE(old_form)) attr(s, "old_form") <- TRUE
  s
}

# The problems of an old form of the SPEC (`e`, tflspec's
# `tflspec_spec_form`: an old form, `tflspec_old_form`, or the keys a file
# does not take, `tflspec_spec_keys`) in the study folder `root`: every
# file's, so that all are changed before the files are read again -- the
# study's files read as the app reads them (.study_spec_read(): a key of
# study.yml it does not take is said when the study opens, not here), then
# each report file on its own.  A row each (the keys a file does not take: a
# row a key), its file the file read (relative to the study folder), else
# the place tflspec names; `e`'s own rows first when no file read shows
# them (a form found elsewhere, or the keys of several files in one stop).
# (tflspec stops at a file's first old form: a file's next one shows when
# it is read again.)
.old_form_problems <- function(e, root) {
  catch <- function(expr) tryCatch({
    suppressMessages(suppressWarnings(force(expr)))
    NULL
  }, tflspec_spec_form = function(x) x, error = function(x) NULL)
  found <- list(list(e = catch(.study_spec_read(root)), file = NULL))
  out_dir <- file.path(root, study_layout()[["spec"]], "outputs")
  for (f in sort(list.files(out_dir, "\\.ya?ml$", recursive = TRUE, full.names = TRUE))) {
    found[[length(found) + 1L]] <- list(e = catch(tflspec::tfl_read_output(f)), file = f)
  }
  found <- Filter(function(z) !is.null(z$e), found)
  rows <- do.call(rbind, c(list(.spec_problems()),
                           lapply(found, function(z) .old_form_row(z$e, root, z$file))))
  own <- .old_form_row(e, root)
  rbind(own[!own$message %in% rows$message, , drop = FALSE], rows)
}

# One form's rows: its file (relative to the study folder `root`; `file`,
# the file read, else the place tflspec names), its message as tflspec
# writes it; the keys a file does not take a row a key (.spec_key_problems())
.old_form_row <- function(e, root, file = NULL) {
  if (inherits(e, "tflspec_spec_keys")) {
    p <- .spec_key_problems(e, root)
    if (!is.null(file)) {
      r <- normalizePath(root, "/", mustWork = FALSE)
      f <- normalizePath(file, "/", mustWork = FALSE)
      p$file <- if (startsWith(f, paste0(r, "/"))) substring(f, nchar(r) + 2L) else f
    }
    return(p)
  }
  r <- normalizePath(root, "/", mustWork = FALSE)
  w <- if (!is.null(file)) normalizePath(file, "/", mustWork = FALSE) else
    sub("^[A-Za-z_.]+\\(\\): ", "", as.character(e$where %||% .study_file())[1L])
  if (startsWith(w, paste0(r, "/"))) w <- substring(w, nchar(r) + 2L)
  .spec_problems(w, conditionMessage(e))
}

# Problems as a table: file, sheet, row (from the message when it names
# them: "`cells` row 12: ...", "Sheet `listings` ..."), column, severity
# (an error stops the files being taken in; a warning does not), message
.spec_problems <- function(file = character(), message = character(),
                           severity = "error") {
  file <- rep_len(as.character(file), length(message))
  # (a message may run over lines: the first match, not a whole-line sub)
  first <- function(re, strip) vapply(message, function(m) {
    hit <- regmatches(m, regexpr(re, m))
    if (length(hit)) gsub(strip, "", hit) else NA_character_
  }, "", USE.NAMES = FALSE)
  sheet <- first("`[^`]+`", "`")
  row <- first("`[^`]+` row [0-9]+", "^.* row ")
  data.frame(file = file, sheet = sheet, row = row,
             column = rep(NA_character_, length(message)),
             severity = rep_len(severity, length(message)),
             message = message, stringsAsFactors = FALSE)
}

.has_errors <- function(problems) {
  !is.null(problems) && any(problems$severity %in% "error")
}

# ----------------------------------------------------------- the decision

# The parts of two studies that differ (the parts .study_parts() names)
.changed_parts <- function(a, b) {
  pa <- .study_parts(a)
  pb <- .study_parts(b)
  k <- union(names(pa), names(pb))
  k[!vapply(k, function(n) identical(pa[[n]], pb[[n]]), NA)]
}

# The reports a change touches: those whose rows of the changed sheets,
# report row or figure design differ
.changed_outputs <- function(a, b, parts) {
  ids <- character()
  rows <- function(d, id) if (is.null(d) || !"output_id" %in% names(d))
    NULL else d[d$output_id %in% id, , drop = FALSE]
  for (k in parts) {
    if (startsWith(k, "fig:")) {
      ids <- c(ids, sub("^fig:", "", k))
      next
    }
    da <- .study_parts(a)[[k]]
    db <- .study_parts(b)[[k]]
    if (!is.data.frame(da) && !is.data.frame(db)) next
    all_ids <- unique(c(da$output_id, db$output_id))
    all_ids <- all_ids[!is.na(all_ids)]
    for (id in all_ids) {
      ra <- rows(da, id)
      rb <- rows(db, id)
      rownames(ra) <- NULL
      rownames(rb) <- NULL
      if (!identical(ra, rb)) ids <- c(ids, id)
    }
  }
  unique(ids)
}

# A study opened from its state `st`, the files compared with the record:
# the result has `spec` (status same / touched / adopted / invalid, files,
# parts, outputs, problems).  `full`: read every part (the first open of a
# state with no record, a reload) whatever the fingerprints say.
.adopt_spec <- function(st, home, full = FALSE) {
  s <- .study_from_state(st)
  # (before any file of the folder is read, #1125)
  .check_unfinished_save(s$path, tell = FALSE)
  now <- .spec_fingerprints(s$path)
  diff <- .spec_diff(st$files, now)
  changed <- diff$file[diff$status != "same"]
  if (!full && !length(changed)) {
    v <- .state_vs_files(s, home, diff)  # (#1126: this line out, the state alone opens)
    if (!is.null(v)) return(v)
    # (the files are what the state was saved as: the spec they hold, in
    # step with the state's view.  One of an old form, which this tflspec
    # no longer reads, is said as files that do not read are: the study
    # open as last saved, and no save until they are changed)
    a <- tryCatch(.spec_attach(s), tflspec_spec_form = function(e) e)
    if (inherits(a, "tflspec_spec_form")) {
      .old_names_check(s$path)
      s$spec <- list(status = "invalid", files = diff, problems = .old_form_problems(a, s$path),
                     old_form = TRUE)
      return(s)
    }
    s <- a
    s$spec <- list(status = "same", files = diff)
    return(.spec_said_keys(s))
  }
  parts <- if (full) c("books", "ard", "lf", "meta", "fig") else
    unique(.spec_part_of(changed))
  # (the record names the YAML spec's reports: gone, they do not read)
  sp <- study_layout()[["spec"]]
  rec_files <- names(st$files) %||% character()
  needed <- any(startsWith(rec_files, paste0(tflspec::.study_path("outputs"), "/")) |
                  rec_files == tflspec::.study_path("toc"))
  r <- .read_spec(s, s$path, parts, books_needed = needed)
  problems <- attr(r, "problems")
  attr(r, "problems") <- NULL
  if (.has_errors(problems)) {
    if (isTRUE(attr(r, "old_form"))) .old_names_check(s$path)
    s$spec <- list(status = "invalid", files = diff, problems = problems,
                   old_form = isTRUE(attr(r, "old_form")))
    return(s)
  }
  # (compared with the saved study as its files say it: the YAML's own way
  # of saying the same definition is not a change)
  n <- .yaml_normal(s)
  chg <- .changed_parts(n, r)
  # what changed, checked as an import is: its R cells, its figure
  # designs, the programs of the reports it touches written and parsed
  if (length(chg)) {
    problems <- rbind(problems, .check_spec(.read_in_step(r), .changed_outputs(n, r, chg)))
    if (.has_errors(problems)) {
      s$spec <- list(status = "invalid", files = diff, problems = problems)
      return(s)
    }
  }
  if (!length(chg)) {
    # opened and saved again, copied with other line ends: the same
    # definition, a new fingerprint (no history entry, no notice)
    .write_state(s, home)
    s <- .spec_attach(s)
    # (a state of an earlier version had no record: nothing to say)
    s$spec <- list(status = if (length(changed) && !is.null(st$files))
      "touched" else "same", files = diff)
    return(.spec_said_keys(s))
  }
  out <- .changed_outputs(n, r, chg)
  # the parts that changed taken in, the others kept as the study had them
  inc <- .study_parts(r)
  a <- s
  for (k in chg) a <- .set_study_part(a, k, inc[[k]])
  r <- .spec_attach(a)
  .write_state(r, home)
  # (a state of an earlier form put right from files nobody changed: no notice)
  if (!length(changed) && .state_is_old(st)) {
    r$spec <- list(status = "same", files = diff)
    return(.spec_said_keys(r))
  }
  r$spec <- list(status = "adopted", files = diff[diff$status != "same", ,
                                                  drop = FALSE],
                 parts = chg, outputs = out,
                 problems = if (nrow(problems)) problems,
                 # the study before: what a draft or unsaved changes were
                 # made against (merged with .merge_parts())
                 was = list(planner = s$planner, meta = s$meta))
  .spec_said_keys(r)
}

.restated_msg <- "The saved copy of this study did not agree with its definition files (%s). The files were used; the programs concerned are written again at the next save."

# The files are the ones the state was saved from (their fingerprints are
# the recorded ones): is the state what they say (#1126)?  They are read
# whole, once.  The same: the study as the state has it, with the spec read.
# Different in meaning (against the state written as a save writes it and
# read back): the files win, the parts that differ taken from them, the
# state written (the one before to its history), status "restated".  Files
# that do not read never win: the state kept, the problems said, no save
# until they read.  NULL: a folder with no YAML spec, left to .adopt_spec().
.state_vs_files <- function(s, home, diff) {
  if (!.has_yaml_spec(s$path)) return(NULL)
  r <- .read_spec(s, s$path)
  problems <- attr(r, "problems")
  attr(r, "problems") <- NULL
  invalid <- function() {
    s$spec <- list(status = "invalid", files = diff, problems = problems,
                   old_form = isTRUE(attr(r, "old_form")))
    s
  }
  if (.has_errors(problems)) {
    if (isTRUE(attr(r, "old_form"))) .old_names_check(s$path)
    return(invalid())
  }
  n <- s
  chg <- .changed_parts(.rows_by_report(s), .rows_by_report(r))
  if (length(chg)) {
    n <- .yaml_normal(s)
    chg <- .changed_parts(n, r)
  }
  if (!length(chg)) {
    s <- .spec_put(s, r$planner$spec)
    s$spec <- list(status = "same", files = diff)
    return(.spec_said_keys(s))
  }
  out <- .changed_outputs(n, r, chg)
  problems <- rbind(problems, .check_spec(.read_in_step(r), out))
  if (.has_errors(problems)) return(invalid())
  inc <- .study_parts(r)
  a <- s
  for (k in chg) a <- .set_study_part(a, k, inc[[k]])
  a <- .spec_put(a, r$planner$spec)
  .write_state(a, home)
  a$spec <- list(status = "restated", files = diff, parts = chg, outputs = out,
                 problems = if (nrow(problems)) problems,
                 # what a draft was made against
                 was = list(planner = s$planner, meta = s$meta))
  a <- .spec_said_keys(a)
  # (kept for the app: its open may not be the one that found it)
  .note_put(a$path, list(key = .restated_msg, spec = a$spec, args = list(paste(
    if (length(out)) out else .part_labels(chg), collapse = ", "))))
  a
}

# The sheets' rows report by report, each report's in its order: where one
# report's rows stand among another's says nothing
.rows_by_report <- function(s) {
  by_id <- function(d) {
    if (!is.data.frame(d) || !"output_id" %in% names(d)) return(d)
    d <- d[order(d$output_id, method = "radix"), , drop = FALSE]
    rownames(d) <- NULL
    d
  }
  for (k in c("sheets", "ard", "lf")) {
    if (length(s$planner[[k]])) s$planner[[k]] <- lapply(s$planner[[k]], by_id)
  }
  s
}

# A study just read from its files (.read_spec()) with its view and its
# spec in step, as .spec_attach() puts them: its programs are then made
# from the spec read, not from a spec the bridge writes again from the view
# (the whole study written to a temporary folder, read back).  A study
# whose spec is already in step, or that has none, is as it is.
.read_in_step <- function(s) {
  p <- s$planner
  if (is.null(p$spec) || !is.null(p$spec$base)) return(s)
  s$planner <- .spec_rebase(.spec_codelist_refs(p), s$meta)
  s
}

# A study opened (`s`, its `spec` the open's status) whose study.yml has keys
# it does not take (the spec's `key_problems`, .spec_load()): the study open
# without them, their problems said with the open's (`spec$problems`, the
# warnings; `spec$keys` TRUE)
.spec_said_keys <- function(s) {
  kp <- s$planner$spec$key_problems
  if (!NROW(kp)) return(s)
  s$spec$problems <- rbind(s$spec$problems %||% .spec_problems(), kp)
  s$spec$keys <- TRUE
  s
}

# Three-way merge by part (#274 2.6): `mine` (a draft, a session's unsaved
# changes) and `now` (the definition files taken in) were both made from
# `base`.  A part only one side changed takes that side's value; a part
# both changed differently is a conflict, left as `now` has it.  Returns
# list(study = merged (now's path), mine_parts, conflicts).
.merge_parts <- function(base, mine, now) {
  b <- .study_parts(base)
  m <- .study_parts(mine)
  n <- .study_parts(now)
  out <- now
  conflicts <- character()
  for (k in union(names(m), union(names(b), names(n)))) {
    here <- !identical(m[[k]], b[[k]])
    there <- !identical(n[[k]], b[[k]])
    if (here && !there) {
      out <- .set_study_part(out, k, m[[k]])
    } else if (here && there && !identical(m[[k]], n[[k]])) {
      conflicts <- c(conflicts, k)
    }
  }
  out$planner <- .merge_spec_outputs(base$planner, mine$planner, out$planner)
  list(study = out, conflicts = conflicts)
}

# The reports' spec (a template, its arguments) is not one of the parts, so
# the merge above leaves it as `now` has it -- and a report only `mine` made
# or changed would be written on save from its sheets, its template lost.
# A report whose spec `mine` changed and `now` did not takes `mine`'s (a
# report `mine` took out stays out, one both changed stays as `now` has it,
# the conflict the parts already say); its rows of the view are made again
# from it.  `now` is the merged planner.
.merge_spec_outputs <- function(base, mine, now) {
  if (is.null(mine$spec) || is.null(now$spec)) return(now)
  bo <- base$spec$outputs
  no <- now$spec$outputs
  for (id in intersect(names(mine$spec$outputs), now$outputs$output_id)) {
    o <- mine$spec$outputs[[id]]
    if (identical(o, bo[[id]]) || !identical(no[[id]], bo[[id]])) next
    now <- tryCatch(.spec_set_output(now, id, o), error = function(e) {
      warning("The report ", id, "'s unsaved spec could not be kept: ",
              conditionMessage(e), call. = FALSE)
      now
    })
  }
  now
}

# "Keep my unsaved changes" over a conflict: `keep` is the study with the
# session's value of each conflicting part, but the reports' spec is not a
# part, so a template report whose sheets are the session's would be written
# from them on the next save, its template and arguments lost.  Such a
# report (in `mine` and in `now`, one of the conflicting `parts`' reports,
# its spec different between the two) takes `mine`'s spec; a report that is
# not a template report is left as it is.  `now` is the merged study.
.keep_mine_outputs <- function(keep, mine, now, parts) {
  p <- keep$planner
  if (is.null(mine$planner$spec) || is.null(p$spec)) return(keep)
  for (id in .changed_outputs(now, mine, parts)) {
    o <- mine$planner$spec$outputs[[id]]
    if (is.null(.tpl_of(mine$planner, id)) || is.null(now$planner$spec$outputs[[id]]) ||
        identical(o, now$planner$spec$outputs[[id]])) next
    p <- tryCatch(.spec_set_output(p, id, o), error = function(e) {
      warning("The report ", id, "'s unsaved spec could not be kept: ",
              conditionMessage(e), call. = FALSE)
      p
    })
  }
  keep$planner <- p
  keep
}

# The parts named for people: "titles (sheet)", "report list", "figure F-1"
.part_labels <- function(parts) {
  kind <- sub(":.*$", "", parts)
  name <- sub("^[^:]*:", "", parts)
  # (in the app's language: these are shown on the import screens)
  out <- ifelse(kind == "sheet", sprintf(tr("%s (sheet)"), name),
    ifelse(kind == "ard", sprintf(tr("%s (ARD)"), name),
      ifelse(kind == "lf", sprintf(tr("%s (listings and figures)"), name),
        ifelse(kind == "fig", sprintf(tr("figure %s"), name),
          ifelse(kind == "meta", name, parts)))))
  out[parts == .series_part] <- tr("the study's look (its copy of its series, spec/series/)")
  out
}

# ---------------------------------------------------------------- the API

#' The study's definition files: read them, compare them, write them back
#'
#' A study's definition is its folder's files: `spec/` (the table and
#' report workbooks, the ARD definition, the listing and figure workbook,
#' the figure designs) and `study.yml`.  tflplanner keeps a copy of them in
#' its home, with a fingerprint of each file; [open_study()] reads the
#' files that changed since, so an edit made directly in them (in Excel, by
#' a script) is what the study opens with.  A file that does not read (a
#' sheet tflspec does not know, a broken row) stops nothing: the study
#' opens as last saved, and cannot be saved until one of these is done.
#'
#' * `reload_from_spec()` reads every definition file and takes them in
#'   (after fixing them, or to take in workbooks copied into `spec/` by
#'   hand).  It fails with class `tflplanner_spec_invalid` (its `problems`
#'   the file, sheet, row and message of each) when they do not read.
#' * `write_spec()` writes the files again from the study as last saved;
#'   the files it replaces are copied to `spec/.rejected/` first.
#' * `spec_status()` says which files changed since tflplanner last wrote
#'   or read them, without reading them.
#'
#' @param study A registered study's id, or an `rtfstudy`.
#' @param home tflplanner's home.
#' @return `reload_from_spec()` and `write_spec()`: the study (its `spec`
#'   says what was read).  `spec_status()`: a data frame, `file`, `status`
#'   (`same`, `changed`, `added`, `removed`), `size_was`, `size_now`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it writes the study's spec workbooks)
#' s <- create_study("ABC-101", series = "tflspec_v1", title = "A phase 2 study")
#' spec_status("ABC-101")               # nothing changed outside tflplanner
#' s <- reload_from_spec("ABC-101")
#' }
#' options(old)
#' @export
reload_from_spec <- function(study, home = tflplanner_home()) {
  st <- .read_state(.study_id_of(study), home)
  if (is.null(st)) stop("No study '", .study_id_of(study), "' is registered.",
                        call. = FALSE)
  s <- .adopt_spec(st, home, full = TRUE)
  if (identical(s$spec$status, "invalid")) stop(.spec_invalid_condition(s$spec$problems))
  .set_config("last_study", s$meta$study_id, home)
  s
}

#' @rdname reload_from_spec
#' @export
write_spec <- function(study, home = tflplanner_home()) {
  st <- .read_state(.study_id_of(study), home)
  if (is.null(st)) stop("No study '", .study_id_of(study), "' is registered.",
                        call. = FALSE)
  save_study(.study_from_state(st), home = home, spec = "overwrite")
}

#' @rdname reload_from_spec
#' @export
spec_status <- function(study, home = tflplanner_home()) {
  st <- .read_state(.study_id_of(study), home)
  if (is.null(st)) stop("No study '", .study_id_of(study), "' is registered.",
                        call. = FALSE)
  .spec_diff(st$files, .spec_fingerprints(st$path))
}

.study_id_of <- function(study) {
  if (inherits(study, "rtfstudy")) study$meta$study_id else
    .check_study_id(study)
}

# Files changed outside tflplanner since it last wrote or read them:
# copied to spec/.rejected/ before a save writes over them
.back_up_rejected <- function(root, files) {
  dir <- file.path(root, study_layout()[["spec"]], ".rejected")
  stamp <- format(Sys.time(), "%Y%m%d-%H%M%S")
  out <- character()
  for (f in files[file.exists(file.path(root, files))]) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    ext <- tools::file_ext(f)
    to <- file.path(dir, paste0(tools::file_path_sans_ext(basename(f)), "_",
                                stamp, if (nzchar(ext)) paste0(".", ext)))
    .keep_copy(file.path(root, f), to, copy.date = TRUE)
    out <- c(out, to)
  }
  out
}

# -------------------------------------------------------------- conditions

.spec_changed_condition <- function(files) {
  structure(class = c("tflplanner_spec_changed", "error", "condition"),
    list(message = paste0(
      "The definition files were changed outside tflplanner since the study ",
      "was last saved or opened: ",
      paste(files$file[files$status != "same"], collapse = ", "),
      ".  Open the study again (or reload_from_spec()) to take them in, or ",
      "write_spec() to write them back from the last save."),
      call = NULL, files = files))
}

# A study (its folder `root`) whose reports name the bundled series' old
# template names (tflspec 9-3-3, canon 12-14) is not opened (1-1-8-3): it
# stops, saying so: each report file's own error says its new name.  The reports
# are read on their own, an old name being tflspec's old form
# `old_template_name`; a tflspec without that form finds none.
.old_names_check <- function(root) {
  out_dir <- file.path(root, study_layout()[["spec"]], "outputs")
  files <- sort(list.files(out_dir, "\\.ya?ml$", recursive = TRUE, full.names = TRUE))
  hit <- vapply(files, function(f) tryCatch({
    suppressMessages(suppressWarnings(tflspec::tfl_read_output(f)))
    FALSE
  }, tflspec_old_form = function(e) identical(e$form, "old_template_name"),
  error = function(e) FALSE), NA)
  if (!any(hit)) return(invisible())
  stop(structure(class = c("tflplanner_old_template_names", "error", "condition"),
    list(message = sprintf(.old_names_msg(), paste(basename(files[hit]), collapse = ", ")),
         call = NULL, files = files[hit])))
}

# (its English, the key of its translation: one of .error_templates)
.old_names_msg <- function() {
  .error_templates[startsWith(.error_templates, "The study has old names of the bundled templates")][[1L]]
}

.spec_invalid_condition <- function(problems) {
  structure(class = c("tflplanner_spec_invalid", "error", "condition"),
    list(message = paste0(
      "The definition files do not read:\n",
      paste0("  ", problems$file, ": ", problems$message, collapse = "\n")),
      call = NULL, problems = problems))
}

# ------------------------------------------------------- export / import

#' Copy the definition files out, and bring an edited copy back
#'
#' The usual way to edit a study's definition outside tflplanner (#274):
#' copy the files out with `export_spec_files()`, edit the copy (in Excel,
#' renamed as you like), and bring it back with `import_spec_files()`.
#' (Editing `spec/` directly works too: [open_study()] takes it in.)
#'
#' `preview_spec_import()` says what an import would do, changing nothing:
#' the copy is read in a temporary folder -- every reader's check, every
#' cell that holds R parsed, tflspec's checks of the ARD definition and the
#' figure designs, and the programs of the reports it touches written and
#' parsed -- and compared with the study part by part.
#'
#' `import_spec_files()` then takes in the parts chosen (all that differ,
#' unless `parts` says which).  Before it changes anything it copies the
#' study's definition files as they are to `spec/.backup/<time>/`; after,
#' the study is saved (its files written from it).  A copy with errors
#' changes nothing (class `tflplanner_spec_invalid`, its `problems` the
#' file, sheet, row, column and message of each); warnings do not stop it.
#' An import that stops changes nothing either, and leaves no backup.
#'
#' The copy holds the study's copy of its series too (`spec/series/`: the
#' study's look -- header and footer, font and size -- and the templates
#' its reports name).  A copy whose series differs from the study's offers
#' it as the part `"series"`, taken whole; a copy with none is read with
#' the study's.
#'
#' @param study A registered study's id, or an `rtfstudy`.
#' @param path `export_spec_files()`: a folder, or a `.zip` file, to write.
#'   `preview_spec_import()` / `import_spec_files()`: what to bring back --
#'   a folder (a study folder, its `spec/`, or the files), a `.zip`, or one
#'   file.  A file is known by what it holds, not its name: a workbook by
#'   its sheets, `.json` as the ARD definition, a `.yml` with a `study_id`
#'   as `study.yml`, another `.yml` as the figure design of the report its
#'   name starts with.
#' @param parts The parts to take in (`preview_spec_import()$parts`
#'   names them); `NULL`: every part that differs.
#' @param home tflplanner's home.
#' @return `export_spec_files()`: the paths written.
#'   `preview_spec_import()`: a list -- `parts` (what differs), `labels`,
#'   `outputs` (the reports touched), `problems`, `ok` (no error).
#'   `import_spec_files()`: the study, with `backup` (the folder of the
#'   copy made before).
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it writes the study's spec workbooks)
#' s <- create_sample_study(run = FALSE)
#' # copy the definition files out; edit the copy, then import_spec_files()
#' copy <- file.path(tempdir(), "spec-copy")
#' export_spec_files(s, copy)
#' }
#' options(old)
#' @export
export_spec_files <- function(study, path, home = tflplanner_home()) {
  st <- .read_state(.study_id_of(study), home)
  if (is.null(st)) stop("No study '", .study_id_of(study), "' is registered.",
                        call. = FALSE)
  root <- st$path
  # the YAML spec's files as they are, and one workbook of their flat parts
  # (tflspec's) to read and to edit in Excel -- an import takes it back
  out <- tempfile("tflplanner-export")
  # (and the study's copy of its series, spec/series/<series>/: the study's
  # look -- its header and footer, font and size, tflspec#1078 -- and the
  # templates its reports name; an import takes it as the part "series")
  files <- c(.spec_files_yaml(root), .series_copy_files(root))
  for (f in files) {
    dir.create(file.path(out, dirname(f)), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(root, f), file.path(out, f), copy.date = TRUE)
  }
  ok <- tryCatch({
    tflspec::tfl_write_spec_xlsx(root, file.path(out, .flat_xlsx))
    TRUE
  }, error = function(e) FALSE)
  if (ok) files <- c(files, .flat_xlsx)
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  if (grepl("[.]zip$", path, ignore.case = TRUE)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    zip::zip(normalizePath(path, "/", mustWork = FALSE), files, root = out)
    return(invisible(path))
  }
  for (f in files) {
    dir.create(file.path(path, dirname(f)), recursive = TRUE,
               showWarnings = FALSE)
    file.copy(file.path(out, f), file.path(path, f), overwrite = TRUE)
  }
  invisible(file.path(path, files))
}
# The study's copy of its series (spec/series/) put in the folder `to`, laid
# out as a study's: what a copy of the definition files is read with there
# -- a report's template and style are that copy (tflspec#1078), and a copy
# brought in carries none (its files are the definition's, not the look)
.stage_series <- function(root, to) {
  from <- .series_copy_root(root)
  if (!dir.exists(from)) return(invisible(FALSE))
  dest <- file.path(to, study_layout()[["spec"]])
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  invisible(isTRUE(file.copy(from, dest, recursive = TRUE, copy.date = TRUE)))
}

# The import's part of a copy's own copy of a series (an export's
# spec/series/): the study's look, taken whole or not at all
.series_part <- "series"

# The files of a study folder's copy of its series, relative to the folder
# (spec/series/<series>/...)
.series_copy_files <- function(root) {
  d <- .series_copy_root(root)
  if (!dir.exists(d)) return(character())
  file.path(study_layout()[["spec"]], "series", sort(list.files(d, recursive = TRUE)))
}

# The copy of a series in the folder `dir` (a study's, an import's stage):
# each file's md5, by its path in spec/series/
.series_copy_md5 <- function(dir) {
  d <- .series_copy_root(dir)
  f <- if (dir.exists(d)) sort(list.files(d, recursive = TRUE)) else character()
  stats::setNames(unname(tools::md5sum(file.path(d, f))), f)
}

# The study's copy of its series and the copy's, in a few words (the import
# dialog's line of the part "series"): the series each names, and how many
# files differ
.series_summary <- function(root, stage) {
  a <- .series_copy_md5(root)
  b <- .series_copy_md5(stage)
  nm <- function(x) {
    s <- unique(sub("/.*$", "", names(x)))
    if (length(s)) paste(s, collapse = ", ") else tr("none")
  }
  f <- union(names(a), names(b))
  n <- sum(is.na(a[f]) | is.na(b[f]) | a[f] != b[f])
  sprintf("%s \u2192 %s (%s)", nm(a), nm(b),
          sprintf(tr(if (n == 1L) "%d file differs" else "%d files differ"), n))
}

# The copy's copy of its series (the stage's) made the study's: the study's
# own copy replaced whole
.series_take <- function(stage, root) {
  to <- .series_copy_root(root)
  unlink(to, recursive = TRUE)
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  if (!isTRUE(all(file.copy(.series_copy_root(stage), dirname(to), recursive = TRUE,
                            copy.date = TRUE)))) {
    stop("Could not copy the copy's series into the study (", to, ").", call. = FALSE)
  }
  invisible(to)
}

# The copy laid out as a study folder's files, in a temporary folder: the
# study's own files first, the copy's over them (an import of one workbook
# reads with the study's other files), with the study's copy of its series
.stage_import <- function(root, path, ids) {
  stage <- tempfile("tflplanner-import")
  sp <- study_layout()[["spec"]]
  dir.create(file.path(stage, sp, "outputs"), recursive = TRUE)
  for (f in .spec_files_yaml(root)) {
    dir.create(file.path(stage, dirname(f)), recursive = TRUE,
               showWarnings = FALSE)
    file.copy(file.path(root, f), file.path(stage, f))
  }
  .stage_series(root, stage)
  src <- path
  if (!dir.exists(path) && grepl("[.]zip$", path, ignore.case = TRUE)) {
    src <- tempfile("tflplanner-unzip")
    utils::unzip(path, exdir = src)
  }
  files <- if (dir.exists(src)) {
    list.files(src, recursive = TRUE, full.names = TRUE)
  } else path
  files <- files[!grepl("(^|/)[.](rejected|backup)/", files) &
                   !grepl("(^|/)~[$]", files)]
  rel_of <- function(f) if (dir.exists(src)) substring(f, nchar(src) + 2L) else basename(f)
  # the copy's own copy of a series (an export's spec/series/, a study
  # folder's): the copy is read with it, and it is the part "series" --
  # its files are no definition file of their own.  (Their paths from the
  # folder above the one chosen: a spec/ folder chosen has its series/.)
  in_series <- NULL
  if (dir.exists(src) && length(files)) {
    rels <- gsub("\\\\", "/", paste0(basename(src), "/", vapply(files, rel_of, "", USE.NAMES = FALSE)))
    at <- grepl(paste0("(^|/)", sp, "/series/"), rels)
    if (any(at)) {
      pre <- sub(paste0("(^|/)", sp, "/series/.*$"), "\\1", rels[which(at)[1L]])
      in_series <- file.path(dirname(src), paste0(pre, sp, "/series"))
      if (!dir.exists(in_series)) in_series <- NULL
      files <- files[!at]
    }
  }
  placed <- character()
  old <- character()
  flat <- character()
  yaml_in <- character()
  for (f in files) {
    to <- .import_place(f, ids, rel_of(f))
    if (is.na(to)) next
    if (identical(to, "(old)")) {
      old <- c(old, f)
    } else if (identical(to, "(flat)")) {
      flat <- c(flat, f)
    } else if (identical(to, .study_file()) && file.exists(file.path(stage, to))) {
      # another study's study.yml: its definition's part (settings, keys,
      # setup) comes in, the study keeps its own ID and fields
      .import_study_yml(f, file.path(stage, to))
      placed <- c(placed, to)
      yaml_in <- c(yaml_in, f)
    } else {
      dir.create(dirname(file.path(stage, to)), recursive = TRUE, showWarnings = FALSE)
      file.copy(f, file.path(stage, to), overwrite = TRUE)
      placed <- c(placed, to)
      yaml_in <- c(yaml_in, f)
    }
  }
  # the flat workbook beside the YAML files it was made from (an export):
  # taken only when it was edited after them
  if (length(flat) && length(yaml_in)) {
    newest <- max(file.mtime(yaml_in))
    flat <- flat[file.mtime(flat) > newest]
  }
  # the workbooks of an earlier tflplanner (and its ARD JSON, its figure
  # designs): tflspec's converter makes them the YAML spec, which replaces
  # the study's
  if (length(old)) {
    tmp <- tempfile("tflplanner-old")
    dir.create(file.path(tmp, sp, .fig_design_dir), recursive = TRUE)
    file.copy(file.path(stage, .study_file()), file.path(tmp, .study_file()))
    # (the converter names the style of the study's series, read in the
    # copy where it writes: the study's own, nothing written into it)
    .stage_series(root, tmp)
    for (f in old) {
      to <- if (tolower(tools::file_ext(f)) %in% c("yml", "yaml")) {
        file.path(tmp, sp, .fig_design_dir, basename(f))
      } else file.path(tmp, sp, .old_book_name(f))
      file.copy(f, to, overwrite = TRUE)
    }
    conv <- tempfile("tflplanner-conv")
    .stage_series(root, conv)
    tflspec::tfl_convert_sheets_to_yaml(tmp, conv, overwrite = TRUE)
    unlink(file.path(stage, sp), recursive = TRUE)
    .stage_series(root, stage)
    cf <- setdiff(list.files(conv, recursive = TRUE), file.path(sp, "_not_converted.yml"))
    for (f in cf[!startsWith(cf, paste0(sp, "/series/"))]) {
      dir.create(dirname(file.path(stage, f)), recursive = TRUE, showWarnings = FALSE)
      if (identical(f, .study_file()) && file.exists(file.path(stage, f))) {
        # (the study's own fields stay; the definition's parts come in)
        m <- yaml::read_yaml(file.path(stage, f))
        y <- readLines(file.path(conv, f), encoding = "UTF-8")
        keep <- m[intersect(c("created", "updated", "tflplanner"), names(m))]
        writeLines(c(y, if (length(keep)) sub("\n$", "", yaml::as.yaml(keep))),
                   file.path(stage, f), useBytes = TRUE)
      } else {
        file.copy(file.path(conv, f), file.path(stage, f), overwrite = TRUE)
      }
      placed <- c(placed, f)
    }
    unlink(c(tmp, conv), recursive = TRUE)
  }
  # (the copy's copy of a series in place of the study's: the copy's
  # reports name its templates)
  if (!is.null(in_series)) {
    unlink(.series_copy_root(stage), recursive = TRUE)
    file.copy(in_series, file.path(stage, sp), recursive = TRUE, copy.date = TRUE)
    placed <- c(placed, paste0(sp, "/series/"))
  }
  # tflspec's flat workbook: its rows into the YAML files, matched by key
  for (f in flat) {
    r <- tflspec::tfl_import_spec_xlsx(stage, f, write = TRUE)
    w <- r$files %||% character()
    w <- substring(normalizePath(w, "/", mustWork = FALSE),
                   nchar(normalizePath(stage, "/")) + 2L)
    placed <- c(placed, if (length(w)) w else tflspec::.study_path("toc"))
  }
  if (!length(placed)) {
    stop("No definition file in ", path, ".", call. = FALSE)
  }
  structure(stage, placed = unique(placed), series = !is.null(in_series))
}
# Where a file of a copy goes, from what it holds; NA: not a definition file
.import_place <- function(f, ids, rel = basename(f)) {
  sp <- study_layout()[["spec"]]
  ext <- tolower(tools::file_ext(f))
  rel <- gsub("\\\\", "/", rel)
  if (ext == "xlsx") {
    sh <- tryCatch(readxl::excel_sheets(f), error = function(e) character())
    # tflspec's flat workbook (it has the TOC), or the workbooks of an
    # earlier tflplanner
    if ("toc" %in% sh) return("(flat)")
    if (length(sh) && !any(c("analyses", "listings", "figures", "report", "titles", "page",
                             "tables", "cells", "variables") %in% sh)) return(NA_character_)
    return("(old)")
  }
  if (ext == "json") return("(old)")
  if (!ext %in% c("yml", "yaml")) return(NA_character_)
  # a file of the YAML spec in its place (a folder or zip exported)
  if (identical(rel, .study_file()) || grepl(paste0("(^|/)", .study_file(), "$"), rel) &&
      !grepl("(^|/)spec/", rel)) return(.study_file())
  # (a copy of a study folder's series, spec/series/<series>/: the study's
  # look, edited in the study's own copy -- no definition file of a report)
  if (grepl(paste0("(^|/)", sp, "/series/"), rel)) return(NA_character_)
  # (and an old figure design, spec/figures/<id>.yml, by its place: a design
  # need not have layers or a template, and one with only `content` would
  # read as spec/defaults.yml)
  fd <- paste0(sp, "/", .fig_design_dir, "/")
  m <- regmatches(rel, regexpr(paste0(sp, "/(outputs|patterns)/.+$|", fd, "[^/]+$|",
                                      sp, "/[^/]+$"), rel))
  if (length(m) && !grepl("_not_converted", m)) {
    # (not spec/codelists.yml: a code list is a report's or a layer's)
    if (identical(m, file.path(sp, "codelists.yml"))) return(NA_character_)
    if (startsWith(m, fd)) return("(old)")
    return(m)
  }
  # one file on its own: by what it holds
  y <- tryCatch(yaml::read_yaml(f), error = function(e) NULL)
  if (!is.list(y)) {
    b <- tools::file_path_sans_ext(basename(f))
    return(file.path(sp, "outputs", paste0(b, ".yml")))
  }
  if (!is.null(y$study_id)) return(.study_file())
  if (!is.null(y$id) && !is.null(y$kind)) return(file.path(sp, "outputs", paste0(y$id, ".yml")))
  if (!is.null(y$outputs)) return(tflspec::.study_path("toc"))
  if (!is.null(y$datasets) || !is.null(y$populations)) return(tflspec::.study_path("data"))
  if (!is.null(y$rounding) || !is.null(y$tokens)) return(tflspec::.study_path("options"))
  if (!is.null(y$layers) || !is.null(y$template)) return("(old)")
  if (!is.null(y$content) || !is.null(y$page) || !is.null(y$styles)) return(tflspec::.study_path("defaults"))
  NA_character_
}

# The flat workbook an export adds (tflspec's tfl_write_spec_xlsx())
.flat_xlsx <- "spec_rows.xlsx"

# Where a workbook of an earlier tflplanner goes for tflspec's converter: by
# its sheets
.old_book_name <- function(f) {
  if (tolower(tools::file_ext(f)) == "json") return(.ard_json)
  sh <- tryCatch(readxl::excel_sheets(f), error = function(e) character())
  if ("analyses" %in% sh) return(.ard_file)
  if ("listings" %in% sh || "figures" %in% sh) return(.lf_file)
  if (any(c("report", "titles", "page") %in% sh)) return(.report_file)
  .table_file
}
#' @rdname export_spec_files
#' @export
preview_spec_import <- function(study, path, home = tflplanner_home()) {
  pv <- .preview_import(study, path, home)
  unlink(pv$stage, recursive = TRUE)
  pv$stage <- NULL
  pv
}
# (the preview with its stage, the temporary folder the copy was read in:
# import_spec_files() takes the copy's series from there, then removes it)
.preview_import <- function(study, path, home) {
  st <- .read_state(.study_id_of(study), home)
  if (is.null(st)) stop("No study '", .study_id_of(study), "' is registered.",
                        call. = FALSE)
  # (an import reads the folder's files, and changes some before its save)
  .check_unfinished_save(st$path, tell = FALSE)
  s <- .study_from_state(st)
  stage <- .stage_import(s$path, path, output_ids(s$planner))
  kept <- FALSE
  on.exit(if (!kept) unlink(stage, recursive = TRUE), add = TRUE)
  r <- .read_spec(s, stage, books_needed = TRUE)
  problems <- attr(r, "problems")
  attr(r, "problems") <- NULL
  parts <- character()
  outputs <- character()
  n <- s
  if (!.has_errors(problems)) {
    n <- .yaml_normal(s)
    parts <- .changed_parts(n, r)
    outputs <- .changed_outputs(n, r, parts)
    if (length(parts)) problems <- rbind(problems, .check_spec(r, outputs))
    # (the copy's own copy of a series, when it has one that is not the
    # study's: the study's look, a part of its own)
    if (isTRUE(attr(stage, "series")) &&
        !identical(.series_copy_md5(s$path), .series_copy_md5(stage))) {
      parts <- c(parts, .series_part)
    }
  }
  summary <- .part_summary(n, r, parts)
  if (.series_part %in% parts) summary[parts == .series_part] <- .series_summary(s$path, stage)
  kept <- TRUE
  list(parts = parts, labels = .part_labels(parts), outputs = outputs,
       summary = summary,
       problems = problems, ok = !.has_errors(problems),
       files = attr(stage, "placed"), incoming = r, current = s,
       stage = as.character(stage))
}

# What a part is on each side, in a few words -- the rows of a sheet, a
# value -- so the person importing can tell what taking the copy's version
# would do (the copy may be older than the study)
.part_summary <- function(cur, inc, parts) {
  a <- .study_parts(cur)
  b <- .study_parts(inc)
  one <- function(x) {
    if (is.data.frame(x)) return(sprintf(tr(if (nrow(x) == 1L) "%d row" else "%d rows"), nrow(x)))
    if (is.null(x) || (length(x) == 1L && is.na(x))) return(tr("none"))
    if (is.character(x) && length(x) == 1L) {
      return(if (nchar(x) > 40L) paste0(substr(x, 1L, 37L), "...") else x)
    }
    if (is.list(x)) return(tr("its settings"))
    paste(x, collapse = ", ")
  }
  vapply(parts, function(k) sprintf("%s \u2192 %s", one(a[[k]]), one(b[[k]])),
         "", USE.NAMES = FALSE)
}

#' @rdname export_spec_files
#' @export
import_spec_files <- function(study, path, parts = NULL,
                              home = tflplanner_home()) {
  pv <- .preview_import(study, path, home)
  on.exit(unlink(pv$stage, recursive = TRUE), add = TRUE)
  if (!pv$ok) stop(.spec_invalid_condition(pv$problems))
  take <- if (is.null(parts)) pv$parts else intersect(parts, pv$parts)
  s <- pv$current
  if (!length(take)) return(invisible(s))
  series <- .series_part %in% take
  # the files as they are, kept before anything changes (the study's copy
  # of its series too, when the copy's comes in)
  backup <- .back_up_spec(s$path, series = series)
  # (an import that stops changes nothing: the study's copy of its series
  # put back, and the backup -- of files that did not change -- removed)
  done <- FALSE
  on.exit(if (!done) .import_undo(s$path, backup, series), add = TRUE)
  if (series) .series_take(pv$stage, s$path)
  inc <- .study_parts(pv$incoming)
  for (k in setdiff(take, .series_part)) s <- .set_study_part(s, k, inc[[k]])
  out <- save_study(s, home = home, spec = "overwrite")
  done <- TRUE
  out$backup <- backup
  out$spec <- list(status = "imported", parts = take,
                   outputs = .changed_outputs(pv$current, out, take),
                   problems = pv$problems)
  invisible(out)
}

# The definition files as they are, copied to spec/.backup/<time>/ (the
# same relative paths); the folder.  `series`: the study's copy of its
# series too (spec/series/), an import that replaces it
.back_up_spec <- function(root, series = FALSE) {
  backup <- file.path(root, study_layout()[["spec"]], ".backup",
                      format(Sys.time(), "%Y%m%d-%H%M%S"))
  for (f in c(.spec_files(root), if (series) .series_copy_files(root))) {
    dir.create(file.path(backup, dirname(f)), recursive = TRUE,
               showWarnings = FALSE)
    file.copy(file.path(root, f), file.path(backup, f), copy.date = TRUE)
  }
  backup
}

# An import that stopped (its save rolled back): the study's copy of its
# series as the backup has it (`series`: the import replaced it), and the
# backup removed when the definition files are still what it holds -- it
# keeps nothing the study does not have (spec/.backup/ too, when empty)
.import_undo <- function(root, backup, series) {
  if (series) {
    to <- .series_copy_root(root)
    unlink(to, recursive = TRUE)
    if (dir.exists(.series_copy_root(backup))) {
      file.copy(.series_copy_root(backup), dirname(to), recursive = TRUE, copy.date = TRUE)
    }
  }
  f <- .spec_files(root)
  b <- list.files(backup, recursive = TRUE)
  b <- b[!startsWith(b, paste0(study_layout()[["spec"]], "/series/"))]
  same <- setequal(f, b) &&
    identical(unname(tools::md5sum(file.path(root, f))), unname(tools::md5sum(file.path(backup, f))))
  if (!same) return(invisible(FALSE))
  unlink(backup, recursive = TRUE)
  top <- dirname(backup)
  if (!length(list.files(top, all.files = TRUE, no.. = TRUE))) unlink(top, recursive = TRUE)
  invisible(TRUE)
}

# Definition files changed outside tflplanner and taken in when the study
# was opened (status "adopted"): the parts `take` stay, the others go back
# to what the study was.  The files as they are (the changed ones) are
# kept in spec/.backup/ first, so nothing is lost either way.  All parts
# taken: nothing to do.
.apply_adoption <- function(s, take, home = tflplanner_home()) {
  was <- s$spec$was
  parts <- s$spec$parts
  if (is.null(was) || !length(setdiff(parts, take))) return(s)
  backup <- .back_up_spec(s$path)
  base <- s
  base$spec <- NULL
  base$planner <- was$planner
  base$meta <- was$meta
  inc <- .study_parts(s)
  for (k in intersect(take, parts)) base <- .set_study_part(base, k, inc[[k]])
  out <- save_study(base, home = home, spec = "overwrite")
  out$backup <- backup
  out$spec <- list(status = "imported", parts = intersect(take, parts),
                   outputs = s$spec$outputs)
  out
}

#' Restore a study's definition from a backup
#'
#' Every import (and a change taken in when a study is opened) keeps the
#' definition files as they were in `spec/.backup/<date>-<time>/`.
#' `list_spec_backups()` lists them, newest first; `restore_spec_backup()`
#' reads one like an import (so the same checks, and the study as it is now
#' is kept in `spec/.backup/` first) -- the way to undo a wrong edit.
#' `preview_spec_backup()` says what restoring would change, taking nothing in.
#'
#' @param study A registered study's id, or an `rtfstudy`.
#' @param backup The backup's name (`list_spec_backups()$name`).
#' @param parts The parts to take in; `NULL`: every part that differs.
#' @param home tflplanner's home.
#' @return `list_spec_backups()`: a data frame (`name`, `time`, `files`).
#'   `preview_spec_backup()`: as [preview_spec_import()].
#'   `restore_spec_backup()`: as [import_spec_files()].
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: the sample study and its data)
#' s <- create_sample_study(run = FALSE)
#' # no import yet, so no backup: an empty list
#' list_spec_backups(s)
#' }
#' options(old)
#' @export
list_spec_backups <- function(study, home = tflplanner_home()) {
  st <- .read_state(.study_id_of(study), home)
  if (is.null(st)) stop("No study '", .study_id_of(study), "' is registered.",
                        call. = FALSE)
  dir <- file.path(st$path, study_layout()[["spec"]], ".backup")
  nm <- sort(list.dirs(dir, recursive = FALSE, full.names = FALSE),
             decreasing = TRUE)
  data.frame(
    name = nm,
    time = as.POSIXct(nm, format = "%Y%m%d-%H%M%S"),
    files = vapply(nm, function(n) length(list.files(
      file.path(dir, n), recursive = TRUE)), 1L, USE.NAMES = FALSE),
    stringsAsFactors = FALSE)
}

# a backup copied out of spec/.backup/ (an import ignores that folder)
.backup_copy <- function(study, backup, home) {
  st <- .read_state(.study_id_of(study), home)
  if (is.null(st)) stop("No study '", .study_id_of(study), "' is registered.",
                        call. = FALSE)
  from <- file.path(st$path, study_layout()[["spec"]], ".backup", backup)
  if (length(backup) != 1L || !nzchar(backup) || !dir.exists(from)) {
    stop("No backup '", backup, "'.", call. = FALSE)
  }
  tmp <- tempfile("tflplanner-backup")
  dir.create(tmp)
  file.copy(list.files(from, full.names = TRUE, all.files = TRUE, no.. = TRUE),
            tmp, recursive = TRUE)
  tmp
}

#' @rdname list_spec_backups
#' @export
preview_spec_backup <- function(study, backup, home = tflplanner_home()) {
  tmp <- .backup_copy(study, backup, home)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  preview_spec_import(study, tmp, home)
}

#' @rdname list_spec_backups
#' @export
restore_spec_backup <- function(study, backup, parts = NULL,
                                home = tflplanner_home()) {
  tmp <- .backup_copy(study, backup, home)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  import_spec_files(study, tmp, parts = parts, home = home)
}

# An imported study.yml over the study's own: the incoming one, but the
# study's own ID and fields (and when it was made) kept
.import_study_yml <- function(from, to) {
  # (the incoming file's lines as they are -- its tags and comments -- with
  # the study's own fields' lines in place of its)
  inc <- .study_yml_lines(from)
  own <- .study_yml_lines(to)
  for (k in c(.study_fields(), "created", "updated", "tflplanner")) {
    r <- .yml_key_range(own, k)
    inc <- if (length(r)) .yml_replace(inc, .yml_key_range(inc, k), own[r]) else
      .yml_set_key(inc, k, NULL)
  }
  .study_yml_write(inc, to)
}
