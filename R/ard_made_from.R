# Is an ARD made with the program and the setup an official run would use
# NOW: those the SPEC gives, or the file on disk where it is edited by hand
# and a run keeps it (.edited_state(), R/run_programs.R)?  Its
# definition's fingerprint does not say it: the study's copy of the series'
# ard_methods.yml (a method's defaults, its formats) is in the program's code
# only, that of ard_statistics.yml in study_setup.R's, and the series' R/
# functions in neither.  One rule, asked by every mark and before any kept
# ARD is read (.ard_row_state(), .ard_run_current(), .fig_ard_why(),
# .ard_print()): another code -- its lines as R reads them, not a comment,
# the layout or the banner -- is another ARD.  The files on disk are those of
# the last save: they say what an ARD was made with, not what holds now, but
# for one edited by hand.  One of which a run cannot tell whether it still
# holds ("unknown": the run stops) makes no ARD current.

# An R program as R reads it, one md5: no comments, no layout, and without
# the fingerprint its save_ard() names (compared by itself, any of its
# variants: .ard_hash_variants()).  NA: it does not parse
.code_md5 <- function(lines) {
  # safe: NA is no code's md5: a file on disk that does not parse marks its ARD outdated (a setup file: by its bytes)
  e <- tryCatch(parse(text = lines, keep.source = FALSE, encoding = "UTF-8"), error = function(e) NULL)
  if (is.null(e)) return(NA_character_)
  .md5_lines(unlist(lapply(e, function(x) {
    if (is.call(x) && identical(x[[1L]], quote(save_ard))) x$definition <- NULL
    deparse(x)
  })))
}

# ... of a file, kept while its content is the same
.code_file_cache <- new.env(parent = emptyenv())
.code_file_md5 <- function(f) {
  md5 <- .md5_kept(f)
  if (is.na(md5)) return(NA_character_)
  if (is.null(.code_file_cache[[md5]])) {
    .code_file_cache[[md5]] <- .code_md5(readLines(f, warn = FALSE, encoding = "UTF-8"))
  }
  .code_file_cache[[md5]]
}

# What the reports' ARDs would be made with now, three questions answered
# when asked: `program(id)` (.code_md5() of the report's; NA: its definition
# does not hold, which the fingerprint and the Check tab say; `own`: the
# SPEC's own, which a preview and run_ard() run, edited on disk or not),
# `setup(at)` (.setup_told() of the setup a run would source; `at`: of the
# one in that folder, a run's say) and `series()` (the md5 of the R files the
# setup sources).  An answer is kept with all it is made from: the report's
# definition and code lists by their fingerprint (`now`,
# .ard_hash_variants()), and what is the same for all reports: the study's
# series (methods, statistics, templates, functions), its setup files and
# options, the packages.  The marks ask after every edit: files are read again
# only when their sizes or times are others
.ard_made_cache <- new.env(parent = emptyenv())
.ard_made_now <- function(study, ids, now = .ard_hash_variants(study, ids)) {
  root <- study$path
  open <- identical(.code_context$root, normalizePath(root, "/", mustWork = FALSE))
  in_study <- function(expr) if (open) expr else .with_study_context(root, expr)
  libs <- .libPaths()
  env <- list(root, .files_stamp(c(.series_files(root), file.path(root, .study_setup_files()))),
              study$meta, study$planner$setup, if (open) .code_context$opts, libs, .came_at(libs),
              .code_hash_rec$builds)
  if (!identical(.ard_made_cache$env, env)) {
    rm(list = ls(.ard_made_cache), envir = .ard_made_cache)
    .ard_made_cache$env <- env
  }
  kept <- .ard_made_cache
  once <- function(key, expr) {
    if (is.null(kept[[key]])) kept[[key]] <- in_study(expr)
    kept[[key]]
  }
  # (the sheets cut by report once, when the first program is asked for)
  rows <- NULL
  of <- function(id) (rows <<- rows %||% .ard_code_rows(study$planner))(id)
  files <- stats::setNames(file.path(root, study_layout()[["programs_ard"]], vapply(ids, .ard_prog_name, "")), ids)
  stamp <- NULL
  list(
    program = function(id, own = FALSE) {
      def <- now[[id]][1L]
      if (is.na(def)) return(NA_character_)
      spec <- once(paste("program", id, def), .ard_code_now(study$planner, root, id, def, of))
      if (own) return(spec)
      # (one stat a report; a program is read when its size or time is another)
      stamp <<- stamp %||% .files_stamp(files)
      i <- match(id, ids)
      once(paste("run", id, def, stamp[[2L]][i], format(stamp[[3L]][i], digits = 20L)),
           .ard_code_run(study$planner, root, id, files[[i]], spec, now[[id]], of))
    },
    setup = function(at = NULL) {
      if (is.null(at)) once("setup", .ard_setup_now(study)) else
        once(paste("setup at", at), .setup_told(.study_setup_present(at)))
    },
    series = function() once("series", .setup_series_md5(root)))
}
.series_files <- function(root) {
  list.files(file.path(root, study_layout()[["spec"]], c("templates", "series")), recursive = TRUE, full.names = TRUE)
}

# The .code_md5() of the program a report's definition (`def`: its
# fingerprint) gives now: as an earlier session or the last save worked it
# out (R/program_hashes.R), else made here
.ard_code_now <- function(p, root, id, def, of) {
  .code_hash_pass({
    rec <- .code_hash_key("ard code", id, list(def, root))
    md5 <- .code_hash_get(.ard_code_rec(id), rec)
    if (is.null(md5)) {
      md5 <- .ard_code_made(p, root, id, of(id))
      if (!is.na(md5)) .code_hash_put(.ard_code_rec(id), rec, md5)
    }
    md5
  })
}
.ard_code_rec <- function(id) paste0("ard code:", id)
# ... of the program a run would use: `spec`, or of the file `f` edited by
# hand that it keeps (`prints`: the fingerprints that count as now)
.ard_code_run <- function(p, root, id, f, spec, prints, of) {
  if (is.na(spec) || !file.exists(f) || !is.na(.program_file_hash(f)) ||
      identical(.code_file_md5(f), spec)) return(spec)
  code <- .ard_code_lines(p, root, id, of(id))
  if (.ard_program_state(code, f) != "edited") return(spec)
  switch(.edited_state(f, code, prints = prints), changed = spec,
         kept = .or_na(.code_file_md5(f), "unknown"), "unknown")
}
# a report's own rows of the ARD sheets and the code lists: a function of its ID
.ard_code_rows <- function(p) {
  ard <- .ard_specs_by_report(.ard_sheets_of(p))
  lists <- .ard_rows_by_report(.study_codelists(p))
  function(id) list(ard = ard(id), codelists = lists(id))
}
.ard_code_made <- function(p, root, id, rows = .ard_code_rows(p)(id)) {
  code <- .ard_code_lines(p, root, id, rows)
  if (is.null(code)) NA_character_ else .code_md5(code)
}
.ard_code_lines <- function(p, root, id, rows) {
  # (the report's own rows alone: the whole study's take a second, and
  # another report's, half edited, may not hold.  This one's do not: NULL,
  # the Check tab says why; so for a report without analyses)
  # safe: the Check tab says what does not hold, and a save writes no program; the fingerprint decides the mark
  spec <- tryCatch(.ard_spec(rows$ard), error = function(e) NULL)
  if (NROW(spec$analyses)) .ard_program_or_stop(.with_figures(spec, p), id, root, rows$codelists)
}
# ... kept by a save, which has just written the programs: the files say it
# (.save_ard_programs() leaves each report's file with the code it made, one
# edited by hand written anew, or stops)
.ard_code_keep <- function(p, root, ids) {
  now <- .ard_hash_variants(list(planner = p, path = root), ids)
  .code_hash_pass(for (id in ids) {
    md5 <- .code_file_md5(file.path(root, study_layout()[["programs_ard"]], .ard_prog_name(id)))
    if (is.na(md5) || is.na(now[[id]][1L])) next
    .code_hash_put(.ard_code_rec(id), .code_hash_key("ard code", id, list(now[[id]][1L], root)), md5)
  })
}

# The planner's ARD sheets as a save reads them
.ard_sheets_of <- function(p) {
  a <- p$ard %||% .empty_ard_spec()
  stats::setNames(lapply(names(.ard_sheets()), function(s) .normalize_ard_sheet(a[[s]], s)),
                  names(.ard_sheets()))
}

# The R files of the series the study's setup sources, `<series>/R/<file>`
# and md5
.setup_series_md5 <- function(root) {
  f <- .setup_series_r_files(root)
  stats::setNames(.md5_kept(f), .last_parts(f))
}
.last_parts <- function(p) sub("^.*/([^/]+/[^/]+/[^/]+)$", "\\1", gsub("\\", "/", p, fixed = TRUE))

# The setup files `f` as text "<md5s>|<md5s of their code>": the md5s an ARD
# records (.study_setup_hash()), and those of the same lines as R reads them
.setup_told <- function(f) {
  code <- vapply(f, function(x) .or_na(.code_md5(.setup_ard_lines(x)), .setup_md5(x)), "")
  paste(paste(vapply(f, .setup_md5, ""), collapse = "+"), paste(code, collapse = "+"), sep = "|")
}

# .setup_told() with the study_setup.R the SPEC gives now in the place of the
# one on disk, when its code is another one: the file there is the last
# save's -- but for one edited by hand that a run keeps.  (Asked again when a
# file it is made from changes, not at each edit: a statistic an unsaved edit
# adds is its own report's change, which the fingerprint says.)  Kept for the next session by all it is made from:
# the definition, the setup files there, the series and packages (as
# .ard_code_now(), R/program_hashes.R)
.ard_setup_now <- function(study) {
  .code_hash_pass({
    f <- .study_setup_present(study$path)
    p <- study$planner
    rec <- .code_hash_key("ard setup", "", list(study$path, study$meta, .planner_body(p), p$spec$study,
                                                names(f), .md5_kept(f)))
    x <- .code_hash_get("ard setup", rec)
    if (is.null(x)) .code_hash_put("ard setup", rec, x <- .ard_setup_made(study, f))
    x
  })
}
# ("unknown": edited by hand and the SPEC's is another one since.  The
# banner's checksum is the whole file's: a hand edit of its page part alone
# counts too, beside a change of the setup)
.ard_setup_made <- function(study, f) {
  at <- match("setup", names(f))
  # (none yet, or one of an earlier form, which a save may keep: as it is)
  if (!is.na(at) && !.is_old_setup(f[[at]])) {
    si <- .study_setup_inputs(.study_field_tokens_out(.study_spec_keys(study$planner)))
    tmp <- tempfile(fileext = ".R")
    on.exit(unlink(tmp), add = TRUE)
    code <- study_setup_code(study$meta, study = si$study, ard = si$ard, setup = si$setup)
    .write_lf(code, tmp)
    if (!identical(.code_md5(.setup_ard_lines(tmp)), .code_md5(.setup_ard_lines(f[[at]])))) {
      state <- .ard_program_state(code, f[[at]])
      if (state == "edited") state <- .edited_state(f[[at]], code)
      if (state == "unknown") return(state)
      if (state != "kept") f[[at]] <- tmp
    }
  }
  .setup_told(f)
}
# ... the lines of it an ARD depends on (.setup_md5()'s part)
.setup_ard_lines <- function(f) {
  x <- readLines(f, warn = FALSE, encoding = "UTF-8")
  from <- which(startsWith(x, "# ==== common:"))[1L]
  to <- which(startsWith(x, "# ==== page:"))[1L]
  if (is.na(from) || is.na(to) || to < from) x else x[from:to]
}

# Was the ARD of a report (`r`: its row of ard_status.csv, `root`: its
# folder) made with another setup than now's?  By the md5s it recorded, and
# when those are of the files in `root`, by their code: a comment is no change
.ard_setup_other <- function(r, made, root) {
  rec <- .ard_recorded_setup(r)
  now <- strsplit(made$setup(), "|", fixed = TRUE)[[1L]]
  if (!nzchar(rec) || identical(rec, now[1L])) return(FALSE)
  was <- strsplit(made$setup(root), "|", fixed = TRUE)[[1L]]
  !identical(rec, was[1L]) || !identical(was[2L], now[2L])
}

# Was the ARD of a report in `root` (the study's folder: the working one; a
# run's: that run's) made with something else than `made` (.ard_made_now())
# says?  `r`: its row of ard_status.csv.  By what is there to tell it: the
# run's copy of the program, else the md5 it recorded; the working ARD's
# record (.keep_work_ard()), else the program on disk, one edited by hand
# excepted (nothing says which came first).  Nothing there: FALSE
# (the fingerprint decides; a preview asks R/ard_fresh.R besides)
.ard_made_other <- function(study, id, r, made, root = study$path) {
  now <- made$program(id)
  if ("unknown" %in% c(made$setup(), now)) return(TRUE)
  work <- .is_study_root(study, root)
  was <- if (work) .work_ard_made(study, id)
  if (!is.null(was) && !is.na(now)) return(!identical(was, .ard_made_print(made, id)))
  if (.ard_setup_other(r, made, root)) return(TRUE)
  if (is.na(now)) return(FALSE)
  rel <- file.path(study_layout()[["programs_ard"]], .ard_prog_name(id))
  prog <- file.path(root, rel)
  if (work) return(file.exists(prog) && !identical(.code_file_md5(prog), made$program(id, own = TRUE)))
  s <- .run_record(root, "snapshot.csv", c("path", "md5"), function(d) {
    d$at <- .last_parts(d$path)
    d[grepl("/R/", d$at, fixed = TRUE), , drop = FALSE]
  })
  r <- made$series()
  if (!is.null(s) && length(r) && !identical(s$md5[match(names(r), s$at)], unname(r))) return(TRUE)
  if (!file.exists(prog)) {
    # (a run that kept no copy of its programs: the one on disk, when it is
    # the one that ran)
    x <- .run_record(root, "run.csv", c("part", "output_id", "md5"))
    md5 <- x$md5[x$part %in% "ard" & x$output_id %in% id][1L]
    if (is.null(x) || is.na(md5) || !nzchar(md5)) return(FALSE)
    prog <- file.path(study$path, rel)
    if (!.md5_matches(prog, md5)) return(TRUE)
  }
  !identical(.code_file_md5(prog), now)
}

# A table of a run's folder (`of`: what is kept of it), read again only when
# the file is another one
.run_record_cache <- new.env(parent = emptyenv())
.run_record <- function(root, name, need, of = identity) {
  f <- file.path(root, name)
  i <- file.info(f, extra_cols = FALSE)
  key <- list(i$size, as.numeric(i$mtime))
  if (!identical(.run_record_cache[[f]]$key, key)) {
    d <- .read_run_csv(root, name, need)
    .run_record_cache[[f]] <- list(key = key, d = if (!is.null(d)) of(d))
  }
  .run_record_cache[[f]]$d
}

# The rule's part of .ard_print(), after a "|": what the kept record of the
# working ARD says it was made with (NULL: no record of this very file)
.ard_made_print <- function(made, id, own = FALSE) {
  .md5_lines(c(made$program(id, own), sub("^.*[|]", "", made$setup()), names(made$series()), made$series()))
}
# The study's setup files, all their sections, and the series' R files they
# source, for .ard_print(): a new comment or date in the first is no change
.setup_code_print <- function(root) {
  f <- .study_setup_present(root)
  c(vapply(f, function(x) .or_na(.code_file_md5(x), .md5_kept(x)), ""), .md5_kept(.setup_series_r_files(root, f)))
}
# Is a preview's ARD, made from `was` (its .ard_print()), current?
.ard_print_current <- function(study, id, was) {
  identical(was, .ard_print(study, id, was)) && !identical(.ard_made_now(study, id)$setup(), "unknown")
}
.work_ard_made <- function(study, id) {
  f <- .work_ard_kept(study, id)
  # safe: a record that does not read is none: the ARD is held to the setup it recorded and the program on disk
  was <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL)
  if (is.null(was$print) || !grepl("|", was$print, fixed = TRUE) ||
      !identical(was$md5, .md5_kept(file.path(study$path, .report_ard_rel(id))))) return(NULL)
  sub("^.*[|]", "", was$print)
}
