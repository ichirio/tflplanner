# Is an ARD made with the program and the setup the SPEC gives NOW?  Its
# definition's fingerprint does not say it: the study's copy of the series'
# ard_methods.yml (a method's defaults, its formats) is in the program's code
# only, that of ard_statistics.yml in study_setup.R's, and the series' R/
# functions in neither.  One rule, asked by every mark and before any kept
# ARD is read (.ard_row_state(), .ard_run_current(), .fig_ard_why(),
# .ard_print()): another code -- its lines as R reads them, not a comment,
# the layout or the banner -- is another ARD.  The files on disk are those of
# the last save: they say what an ARD was made with, never what holds now.

# An R program as R reads it, one md5: no comments, no layout, and without
# the fingerprint its save_ard() names (compared by itself, any of its
# variants: .ard_hash_variants()).  NA: it does not parse
.code_md5 <- function(lines) {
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
# does not hold, which the fingerprint and the Check tab say), `setup()`
# (.study_setup_hash() of the setup a save would leave) and `series()` (the
# md5 of the R files the setup sources).  An answer is kept with all it is
# made from: the report's definition and code lists by their fingerprint
# (`now`, .ard_hash_variants()), and what is the same for all reports: the
# study's series (methods, statistics, templates, functions), its setup files
# and options, the packages.  The marks ask after every edit: files are read
# again only when their sizes or times are others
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
  list(
    program = function(id) {
      def <- now[[id]][1L]
      if (is.na(def)) return(NA_character_)
      once(paste("program", id, def), .ard_code_now(study$planner, root, id, def, of))
    },
    setup = function() once("setup", .ard_setup_now(study)),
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
# a report's own rows of the ARD sheets and the code lists: a function of its ID
.ard_code_rows <- function(p) {
  ard <- .ard_specs_by_report(.ard_sheets_of(p))
  lists <- .ard_rows_by_report(.study_codelists(p))
  function(id) list(ard = ard(id), codelists = lists(id))
}
.ard_code_made <- function(p, root, id, rows = .ard_code_rows(p)(id)) {
  # (the report's own rows alone: the whole study's take a second, and
  # another report's, half edited, may not hold.  This one's do not: NA, the
  # Check tab says why)
  spec <- tryCatch(.ard_spec(rows$ard), error = function(e) NULL)
  if (is.null(spec)) return(NA_character_)
  .code_md5(.ard_program_or_stop(.with_figures(spec, p), id, root, rows$codelists))
}
# ... kept by a save, which has just written the programs: the files say it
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

# .study_setup_hash() with the study_setup.R the SPEC gives now in the place
# of the one on disk, when its code is another one: the file there is the
# last save's.  (Asked again when a file it is made from changes, not at each
# edit: a statistic an unsaved edit adds is its own report's change, which
# the fingerprint says.)  Kept for the next session by all it is made from:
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
.ard_setup_made <- function(study, f) {
  md5 <- vapply(f, .setup_md5, "")
  at <- match("setup", names(f))
  # (none yet, or one of an earlier form, which a save may keep: as it is)
  if (!is.na(at) && !.is_old_setup(f[[at]])) {
    si <- .study_setup_inputs(.study_field_tokens_out(.study_spec_keys(study$planner)))
    tmp <- tempfile(fileext = ".R")
    on.exit(unlink(tmp), add = TRUE)
    .write_lf(study_setup_code(study$meta, study = si$study, ard = si$ard, setup = si$setup), tmp)
    if (!identical(.code_md5(.setup_ard_lines(tmp)), .code_md5(.setup_ard_lines(f[[at]])))) {
      md5[[at]] <- .setup_md5(tmp)
    }
  }
  paste(md5, collapse = "+")
}
# ... the lines of it an ARD depends on (.setup_md5()'s part)
.setup_ard_lines <- function(f) {
  x <- readLines(f, warn = FALSE, encoding = "UTF-8")
  from <- which(startsWith(x, "# ==== common:"))[1L]
  to <- which(startsWith(x, "# ==== page:"))[1L]
  if (is.na(from) || is.na(to) || to < from) x else x[from:to]
}

# Was the ARD of a report in `root` (the study's folder: the working one; a
# run's: that run's) made with something else than `made` (.ard_made_now())
# says?  `r`: its row of ard_status.csv.  By what is there to tell it: the
# run's copy of the program, else the md5 it recorded; the working ARD's
# record (.keep_work_ard()), else the program on disk.  Nothing there: FALSE
# (the fingerprint decides; a preview asks R/ard_fresh.R besides)
.ard_made_other <- function(study, id, r, made, root = study$path) {
  if (isTRUE(.setup_changed(.ard_recorded_setup(r), study$path, made$setup()))) return(TRUE)
  now <- made$program(id)
  if (is.na(now)) return(FALSE)
  rel <- file.path(study_layout()[["programs_ard"]], .ard_prog_name(id))
  prog <- file.path(root, rel)
  if (.is_study_root(study, root)) {
    was <- .work_ard_made(study, id)
    if (!is.null(was)) return(!identical(was, .ard_made_print(made, id)))
    return(file.exists(prog) && !identical(.code_file_md5(prog), now))
  }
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
.ard_made_print <- function(made, id) {
  .md5_lines(c(made$program(id), made$setup(), names(made$series()), made$series()))
}
.work_ard_made <- function(study, id) {
  f <- .work_ard_kept(study, id)
  was <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL)
  if (is.null(was$print) || !grepl("|", was$print, fixed = TRUE) ||
      !identical(was$md5, .md5_kept(file.path(study$path, .report_ard_rel(id))))) return(NULL)
  sub("^.*[|]", "", was$print)
}
