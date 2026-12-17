# A study's own copy of the templates it uses (canon 2026-11-19; moved here
# from tflspec, canon 2026-12-01 Q7: copying a standard into a study is
# tflplanner's work, tflspec reads the copy).
#
#   <study>/spec/series/<series>/series.yml            a whole copy; the study
#                                                       changes values: here
#   <study>/spec/series/<series>/templates/<name>.yml  a whole copy of each
#                                                       template the reports use
#   <study>/spec/series/<series>/R/<function>.R        a whole copy of each of the
#                                                       series' own R functions
#                                                       (tflspec#1096), when it has R/
#   <study>/spec/series/<series>/ard_methods.yml ...   a whole copy of each of the
#                                                       company's part SPEC files
#                                                       the series holds beside its
#                                                       series.yml (canon 12-09)
#   <study>/spec/series/<series>/copied.yml            written by these functions
#                                                       only: one entry a copied file
#
# copied.yml, by the file's path in the series folder:
#
#   templates/t_summary.yml:
#     from: {folder: <source>/tflspec_v1, source: package, version: 0.1.0,
#            template: t_summary}
#     at: 2026-11-19 10:00:00
#     md5: 3f9c1a...
#   R/km_curves.R:
#     from: {folder: <source>/acme_v1, source: dir}
#     at: 2026-12-05 10:00:00
#     md5: 8d02e4...
#   series.yml (a series in an installed package):
#     from: {folder: <library>/acme/series/acme_v1, source: installed,
#            package: acme, version: 1.0.0}
#
# `from:` is the source folder, where it was found ("package", "user", "dir",
# "option" or "installed"), tflspec's version for the package's own series, and, for a
# template, the source template's name (another one for a copy made with
# `as`).  `md5` is the file's when it was copied.  When a study is given,
# tflspec reads a series only from its copy (tflspec::tfl_template_resolve()).
#
# The on-disk layout above is the contract with tflspec.  The series are
# found with tflspec::tfl_series_dir(); the small helpers are this file's own.

.copy_name_re <- "^[a-z][a-z0-9_]*$"

.copy_check_name <- function(series, fn) {
  if (!is.character(series) || length(series) != 1L || is.na(series) ||
      !grepl(.copy_name_re, series)) {
    shown <- if (is.character(series) && length(series) == 1L) series else deparse(series)[1L]
    stop(fn, ": series \"", shown, "\" is not a series name (lower-case letters, digits and _, ",
         "starting with a letter).", call. = FALSE)
  }
  invisible(series)
}

# The folders a series is looked for in, in tflspec::tfl_series_dir()'s
# order: `dir`, the option, tflplanner's home (wherever it is), the package's.
.copy_search_dirs <- function(dir = NULL) {
  .series_dir_option()
  c(dir, getOption("tflspec.series_dir"), .home_series_dir(),
    system.file("series", package = "tflspec"))
}

# A series as a study is made with it: a name ("tflspec_v1", in the series
# folders) or a name in an installed package ("acme::acme_v1", as R writes a
# package's function).  list(name, package, dir): `dir` the folder to look in
# first (the package's), NULL for a name alone
.series_pick <- function(x) {
  if (!grepl("::", x, fixed = TRUE)) return(list(name = x))
  p <- sub("::.*$", "", x)
  s <- sub("^.*::", "", x)
  d <- .series_installed_dir(p)
  if (is.null(d) || !file.exists(tflspec::.series_spec_file(file.path(d, s)))) {
    stop("No template series ", s, " in an installed package ", p, ".", call. = FALSE)
  }
  list(name = s, package = p, dir = d)
}
# ... which rows of tfl_series_list() (or of a lister like it) are such a one
.series_is_installed <- function(d) if (is.null(d$source)) rep(FALSE, nrow(d)) else d$source %in% "installed"
# ... the series folder of an installed package, NULL for none
.series_installed_dir <- function(package) {
  d <- if (length(package) == 1L && nzchar(package)) system.file("series", package = package) else ""
  if (nzchar(d)) d
}
# ... the package a series folder is in, NULL for another folder
.series_installed_package <- function(parent) {
  p <- basename(dirname(parent))
  d <- if (basename(parent) == "series" && p != "tflspec") .series_installed_dir(p)
  if (!is.null(d) && normalizePath(d, winslash = "/", mustWork = FALSE) == parent) p
}

# The source folder of a series and where it is from: list(path, source)
# with source "dir", "option", "user" or "package"; NULL when none has it.
.copy_find <- function(series, dir = NULL) {
  .series_dir_option()
  path <- tryCatch(tflspec::tfl_series_dir(series, dir = dir), error = function(e) NULL)
  if (is.null(path)) return(NULL)
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  parent <- dirname(path)
  under <- function(d) {
    d <- d[nzchar(d)]
    length(d) > 0L && any(normalizePath(d, winslash = "/", mustWork = FALSE) == parent)
  }
  pkg <- .series_installed_package(parent)
  if (!is.null(pkg)) return(list(path = path, source = "installed", package = pkg))
  source <- if (under(dir)) "dir" else if (under(.home_series_dir())) "user" else
    if (under(getOption("tflspec.series_dir"))) "option" else
    if (under(system.file("series", package = "tflspec"))) "package" else "user"
  list(path = path, source = source)
}

# The folder of a study's copied series: <study>/spec/series (a spec folder
# given as the study, with defaults.yml or outputs/ in it: its series/)
.copy_root <- function(study_dir) {
  spec <- file.path(study_dir, study_layout()[["spec"]])
  if (!dir.exists(spec) && (file.exists(file.path(study_dir, tflspec::.study_file("defaults"))) ||
                            dir.exists(file.path(study_dir, tflspec::.study_file("outputs"))))) {
    spec <- study_dir
  }
  file.path(spec, tflspec::.study_file("series"))
}

.copy_check_dir <- function(study_dir, fn) {
  if (!is.character(study_dir) || length(study_dir) != 1L || is.na(study_dir) ||
      !dir.exists(study_dir)) {
    stop(fn, ": no study folder ", paste(as.character(study_dir), collapse = ", "), ".",
         call. = FALSE)
  }
  normalizePath(study_dir, winslash = "/", mustWork = TRUE)
}

# "<series>/<name>" -> c(series, template), checked
.copy_tpl_id <- function(id, fn) {
  if (!is.character(id) || length(id) != 1L || is.na(id) || !grepl("^[^/]+/[^/]+$", id)) {
    stop(fn, ": template ", encodeString(as.character(id)[1L], quote = "\""),
         ": write <series>/<name>, e.g. \"tflspec_v1/t_summary\".", call. = FALSE)
  }
  s <- sub("/.*$", "", id)
  t <- sub("^.*/", "", id)
  .copy_check_name(s, fn)
  if (!grepl(.copy_name_re, t)) {
    stop(fn, ": template \"", id, "\": a template's name is lower-case letters, digits and _, ",
         "starting with a letter.", call. = FALSE)
  }
  c(series = s, template = t)
}

# the next step for a template the study has not copied
.copy_hint <- function(study_dir, id) {
  sprintf("tfl_copy_templates(\"%s\", \"%s\")", study_dir, id)
}

# The sentence tflspec gives for a template retired from its series ("" for
# any other): tflspec keeps the list of retired templates.
.copy_retired_note <- function(template) {
  tryCatch(.tflspec_fn(".series_retired_note")(template), error = function(e) "")
}

.copy_md5 <- function(f) unname(as.character(tools::md5sum(f)))

# ---- a series' own R functions (tflspec#1096) -----------------------------------

# The R/ folder of a series' source at `path` (its series.yml's folder), as
# tflspec reads it (tfl_series_read()'s `r_dir`: R/ beside it, or ../R when
# the folder is a package source's inst/).  NULL when there is none, or for
# a tflspec that reads no series functions (then nothing of R/ is copied).
# An installed package has none: its functions are called from the
# package.  A series tflspec cannot read has none here (the study's read
# of its copy says why).
.copy_r_dir <- function(path) {
  if (is.null(path)) return(NULL)
  d <- tryCatch(tflspec::tfl_series_read(basename(path), dir = dirname(path))$r_dir,
                error = function(e) NULL)
  if (is.character(d) && length(d) == 1L && !is.na(d)) d
}

# the R files of an R/ folder, sorted: those tflspec reads and a study's
# setup sources
.copy_r_files <- function(dir) {
  if (is.null(dir)) return(character())
  sort(list.files(dir, "[.][Rr]$", full.names = TRUE))
}

# an R file's key in copied.yml ("R/km_curves.R"), and whether a key is one
.copy_r_key <- function(f) paste0("R/", basename(f))
.copy_is_r_key <- function(key) startsWith(key, "R/")

# The source of an R file's copy (`key`, "R/<file>") in the source folder
# `folder`: in its R/ (.copy_r_dir()), else where R/ would be
.copy_r_source <- function(folder, key) {
  d <- .copy_r_dir(folder) %||%
    file.path(if (identical(basename(folder), "inst")) dirname(folder) else folder, "R")
  file.path(d, sub("^R/", "", key))
}

# ---- the company's part SPEC files a series holds (canon 12-09) ---------------

# The part SPEC files a company series holds beside its series.yml, as they
# are (tflspec's part files, tflspec 4-9-6): the study's copy of the series
# takes them with it, and tflplanner reads the study's copy (.study_part()).
# The company standards' workbook goes the same way, as it is: its settings
# sheet (listing_type) is what the study's programs read of it.
.copy_part_files <- c("options.yml", "ard_methods.yml", "ard_statistics.yml",
                      "code_templates.yml", "setup_code.yml", "company_standards.xlsx")

# whether a copied.yml key is a part file's ("ard_methods.yml")
.copy_is_part_key <- function(key) key %in% .copy_part_files

# "<series>/ard_methods.yml": a part file's id, as tfl_template_status()
# lists it and tfl_template_diff() / tfl_recopy_templates() take it; the
# series' own file, "<series>/series.yml", too (its `values:`, #1134)
.copy_is_part_id <- function(id) {
  is.character(id) && length(id) == 1L && !is.na(id) && grepl("^[^/]+/[^/]+$", id) &&
    (.copy_is_part_key(sub("^[^/]+/", "", id)) ||
       identical(sub("^[^/]+/", "", id), tflspec::.series_spec_file()))
}

# The part files of series `s` the study's copy takes: each one beside the
# source's series.yml (`src`, .copy_source(); NULL: none found) the copy
# has not, copied and recorded as series.yml is; those it has, "present".
# Gives list(entries, rows).
.copy_part_series <- function(root, s, entries, src) {
  rows <- list()
  if (is.null(src)) return(list(entries = entries, rows = rows))
  for (key in .copy_part_files) {
    from <- file.path(src$path, key)
    if (!file.exists(from)) next
    dest <- file.path(root, s, key)
    if (file.exists(dest)) {
      rows[[length(rows) + 1L]] <- .copied_row(s, key, dest, .copied_from_file(entries[[key]], key),
                                               .copy_md5(dest), "present")
    } else {
      entries[[key]] <- .copied_copy(from, dest, src)
      rows[[length(rows) + 1L]] <- .copied_row(s, key, dest, from, entries[[key]]$md5, "copied")
    }
  }
  list(entries = entries, rows = rows)
}

# "<series>/R/<file>.R": an R file's id, as tfl_template_status() lists it
# and tfl_template_diff() / tfl_recopy_templates() take it
.copy_is_r_id <- function(id) {
  is.character(id) && length(id) == 1L && !is.na(id) && grepl("^[^/]+/R/[^/]+[.][Rr]$", id)
}

# The R files of series `s` the study's copy takes: each one of its
# source's R/ (`src`, .copy_source(); NULL: none found) the copy has not,
# copied and recorded as series.yml is; those it has, "present".  Only with
# a copy's series.yml that names the series' `package:` (the one copied
# now, or the study's own already there): tflspec reads a series with R
# functions only with one (tflspec#1102), so a study whose copy of
# series.yml has none keeps its copy as it is, with no R/.  Gives
# list(entries, rows).
.copy_r_series <- function(root, s, entries, src) {
  rows <- list()
  if (!.copy_names_package(tflspec::.series_spec_file(file.path(root, s)))) {
    return(list(entries = entries, rows = rows))
  }
  for (f in if (!is.null(src)) .copy_r_files(.copy_r_dir(src$path))) {
    key <- .copy_r_key(f)
    dest <- file.path(root, s, key)
    if (file.exists(dest)) {
      rows[[length(rows) + 1L]] <- .copied_row(s, key, dest, .copied_from_file(entries[[key]], key),
                                               .copy_md5(dest), "present")
    } else {
      entries[[key]] <- .copied_copy(f, dest, src)
      rows[[length(rows) + 1L]] <- .copied_row(s, key, dest, f, entries[[key]]$md5, "copied")
    }
  }
  list(entries = entries, rows = rows)
}

# Each series copy of a study whose series.yml names its package: the R
# files of its source's R/ it has not, copied and recorded (.copy_r_series()),
# as tfl_copy_templates() takes them.  For a copy written whole from
# another study's (.study_series_copy()), which may have none: R/ comes
# with a series.yml that names `package:`.  The copies' records are written
# again only when a file is copied.
.copy_r_fill <- function(study_dir) {
  root <- .copy_root(study_dir)
  for (s in list.dirs(root, full.names = FALSE, recursive = FALSE)) {
    if (!file.exists(tflspec::.series_spec_file(file.path(root, s)))) next
    entries <- .copied_read(root, s)
    src <- tryCatch(.copy_source(s, entries), error = function(e) NULL)
    r <- .copy_r_series(root, s, entries, src)
    pa <- .copy_part_series(root, s, r$entries, src)
    if (any(vapply(c(r$rows, pa$rows), function(x) identical(x$status, "copied"), NA))) {
      .copied_write(root, s, pa$entries)
    }
  }
  invisible()
}

# Whether the series.yml at `f` names the R package of the series'
# functions (`package:`, one name)
.copy_names_package <- function(f) {
  if (!file.exists(f)) return(FALSE)
  p <- tryCatch(yaml::read_yaml(f)$package, error = function(e) NULL)
  is.character(p) && length(p) == 1L && !is.na(p) && nzchar(p)
}

# A template's source as a copy under the name `name` holds it: its bytes,
# its own `name:` line (PR-3a: a definition names itself, its file's name)
# saying `name` -- the source as it is when `name` is NULL or the same.
# What the copy is written from and compared with (.copied_copy(),
# .copied_state(), tfl_template_diff()).
.copy_source_bytes <- function(from, name = NULL) {
  b <- readBin(from, "raw", file.size(from))
  if (is.null(name)) return(b)
  txt <- rawToChar(b)
  Encoding(txt) <- "UTF-8"
  m <- regexpr("(^|\n)name:[^\r\n]*", txt, perl = TRUE)
  if (m < 0L) return(b)
  hit <- regmatches(txt, m)
  lead <- if (startsWith(hit, "\n")) "\n" else ""
  if (identical(hit, paste0(lead, "name: ", name))) return(b)
  regmatches(txt, m) <- paste0(lead, "name: ", name)
  charToRaw(enc2utf8(txt))
}

# The md5 of the source as a copy named `name` holds it
.copy_source_md5 <- function(from, name = NULL) {
  if (is.null(name)) return(.copy_md5(from))
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  writeBin(.copy_source_bytes(from, name), f)
  .copy_md5(f)
}

# The name a copy says in its `name:` when it differs from its source's
# file (a copy under another name, `as =`); NULL when it is the source's
.copy_new_name <- function(key_name, template) {
  if (!is.null(template) && !is.na(key_name) && !identical(key_name, template)) key_name
}

# A YAML file read as UTF-8, its tags (!series, !study, !r, ...) as their
# values
.copy_yaml_read <- function(f) {
  keep <- function(x) x
  txt <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  yaml::yaml.load(txt, handlers = list(r = keep, series = keep, study = keep, fixed = keep,
                                       unset = function(x) NULL))
}

# the series/template pairs that report SPECs name (`template: name: s/t`)
.copy_templates_used <- function(files) {
  found <- list()
  walk <- function(v) {
    if (!is.list(v)) return(invisible())
    tp <- if (!is.null(names(v)) && "template" %in% names(v)) v[["template"]]
    # (one name, or several: [<series>/page_standard, <series>/style_table])
    nm <- if (is.list(tp)) unlist(tp$name, use.names = FALSE)
    if (is.character(nm) && length(nm) && all(grepl("^[^/]+/[^/]+$", nm))) {
      found[[length(found) + 1L]] <<- nm
    }
    for (e in v) walk(e)
    invisible()
  }
  for (f in files) walk(.copy_yaml_read(f))
  u <- unique(unlist(found))
  if (!length(u)) return(data.frame(series = character(), template = character()))
  data.frame(series = sub("/.*$", "", u), template = sub("^.*/", "", u))
}

# ---- copied.yml ---------------------------------------------------------------

.copied_path <- function(root, series) file.path(root, series, "copied.yml")

.copied_read <- function(root, series) {
  f <- .copied_path(root, series)
  if (!file.exists(f)) return(list())
  y <- .copy_yaml_read(f)
  if (is.null(y) || !length(y)) list() else y
}

.copied_write <- function(root, series, entries) {
  f <- .copied_path(root, series)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  body <- if (length(entries)) yaml::as.yaml(entries[order(names(entries))]) else "{}\n"
  con <- file(f, open = "wb")
  on.exit(close(con), add = TRUE)
  writeLines(c("# copied.yml: written by tflplanner (tfl_copy_templates(), tfl_recopy_templates());",
               "# do not edit by hand.", sub("\n$", "", enc2utf8(body))), con, sep = "\n", useBytes = TRUE)
  invisible(f)
}

# the source file an entry was copied from (NA when the entry has none)
.copied_from_file <- function(entry, key) {
  folder <- entry$from$folder
  if (is.null(folder)) return(NA_character_)
  if (identical(key, tflspec::.series_spec_file())) return(tflspec::.series_spec_file(folder))
  if (.copy_is_r_key(key)) return(.copy_r_source(folder, key))
  if (.copy_is_part_key(key)) return(file.path(folder, key))
  tflspec::.series_template_file(folder, entry$from$template %||% .copied_key_name(key))
}

# "templates/t_summary.yml" -> "t_summary" (an R file's key,
# "R/km_curves.R", as it is)
.copied_key_name <- function(key) {
  sub(paste0("^", tflspec::.series_templates_dir(), "/(.*)[.]yml$"), "\\1", key)
}

# The source of a study's series now: `dir` first, then the folder it was
# copied from when that was a folder given (source "dir"), then the
# option, tflplanner's home and the package (.copy_find()).
.copy_source <- function(series, entries, dir = NULL) {
  e <- entries[[tflspec::.series_spec_file()]]
  if (is.null(dir) && identical(e$from$source, "installed")) {
    # (that package's only: gone, no other source of the name stands for it)
    d <- .copied_package_dir(entries)
    if (is.null(d) || !file.exists(tflspec::.series_spec_file(file.path(d, series)))) return(NULL)
    return(.copy_find(series, d))
  }
  rec <- if (identical(e$from$source, "dir") && !is.null(e$from$folder)) dirname(e$from$folder)
  .copy_find(series, unique(c(dir, rec)))
}

# ... the series folder of the installed package a copy is from (where that
# package is now, not where it was), NULL for a copy from a series folder
.copied_package_dir <- function(entries) {
  fr <- entries[[tflspec::.series_spec_file()]]$from
  if (identical(fr$source, "installed")) .series_installed_dir(fr$package)
}

# stops: no source of series `s` in the series folders
.copy_no_series <- function(fn, s, dir = NULL) {
  dirs <- .copy_search_dirs(dir)
  stop(fn, ": no series \"", s, "\" in the series folders (", s, "/series.yml in ",
       paste(dirs[nzchar(dirs)], collapse = ", "), ").", call. = FALSE)
}

# copies `from` to `to` (over it) and gives the copy's copied.yml entry
.copied_copy <- function(from, to, src, template = NULL, as = NULL) {
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  if (is.null(as)) {
    if (!isTRUE(file.copy(from, to, overwrite = TRUE, copy.date = FALSE))) {
      stop("cannot copy ", from, " to ", to, ".", call. = FALSE)
    }
  } else {
    # (a copy under another name says its name: tflspec reads a
    # definition's `name:` as its file's)
    writeBin(.copy_source_bytes(from, as), to)
  }
  fr <- list(folder = src$path, source = src$source)
  if (identical(src$source, "package")) fr$version <- as.character(utils::packageVersion("tflspec"))
  if (identical(src$source, "installed")) {
    fr$package <- src$package
    fr$version <- as.character(utils::packageVersion(src$package))
  }
  if (!is.null(template)) fr$template <- template
  list(from = fr, at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), md5 = .copy_md5(to))
}

# Keeps the study's file `to` before `from` is copied over it: in
# <spec>/.backup/<yyyymmdd-HHMMSS>/<its path under spec/> (a second one in
# the same second gets -2, -3, ...), so a later backup never replaces an
# earlier one.  Gives the kept file's path, or NULL when there is no `to`
# or its content is the same as `from`'s.
.copied_backup <- function(from, to, spec_dir) {
  if (!file.exists(to) || identical(.copy_md5(to), .copy_md5(from))) return(NULL)
  rel <- substr(to, nchar(spec_dir) + 2L, nchar(to))
  base <- file.path(spec_dir, ".backup", format(Sys.time(), "%Y%m%d-%H%M%S"))
  dir <- base
  n <- 1L
  while (file.exists(file.path(dir, rel))) {
    n <- n + 1L
    dir <- paste0(base, "-", n)
  }
  kept <- file.path(dir, rel)
  dir.create(dirname(kept), recursive = TRUE, showWarnings = FALSE)
  if (!isTRUE(file.copy(to, kept, copy.date = TRUE))) {
    stop("cannot keep ", to, " in ", kept, " before copying over it.", call. = FALSE)
  }
  kept
}

.copied_row <- function(series, template, file, from, md5, status) {
  data.frame(series = series, template = template, file = file, from = from, md5 = md5,
             status = status, stringsAsFactors = FALSE)
}

.copied_rows <- function(rows) {
  if (length(rows)) return(do.call(rbind, rows))
  data.frame(series = character(), template = character(), file = character(),
             from = character(), md5 = character(), status = character(),
             stringsAsFactors = FALSE)
}

# a copied file's state against its entry and its source file
.copied_state <- function(copy, source, md5, name = NULL) {
  if (is.na(source) || !file.exists(source)) return("source_missing")
  now <- if (file.exists(copy)) .copy_md5(copy) else NA_character_
  study <- !identical(now, md5)
  src <- !identical(.copy_source_md5(source, name), md5)
  if (study && src) "both_changed" else if (study) "study_changed" else if (src) "source_changed" else "same"
}

#' Copy the templates a study uses into the study
#'
#' A study reads its templates from its own copy, never from the source
#' folders (the company's series and tflspec's own,
#' [tflspec::tfl_series_dir()]).  `tfl_copy_templates()` copies a series's
#' `series.yml` (once) and each template asked for, whole, into
#' `<study_dir>/spec/series/<series>/series.yml` and
#' `<study_dir>/spec/series/<series>/templates/<name>.yml`, and records in
#' `<study_dir>/spec/series/<series>/copied.yml` (written by these
#' functions only) where each file came from (the source folder, `package`,
#' `user`, `dir`, `option` or `installed`, tflspec's version for the package's
#' series, and the package and its version for an installed package's), when,
#' and its md5.  It never overwrites a file the study has.
#'
#' A series with R functions of its own (`R/` beside its `series.yml`, or
#' `../R` when `series.yml` is in a package source's `inst/`: the functions
#' its templates' cards call, [tflspec::tfl_series_read()]) has them copied
#' with its `series.yml`, each R file whole, into
#' `<study_dir>/spec/series/<series>/R/`, and recorded the same way (the
#' key `R/<file>.R`); the study's programs `source()` that copy.  They are
#' copied only with a `series.yml` that names the series' `package:` (the
#' one copied, or the study's copy already there): a study whose copy of
#' `series.yml` names none keeps its copy as it is, with no `R/`.  A series
#' installed as a package has no R files there: its functions are called
#' from the package, and nothing is copied.
#'
#' A company series holds its part SPEC files beside its `series.yml`
#' (`options.yml`, `ard_methods.yml`, `ard_statistics.yml`,
#' `code_templates.yml`, `setup_code.yml`: tflspec's part files, and the
#' company standards' workbook `company_standards.xlsx`, each as it is).  Each one it has is copied with its `series.yml`, whole, into
#' `<study_dir>/spec/series/<series>/`, and recorded the same way (the key
#' is the file's name).  While the study is open, tflplanner reads the ARD
#' methods, the ARD statistics, the code templates and the settings
#' (`listing_type`) from that copy (the built-in ones when the copy has
#' none), not from the company standards.
#'
#' With `series`, it copies each series named whole: its `series.yml`, its
#' R files and every template in its `templates/` folder, from the same
#' source and with the same record as one template.  Files the study has already are kept
#' as they are (`"present"`).  `series` and `templates` together copy both
#' (each file once); with `series` and no `templates`, no other template is
#' copied.
#'
#' The study changes a template by editing its copy, and a series's values
#' in its copy's `values:` ([tfl_series_values_set()]).  A report SPEC
#' names a template as `template: name: tflspec_v1/t_summary`; a
#' report that names a template the study has not copied stops (in
#' tflspec), with the call that copies it.  With `as`, a template is copied
#' under a new name: a template of this study only (`copied.yml` keeps the
#' original's name).
#'
#' When a source changes, `tfl_template_status()` lists each copied file's
#' state, `tfl_template_diff()` shows a copy's lines against its source,
#' and `tfl_recopy_templates()` copies the chosen templates again (the
#' study's own edits of them are replaced, with a warning; the file as it
#' was is kept under `spec/.backup/`).  An R file is named as they list
#' it, `"<series>/R/<file>.R"`.
#'
#' @param study_dir The study folder (holds `study.yml` and `spec/`).
#' @param templates Template ids, `"<series>/<name>"` (and, to
#'   `tfl_recopy_templates()`, a part file's or the series' own file's,
#'   `"<series>/series.yml"`, as `tfl_template_status()` names it).  `NULL`
#'   (`tfl_copy_templates()`): every template the report SPECs
#'   (`spec/outputs/*.yml`) name that the study has not copied yet; with
#'   `series`, none.
#' @param as A new name for the copy (one template only, not with
#'   `series`): a template of this study only.
#' @param dir A folder (or folders) of series, looked in first for the
#'   source, as [tflspec::tfl_series_dir()] does.  For a series in an
#'   installed package: `system.file("series", package = "<package>")`.
#' @param series Series names (`"tflspec_v1"`): each is copied whole, its
#'   `series.yml`, its R files and all its templates.  `NULL`: none.
#' @param template One template id, `"<series>/<name>"` (or an R file's,
#'   `"<series>/R/<file>.R"`, a part file's, or `"<series>/series.yml"`).
#' @return `tfl_copy_templates()` and `tfl_recopy_templates()`: a data
#'   frame, one row a file -- `series`, `template` (the copy's name; `NA`
#'   for `series.yml`; `R/<file>.R` for one of the series' R files; the
#'   file's name for a part file, `ard_methods.yml`),
#'   `file` (the study's copy), `from` (the source file),
#'   `md5` (the copy's) and `status` (`"copied"` or `"present"`, already in
#'   the study and left as it is; `"recopied"`).
#'
#'   `tfl_template_status()`: a data frame, one row a copied file --
#'   `series`, `template` (`series.yml` for the series' own file, `R/<file>.R`
#'   for an R file, the file's name for a part file: `series` and
#'   `template` make the id the other functions take), `file`, `from`,
#'   `copied_at` and `status`: `"same"`, `"source_changed"` (the source's
#'   md5 differs from `copied.yml`), `"study_changed"` (the copy's md5
#'   differs from `copied.yml`), `"both_changed"` or `"source_missing"`.
#'
#'   `tfl_template_diff()`: the lines of the copy against the current
#'   source, in unified style: `"--- copy"`, `"+++ source"`, then each line
#'   starting with `" "` (in both), `"-"` (the copy's only) or `"+"` (the
#'   source's only).
#' @seealso [tfl_series_values_set()], [tflspec::tfl_template_resolve()],
#'   [tflspec::tfl_series_list()]
#' @examples
#' study <- tempfile("study")
#' dir.create(file.path(study, "spec", "outputs"), recursive = TRUE)
#' writeLines(c("id: T-1", "kind: table", "template:", "  name: tflspec_v1/t_summary",
#'              "  analysis: {by: TRT01A, continuous: [AGE]}"),
#'            file.path(study, "spec", "outputs", "T-1.yml"))
#' tfl_copy_templates(study)[, c("series", "template", "status")]
#' tfl_copy_templates(study, "tflspec_v1/t_summary", as = "summary_wide")$status
#' tfl_template_status(study)[, c("template", "status")]
#'
#' # a whole series; the files the study has already are kept
#' table(tfl_copy_templates(study, series = "tflspec_v1")$status)
#'
#' # the study edits its copy; the copy now differs from the source
#' f <- file.path(study, "spec", "series", "tflspec_v1", "templates", "t_summary.yml")
#' writeLines(c(readLines(f), "# the study's note"), f)
#' tfl_template_status(study)$status
#' tail(tfl_template_diff(study, "tflspec_v1/t_summary"), 2)
#' suppressWarnings(tfl_recopy_templates(study, "tflspec_v1/t_summary"))$status
#' unlink(study, recursive = TRUE)
#' @export
tfl_copy_templates <- function(study_dir, templates = NULL, as = NULL, dir = NULL,
                               series = NULL) {
  fn <- "tfl_copy_templates()"
  study_dir <- .copy_check_dir(study_dir, fn)
  root <- .copy_root(study_dir)
  if (!is.null(series)) {
    if (!is.character(series) || anyNA(series)) {
      stop(fn, ": `series` is series names, e.g. \"tflspec_v1\".", call. = FALSE)
    }
    if (!is.null(as)) {
      stop(fn, ": `as` names the copy of one template in `templates`; not with `series`.",
           call. = FALSE)
    }
    series <- unique(series)
    for (s in series) .copy_check_name(s, fn)
  }
  if (is.null(templates) && is.null(series)) {
    reports <- list.files(file.path(dirname(root), "outputs"), "\\.ya?ml$",
                          full.names = TRUE, recursive = TRUE)
    used <- .copy_templates_used(reports)
    templates <- if (nrow(used)) paste0(used$series, "/", used$template) else character()
  }
  templates <- templates %||% character()
  if (!is.character(templates)) stop(fn, ": `templates` is template ids, \"<series>/<name>\".", call. = FALSE)
  # a whole series: every template in its source's templates/ (found as
  # one template's source is, below)
  for (s in series) {
    src <- .copy_source(s, .copied_read(root, s), dir)
    if (is.null(src)) .copy_no_series(fn, s, dir)
    tpl <- sub("[.]yml$", "", list.files(tflspec::.series_templates_dir(src$path), "[.]yml$"))
    tpl <- sort(tpl[grepl(.copy_name_re, tpl)])
    if (!length(tpl)) {
      stop(fn, ": series ", s, " has no templates (no ", tflspec::.series_template_file(src$path, "<name>"),
           ").", call. = FALSE)
    }
    templates <- c(templates, paste0(s, "/", tpl))
  }
  # (a report's several, "<series>/<a>+<b>", as tflspec reads them: each one)
  templates <- unique(unlist(lapply(templates, function(id) {
    if (!is.character(id) || length(id) != 1L || is.na(id) || !grepl("+", id, fixed = TRUE)) return(id)
    paste0(sub("/.*$", "", id), "/", strsplit(sub("^[^/]*/", "", id), "+", fixed = TRUE)[[1L]])
  }), use.names = FALSE))
  if (!is.null(as)) {
    if (length(templates) != 1L) {
      stop(fn, ": `as` names the copy of one template; give one in `templates`.", call. = FALSE)
    }
    if (!is.character(as) || length(as) != 1L || is.na(as) || !grepl(.copy_name_re, as)) {
      stop(fn, ": `as` is a template's name: lower-case letters, digits and _, starting with a ",
           "letter.", call. = FALSE)
    }
  }
  # (each template's `extends:` chain comes with it: tflspec reads a copied
  # template's parents in the study's copy of its series)
  asked <- templates
  templates <- .copy_with_parents(templates, root, dir, fn)
  rows <- list()
  seen <- character()
  for (id in templates) {
    p <- .copy_tpl_id(id, fn)
    s <- p[["series"]]
    t <- p[["template"]]
    to <- if (!is.null(as) && identical(id, asked[[1L]])) as else t
    entries <- .copied_read(root, s)
    src <- NULL
    source_of <- function() {
      if (is.null(src)) src <<- .copy_source(s, entries, dir)
      if (is.null(src)) .copy_no_series(fn, s, dir)
      src
    }
    if (!s %in% seen) {
      seen <- c(seen, s)
      dest <- tflspec::.series_spec_file(file.path(root, s))
      if (file.exists(dest)) {
        e <- entries[[tflspec::.series_spec_file()]]
        rows[[length(rows) + 1L]] <- .copied_row(s, NA_character_, dest, .copied_from_file(e, tflspec::.series_spec_file()),
                                                 .copy_md5(dest), "present")
      } else {
        sc <- source_of()
        from <- tflspec::.series_spec_file(sc$path)
        entries[[tflspec::.series_spec_file()]] <- .copied_copy(from, dest, sc)
        rows[[length(rows) + 1L]] <- .copied_row(s, NA_character_, dest, from, entries[[tflspec::.series_spec_file()]]$md5,
                                                 "copied")
      }
      # (its own R functions, R/: each file the copy has not, tflspec#1096;
      # a source not found copies none)
      if (is.null(src)) src <- .copy_source(s, entries, dir)
      r_files <- .copy_r_series(root, s, entries, src)
      entries <- r_files$entries
      rows <- c(rows, r_files$rows)
      # (the company's part SPEC files beside its series.yml, canon 12-09)
      parts <- .copy_part_series(root, s, entries, src)
      entries <- parts$entries
      rows <- c(rows, parts$rows)
    }
    key <- file.path(tflspec::.series_templates_dir(), paste0(to, ".yml"))
    dest <- file.path(root, s, key)
    if (file.exists(dest)) {
      rows[[length(rows) + 1L]] <- .copied_row(s, to, dest, .copied_from_file(entries[[key]], key),
                                               .copy_md5(dest), "present")
    } else {
      sc <- source_of()
      from <- tflspec::.series_template_file(sc$path, t)
      if (!file.exists(from)) {
        note <- .copy_retired_note(paste0(s, "/", t))
        stop(fn, ": no template ", s, "/", t, " in series ", s, " (no ", from, ").",
             if (nzchar(note)) paste0(" ", note, "."), call. = FALSE)
      }
      entries[[key]] <- .copied_copy(from, dest, sc, template = t, as = .copy_new_name(to, t))
      rows[[length(rows) + 1L]] <- .copied_row(s, to, dest, from, entries[[key]]$md5, "copied")
    }
    .copied_write(root, s, entries)
  }
  out <- .copied_rows(rows)
  if (nrow(out)) out$file <- normalizePath(out$file, winslash = "/", mustWork = TRUE)
  out
}

# The templates a copy takes: each one asked for, then the definitions its
# `extends:` chain names in the same series (every parent of a list) (PR-3a: a template extends a
# style or another layout of its series folder), each once.  The chain is
# read in the source (the series' folder); a parent the study has already
# is left as it is by the copy.
.copy_with_parents <- function(templates, root, dir, fn) {
  out <- character()
  todo <- templates
  while (length(todo)) {
    id <- todo[[1L]]
    todo <- todo[-1L]
    if (id %in% out) next
    out <- c(out, id)
    p <- .copy_tpl_id(id, fn)
    src <- .copy_source(p[["series"]], .copied_read(root, p[["series"]]), dir)
    f <- if (!is.null(src)) tflspec::.series_template_file(src$path, p[["template"]])
    ext <- if (!is.null(f) && file.exists(f)) .copy_extends_of(f)
    if (!is.null(ext)) todo <- c(todo, paste0(p[["series"]], "/", ext))
  }
  out
}

# A definition file's `extends:` (a top-level key): the names of the
# definitions of the same series it extends, in the order written -- one
# name, or a list of them (canon 12-07: several parents whose steps do not
# overlap), written `[a, b]` or as a block of `- a` lines; NULL when it has
# none.  Read as text: a definition holds tags (!r ...) a plain YAML read
# does not know.
.copy_extends_of <- function(file) {
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  at <- grep("^extends:", lines)
  if (!length(at)) return(NULL)
  bare <- function(v) gsub("^[\"']|[\"']$", "", trimws(sub("#.*$", "", v)))
  v <- bare(sub("^extends:", "", lines[[at[[1L]]]]))
  v <- if (!nzchar(v)) {
    # (a block list: the `- name` lines below it)
    rest <- lines[-seq_len(at[[1L]])]
    end <- which(!grepl("^\\s*(-.*)?(#.*)?$", rest))
    rest <- rest[seq_len(if (length(end)) end[[1L]] - 1L else length(rest))]
    bare(sub("^\\s*-", "", grep("^\\s*-", rest, value = TRUE)))
  } else if (grepl("^\\[.*\\]$", v)) {
    bare(strsplit(sub("^\\[(.*)\\]$", "\\1", v), ",", fixed = TRUE)[[1L]])
  } else v
  v <- v[grepl(.copy_name_re, v)]
  if (length(v)) v
}

#' @rdname tfl_copy_templates
#' @export
tfl_template_status <- function(study_dir, dir = NULL) {
  fn <- "tfl_template_status()"
  study_dir <- .copy_check_dir(study_dir, fn)
  root <- .copy_root(study_dir)
  rows <- list()
  series <- if (dir.exists(root)) sort(list.dirs(root, full.names = FALSE, recursive = FALSE)) else character()
  for (s in series) {
    entries <- .copied_read(root, s)
    if (!length(entries)) next
    src <- .copy_source(s, entries, dir)
    keys <- names(entries)
    keys <- c(intersect(tflspec::.series_spec_file(), keys), sort(setdiff(keys, tflspec::.series_spec_file())))
    for (key in keys) {
      e <- entries[[key]]
      copy <- file.path(root, s, key)
      is_series <- identical(key, tflspec::.series_spec_file())
      source <- if (is.null(src)) NA_character_ else if (is_series) tflspec::.series_spec_file(src$path) else
        if (.copy_is_r_key(key)) .copy_r_source(src$path, key) else
        if (.copy_is_part_key(key)) file.path(src$path, key) else
        tflspec::.series_template_file(src$path, e$from$template %||% .copied_key_name(key))
      rows[[length(rows) + 1L]] <- data.frame(
        series = s, template = if (is_series) key else .copied_key_name(key),
        file = normalizePath(copy, winslash = "/", mustWork = FALSE),
        from = .copied_from_file(e, key), copied_at = as.character(e$at %||% NA_character_),
        status = .copied_state(copy, source, as.character(e$md5 %||% NA_character_),
                               if (!is_series) .copy_new_name(.copied_key_name(key), e$from$template)),
        stringsAsFactors = FALSE)
    }
  }
  if (length(rows)) return(do.call(rbind, rows))
  data.frame(series = character(), template = character(), file = character(),
             from = character(), copied_at = character(), status = character(),
             stringsAsFactors = FALSE)
}

# a copied template: its series, name, copy, entries and current source file
.copy_copied_tpl <- function(study_dir, template, fn) {
  if (.copy_is_r_id(template) || .copy_is_part_id(template)) {
    return(.copy_copied_r(study_dir, template, fn))
  }
  p <- .copy_tpl_id(template, fn)
  root <- .copy_root(study_dir)
  key <- paste0("templates/", p[["template"]], ".yml")
  entries <- .copied_read(root, p[["series"]])
  copy <- file.path(root, p[["series"]], key)
  if (is.null(entries[[key]]) || !file.exists(copy)) {
    stop(fn, ": template ", template, " is not copied into the study: ",
         .copy_hint(study_dir, template), ".", call. = FALSE)
  }
  src <- .copy_source(p[["series"]], entries)
  source <- if (is.null(src)) NA_character_ else
    tflspec::.series_template_file(src$path, entries[[key]]$from$template %||% p[["template"]])
  if (is.na(source) || !file.exists(source)) {
    note <- .copy_retired_note(paste0(p[["series"]], "/", entries[[key]]$from$template %||% p[["template"]]))
    stop(fn, ": the source of template ", template, " is missing (",
         .copied_from_file(entries[[key]], key), ").",
         if (nzchar(note)) paste0(" ", note, "."), call. = FALSE)
  }
  list(series = p[["series"]], template = p[["template"]], key = key, root = root,
       entries = entries, copy = copy, source = source, src = src)
}

# ... a copied R file ("<series>/R/<file>.R") or part file
# ("<series>/ard_methods.yml"), the same way; its `template` its key
.copy_copied_r <- function(study_dir, id, fn) {
  s <- sub("/.*$", "", id)
  .copy_check_name(s, fn)
  key <- sub("^[^/]+/", "", id)
  root <- .copy_root(study_dir)
  entries <- .copied_read(root, s)
  copy <- file.path(root, s, key)
  if (is.null(entries[[key]]) || !file.exists(copy)) {
    stop(fn, ": ", id, " is not copied into the study: tfl_copy_templates(\"", study_dir,
         "\", series = \"", s, "\").", call. = FALSE)
  }
  src <- .copy_source(s, entries)
  source <- if (is.null(src)) NA_character_ else
    if (identical(key, tflspec::.series_spec_file())) tflspec::.series_spec_file(src$path) else
    if (.copy_is_part_key(key)) file.path(src$path, key) else .copy_r_source(src$path, key)
  if (is.na(source) || !file.exists(source)) {
    stop(fn, ": the source of ", id, " is missing (", .copied_from_file(entries[[key]], key), ").",
         call. = FALSE)
  }
  list(series = s, template = key, key = key, root = root,
       entries = entries, copy = copy, source = source, src = src)
}

#' @rdname tfl_copy_templates
#' @export
tfl_template_diff <- function(study_dir, template) {
  fn <- "tfl_template_diff()"
  study_dir <- .copy_check_dir(study_dir, fn)
  x <- .copy_copied_tpl(study_dir, template, fn)
  c("--- copy", "+++ source",
    .line_diff(readLines(x$copy, warn = FALSE, encoding = "UTF-8"),
               .copy_source_lines(x)))
}

# The source's lines as the copy `x` (.copy_copied_tpl()) would hold them:
# its `name:` the copy's when the copy is under another name
.copy_source_lines <- function(x) {
  nm <- .copy_new_name(x$template, x$entries[[x$key]]$from$template)
  txt <- rawToChar(.copy_source_bytes(x$source, nm))
  Encoding(txt) <- "UTF-8"
  out <- strsplit(gsub("\r\n", "\n", txt), "\n", fixed = TRUE)[[1L]]
  if (length(out)) out else character()
}

# The lines of `a` against `b` by their longest common subsequence: each
# line with " " (in both), "-" (in a only) or "+" (in b only).
.line_diff <- function(a, b) {
  n <- length(a)
  m <- length(b)
  lcs <- matrix(0L, n + 1L, m + 1L)
  for (i in rev(seq_len(n))) {
    for (j in rev(seq_len(m))) {
      lcs[i, j] <- if (identical(a[[i]], b[[j]])) lcs[i + 1L, j + 1L] + 1L else
        max(lcs[i + 1L, j], lcs[i, j + 1L])
    }
  }
  out <- character(n + m)
  k <- 0L
  i <- 1L
  j <- 1L
  while (i <= n || j <= m) {
    k <- k + 1L
    if (i <= n && j <= m && identical(a[[i]], b[[j]])) {
      out[[k]] <- paste0(" ", a[[i]])
      i <- i + 1L
      j <- j + 1L
    } else if (j > m || (i <= n && lcs[i + 1L, j] >= lcs[i, j + 1L])) {
      out[[k]] <- paste0("-", a[[i]])
      i <- i + 1L
    } else {
      out[[k]] <- paste0("+", b[[j]])
      j <- j + 1L
    }
  }
  out[seq_len(k)]
}

#' @rdname tfl_copy_templates
#' @export
tfl_recopy_templates <- function(study_dir, templates) {
  fn <- "tfl_recopy_templates()"
  study_dir <- .copy_check_dir(study_dir, fn)
  if (!is.character(templates) || !length(templates)) {
    stop(fn, ": `templates` is template ids, \"<series>/<name>\".", call. = FALSE)
  }
  rows <- list()
  for (id in unique(templates)) {
    x <- .copy_copied_tpl(study_dir, id, fn)
    e <- x$entries[[x$key]]
    nm <- .copy_new_name(x$template, e$from$template)
    st <- .copied_state(x$copy, x$source, as.character(e$md5 %||% NA_character_), nm)
    kept <- .copied_backup(x$source, x$copy, dirname(x$root))
    if (st %in% c("study_changed", "both_changed") && !is.null(kept)) {
      warning(fn, ": ", id, ": the study's edits of ", x$copy, " are lost (copied again from ",
              x$source, "); the file as it was is kept in ", kept, ".", call. = FALSE)
    }
    entries <- x$entries
    # (an R file's record names no template)
    entries[[x$key]] <- .copied_copy(x$source, x$copy, x$src,
                                     template = if (!.copy_is_r_key(x$key) && !.copy_is_part_key(x$key) &&
                                                    !identical(x$key, tflspec::.series_spec_file()))
                                       e$from$template %||% x$template,
                                     as = nm)
    .copied_write(x$root, x$series, entries)
    rows[[length(rows) + 1L]] <- .copied_row(x$series, x$template,
                                             normalizePath(x$copy, winslash = "/", mustWork = TRUE),
                                             x$source, entries[[x$key]]$md5, "recopied")
  }
  .copied_rows(rows)
}

#' Change a series's values in a study's copy
#'
#' `tfl_series_values_set()` writes `values:` in the study's copy of a
#' series's `series.yml` (`<study_dir>/spec/series/<series>/series.yml`,
#' made by [tfl_copy_templates()]): each value given is set, and a `NULL`
#' value removes its key.  The rest of the file is kept as it is, its
#' comments too (a `values:` written in flow style, `values: {...}`, is
#' written again in block style, its tags kept).  A template's `!series K`
#' reads the study's value from there.
#'
#' @param study_dir The study folder (holds `study.yml` and `spec/`).
#' @param series The series's name.
#' @param values A named list: the values to set; `NULL` for a key removes
#'   it.
#' @return The `series.yml` path, invisibly.
#' @seealso [tfl_copy_templates()], [tflspec::tfl_series_read()]
#' @examples
#' study <- tempfile("study")
#' dir.create(study)
#' invisible(tfl_copy_templates(study, "tflspec_v1/t_hierarchy"))
#' tfl_series_values_set(study, "tflspec_v1",
#'                       list(any_row_label = "Subjects with at least one TEAE"))
#' f <- file.path(study, "spec", "series", "tflspec_v1", "series.yml")
#' yaml::read_yaml(f)$values$any_row_label
#' unlink(study, recursive = TRUE)
#' @export
tfl_series_values_set <- function(study_dir, series, values) {
  fn <- "tfl_series_values_set()"
  study_dir <- .copy_check_dir(study_dir, fn)
  .copy_check_name(series, fn)
  root <- .copy_root(study_dir)
  f <- tflspec::.series_spec_file(file.path(root, series))
  if (!file.exists(f)) {
    stop(fn, ": series ", series, " is not copied into the study (no ", f, "). Copy a template ",
         "of it first: ", .copy_hint(study_dir, paste0(series, "/<name>")), ".", call. = FALSE)
  }
  if (!is.list(values) || (length(values) && (is.null(names(values)) || any(!nzchar(names(values)))))) {
    stop(fn, ": `values` is a named list.", call. = FALSE)
  }
  raw <- readBin(f, "raw", file.size(f))
  crlf <- any(raw == as.raw(13L))
  lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
  lines <- .values_block_set(lines, values)
  con <- file(f, open = "wb")
  writeLines(enc2utf8(lines), con, sep = if (crlf) "\r\n" else "\n", useBytes = TRUE)
  close(con)
  # (the copy still reads as a series: tflspec reads the study's copy so)
  tflspec::tfl_series_read(series, dir = root)
  invisible(f)
}

# The lines of a series.yml with `values` set in its `values:` block (a
# NULL removes the key); the other lines as they are.
.values_block_set <- function(lines, values) {
  as_lines <- function(k, v, ind) {
    y <- yaml::as.yaml(stats::setNames(list(v), k))
    paste0(ind, strsplit(sub("\n$", "", y), "\n", fixed = TRUE)[[1L]])
  }
  at <- grep("^values:", lines)
  if (!length(at)) {
    keep <- values[!vapply(values, is.null, NA)]
    if (!length(keep)) return(lines)
    return(c(lines, "values:", unlist(lapply(names(keep), function(k) as_lines(k, keep[[k]], "  ")))))
  }
  at <- at[1L]
  rest <- sub("[[:space:]]*#.*$", "", sub("^values:[[:space:]]*", "", lines[[at]]))
  if (nzchar(rest)) {
    # flow style: the block written again from the values read, a value's
    # tag (!series K, !fixed v, ...) kept as its tag
    tag <- function(t) function(x) structure(x, tag = t)
    h <- list(series = tag("!series"), study = tag("!study"), fixed = tag("!fixed"),
              unset = tag("!unset"), r = tag("!r"))
    cur <- yaml::yaml.load(paste(lines, collapse = "\n"), handlers = h)$values %||% list()
    for (k in names(values)) cur[k] <- list(values[[k]])
    cur <- cur[!vapply(cur, is.null, NA)]
    new <- c("values:", unlist(lapply(names(cur), function(k) as_lines(k, cur[[k]], "  "))))
    return(append(lines[-at], new, after = at - 1L))
  }
  # the block: the lines after `values:` up to the next top-level line
  block_end <- function(lines) {
    top <- which(grepl("^[^[:space:]]", lines) & seq_along(lines) > at)
    if (length(top)) top[[1L]] - 1L else length(lines)
  }
  indent_of <- function(x) nchar(sub("^( *).*$", "\\1", x))
  end <- block_end(lines)
  body <- if (end > at) lines[(at + 1L):end] else character()
  firsts <- body[grepl("^ +[^ #]", body)]
  ind <- if (length(firsts)) strrep(" ", indent_of(firsts[[1L]])) else "  "
  for (k in names(values)) {
    end <- block_end(lines)
    idx <- if (end > at) (at + 1L):end else integer()
    hit <- idx[startsWith(lines[idx], paste0(ind, k, ":"))]
    new <- if (!is.null(values[[k]])) as_lines(k, values[[k]], ind)
    if (length(hit)) {
      from <- hit[[1L]]
      after <- idx[idx > from & nzchar(trimws(lines[idx])) & indent_of(lines[idx]) <= nchar(ind)]
      to <- if (length(after)) after[[1L]] - 1L else end
      # (blank lines at the key's end stay)
      while (to > from && !nzchar(trimws(lines[[to]]))) to <- to - 1L
      lines <- append(lines[-(from:to)], new, after = from - 1L)
    } else if (length(new)) {
      filled <- idx[nzchar(trimws(lines[idx]))]
      last <- if (length(filled)) max(filled) else at
      lines <- append(lines, new, after = last)
    }
  }
  lines
}
