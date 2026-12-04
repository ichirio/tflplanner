# A study's template series: one or more, each copied whole into the study
# (spec/series/<series>/, tfl_copy_templates()), none of them the main one
# (canon 12-04).  A report uses one series, the one its template names
# (`<series>/<template>`), matched by the copy's series.yml `name:`.
#
#   add_study_series(), remove_study_series()   a study's copies, added and
#                                               removed (the last one stays)
#   .report_series()                            a report's series and the
#                                               series.yml of its copy
#   .bridge_rows_series(), .study_rows_series() the one path that stays
#                                               single: the study's default
#                                               rows written into a copy

# ---- a report's series ---------------------------------------------------------

# The series.yml of each series a study folder has copied, by the series'
# name (its series.yml `name:`, else its folder's): none for no folder
.study_series_ymls <- function(dir) {
  if (!is.character(dir) || length(dir) != 1L || is.na(dir) || !dir.exists(dir)) {
    return(character())
  }
  f <- file.path(list.dirs(.series_copy_root(dir), recursive = FALSE), "series.yml")
  f <- f[file.exists(f)]
  if (!length(f)) return(character())
  nm <- vapply(f, function(x) {
    n <- tryCatch(.copy_yaml_read(x)$name, error = function(e) NULL)
    if (is.character(n) && length(n) == 1L && !is.na(n) && nzchar(n)) n else basename(dirname(x))
  }, "", USE.NAMES = FALSE)
  stats::setNames(normalizePath(f, "/"), nm)
}

# A template's name "<series>/<template>" as list(series, template, file:
# the series.yml of the study's copy of that series, NA when `dir` has
# none); NULL for a name of no series
.template_series <- function(name, dir = NULL) {
  if (!is.character(name) || length(name) != 1L || is.na(name)) return(NULL)
  name <- trimws(name)
  if (!grepl("^[^/]+/[^/]+$", name)) return(NULL)
  s <- sub("/.*$", "", name)
  f <- .study_series_ymls(dir)
  list(series = s, template = sub("^[^/]*/", "", name),
       file = if (s %in% names(f)) f[[s]] else NA_character_)
}

# The template a report names: its file's (`template: {name: }`), else the
# `template` cell of its row on the report sheet; NULL when none
.report_template_name <- function(p, output_id) {
  if (!is.character(output_id) || length(output_id) != 1L || is.na(output_id)) return(NULL)
  t <- p$spec$outputs[[output_id]]$template
  nm <- if (is.list(t)) t$name else t
  if (is.null(nm)) {
    d <- p$sheets$report
    if (is.data.frame(d) && all(c("output_id", "template") %in% names(d))) {
      nm <- d$template[!is.na(d$output_id) & d$output_id == output_id]
    }
  }
  nm <- as.character(nm)
  if (length(nm) && !is.na(nm[[1L]]) && nzchar(trimws(nm[[1L]]))) trimws(nm[[1L]])
}

# The series one report uses (canon 12-04: a report uses one series, the
# one its template `<series>/<template>` names, matched by series.yml
# `name:`): list(series, template, file -- the series.yml of the study's
# copy, NA when the study has none); NULL for a report that names no series
.report_series <- function(p, output_id) {
  .template_series(.report_template_name(p, output_id), p$spec$study$dir)
}

# ---- a new report's series: the caller's, never the first copy -----------------

# The names of a planner's series as .planner_series() finds them, without
# making the session's copy of one: none for a planner of no study and no
# series
.planner_series_names <- function(p) {
  have <- .study_series_copy_of(p)$series
  if (length(have)) return(have)
  s <- p$series %||% getOption("tflplanner.series")
  if (is.character(s)) unique(trimws(s[!is.na(s) & nzchar(trimws(s))])) else character()
}

# Stops: a new report of a study of several series (`ser`) names none of
# them, or one it has not (`how`: what to write instead)
.new_report_series_stop <- function(fn, ser, how) {
  stop(if (!is.null(fn)) paste0(fn, ": "), "The study has ", length(ser), " template series (",
       paste(ser, collapse = ", "), "): ", how, ".",
       if (length(ser) > 1L) " A study has no main series.", call. = FALSE)
}

# The series of a new report made with no template (`series`: the caller's,
# NULL none; canon 12-04 -- the caller says it, never the first copy): the
# one given, one of the study's; none given, the study's one series (NULL
# when the planner knows none).  Several and none given stop, listing them.
.new_report_series <- function(p, series = NULL, fn = NULL) {
  ser <- .planner_series_names(p)
  if (!is.null(series)) {
    if (!is.character(series) || length(series) != 1L || is.na(series) || !nzchar(trimws(series))) {
      stop(if (!is.null(fn)) paste0(fn, ": "), "`series` is one series' name.", call. = FALSE)
    }
    series <- trimws(series)
    if (length(ser) && !series %in% ser) {
      .new_report_series_stop(fn, ser, paste0("`series` is one of them, not ", series))
    }
    return(series)
  }
  if (length(ser) > 1L) .new_report_series_stop(fn, ser, "name the one the new report uses (`series = `)")
  if (length(ser)) ser
}

# A new report's template as the caller gives it (`name`): "<series>/<name>"
# is that series', one of the study's; a bare name (a template of no series)
# or none only in a study of one series (or of none known) -- several stop,
# listing them (`how`: what to write instead).  The name, as given.
.new_report_template <- function(p, name, fn = NULL,
                                 how = "give the template in full, <series>/<name>") {
  ser <- .planner_series_names(p)
  ts <- .template_series(name)
  if (is.null(ts)) {
    if (length(ser) > 1L) {
      .new_report_series_stop(fn, ser, paste0(how, if (is.character(name) && length(name) == 1L &&
                                                          !is.na(name)) paste0(", not ", name)))
    }
    return(name)
  }
  if (length(ser) && !ts$series %in% ser) {
    .new_report_series_stop(fn, ser, paste0("the template ", name, " is of none of them"))
  }
  name
}

# A report's `template` cell on the report sheet set to `name` (its row
# made when it has none)
.set_report_template <- function(x, output_id, name) {
  r <- x$sheets$report
  if (!"template" %in% names(r)) r$template <- rep(NA_character_, nrow(r))
  i <- which(!is.na(r$output_id) & r$output_id == output_id)
  if (!length(i)) {
    r[nrow(r) + 1L, ] <- NA_character_
    i <- nrow(r)
    r$output_id[i] <- output_id
  }
  r$template[i] <- name
  x$sheets$report <- r
  x
}

# ---- the study's rows: written into a copy of one series only ------------------

# The sheets whose study rows (no output_id) the bridge writes into the
# study's copy of its series: the default cards (standard_table.yml
# `content:`) and the default page (standard.yml `page:`)
.study_row_sheets <- function() c(table_sheets(), "page", "header", "footer", "titles", "footnotes")

# The sheets of .study_row_sheets() whose study rows differ between two
# views
.study_rows_changed <- function(a, b) {
  rows <- function(p, sh) {
    d <- p$sheets[[sh]]
    if (!is.data.frame(d) || !"output_id" %in% names(d)) return(NULL)
    d <- d[is.na(d$output_id), , drop = FALSE]
    if (!nrow(d)) return(NULL)
    rownames(d) <- NULL
    d
  }
  Filter(function(sh) !identical(rows(a, sh), rows(b, sh)), .study_row_sheets())
}

# The series whose copy takes the study's rows (`s`: .planner_series()):
# its one series.  A study of several stops, naming them: which copy a
# study row is written to is not decided (canon 12-04: a study has no main
# series; tflspec#1078 takes those rows off the sheets).  `sheets`: the
# sheets whose rows would be written, for the message
.study_rows_series <- function(s, sheets = character()) {
  if (length(s$series) == 1L) return(s$series)
  stop("The study has ", length(s$series), " template series (", paste(s$series, collapse = ", "),
       "): its study rows",
       if (length(sheets)) paste0(" (", paste(sheets, collapse = ", "), ")"),
       " go into the copy of one series, and which one is not decided -- a study has no main ",
       "series. Change the page or the default cards in the series' own copy instead ",
       "(spec/series/<series>/templates/standard.yml, standard_table.yml).", call. = FALSE)
}

# The name the bridge gives tflspec's tfl_yaml_from_sheets(series = ): the
# study's one series, whose copy takes the study's rows.  A study of
# several: every report names its series in its template (`<series>/...`;
# a blank `template` cell would be given a series by tflspec -- a main
# series, which a study has not: those stop, named), and the name is the
# first series only because tflspec needs one -- the bridge puts its copies
# back after (.bridge_copies_back()), so the rows go into no copy
.bridge_rows_series <- function(s, sheets) {
  if (length(s$series) == 1L) return(s$series)
  ids <- as.character(sheets$planner$output_id)
  ids <- ids[!is.na(ids) & nzchar(ids) & !startsWith(ids, "@")]
  rs <- sheets$table[["report"]]
  tpl <- if (is.data.frame(rs) && all(c("output_id", "template") %in% names(rs))) {
    as.character(rs$template)[match(ids, rs$output_id)]
  } else {
    rep(NA_character_, length(ids))
  }
  none <- ids[vapply(tpl, function(x) is.null(.template_series(x)), NA)]
  if (length(none)) {
    stop("The study has ", length(s$series), " template series (", paste(s$series, collapse = ", "),
         "): a report names the series it uses in its template, <series>/<template> -- a study ",
         "has no main series. No series named: ", paste(none, collapse = ", "), ".", call. = FALSE)
  }
  s$series[[1L]]
}

# The bridge's folder `to` with the study's copies again as they were (`s`:
# .bridge_seed()'s), for a study of several series: what tflspec wrote of
# the study's rows into a copy is gone
.bridge_copies_back <- function(to, s) {
  if (length(s$series) < 2L) return(invisible(NULL))
  unlink(.series_copy_root(to), recursive = TRUE)
  .bridge_seed(NULL, to, s)
  invisible(NULL)
}

# ---- adding and removing a series ---------------------------------------------

# A study's folder: an `rtfstudy`'s, a study folder (its study.yml), or a
# registered study's
.series_study_dir <- function(study, home, fn) {
  if (inherits(study, "rtfstudy")) study <- study$path
  if (!is.character(study) || length(study) != 1L || is.na(study) || !nzchar(study)) {
    stop(fn, ": `study` is a registered study's id or a study folder.", call. = FALSE)
  }
  if (dir.exists(study) && file.exists(file.path(study, .study_file))) {
    return(normalizePath(study, "/"))
  }
  st <- .read_state(study, home)
  path <- st$path
  if (!is.character(path) || length(path) != 1L || is.na(path) || !dir.exists(path)) {
    stop(fn, ": no study '", study, "': not registered and not a study folder.", call. = FALSE)
  }
  normalizePath(path, "/")
}

# The reports of a study folder and the template each names, as their
# files say (spec/outputs/*.yml): output_id, template (NA: none).  A file
# that does not read stops: what a report names must be known
.study_reports_templates <- function(dir, fn) {
  files <- list.files(file.path(dir, study_layout()[["spec"]], "outputs"), "\\.ya?ml$",
                      full.names = TRUE, recursive = TRUE)
  rows <- list()
  for (f in files) {
    y <- tryCatch(.copy_yaml_read(f), error = function(e) e)
    if (inherits(y, "error")) {
      stop(fn, ": the report file ", f, " does not read (", conditionMessage(y),
           "): which series it names is not known; nothing is removed.", call. = FALSE)
    }
    reps <- if (is.list(y) && !is.null(y$id)) list(y) else if (is.list(y) && is.null(names(y))) y
    for (r in reps) {
      if (!is.list(r)) next
      t <- r$template
      nm <- if (is.list(t)) t$name else t
      nm <- if (is.character(nm) && length(nm) == 1L) nm else NA_character_
      id <- as.character(r$id %||% tools::file_path_sans_ext(basename(f)))[1L]
      rows[[length(rows) + 1L]] <- data.frame(output_id = id, template = nm, stringsAsFactors = FALSE)
    }
  }
  do.call(rbind, c(list(data.frame(output_id = character(), template = character(),
                                   stringsAsFactors = FALSE)), rows))
}

# The folder of a study's copy of a series (`yml`: its series.yml), checked
# to be a copy tflplanner made and nothing more, before it is deleted: a
# folder right under the study's spec/series/ (`root`, normalized), itself
# no link to elsewhere, holding series.yml and copied.yml, and nothing in
# it that leads out of it.  Else it stops, and nothing is deleted.
.series_copy_folder <- function(yml, root, fn) {
  d <- dirname(yml)
  real <- normalizePath(d, "/", mustWork = TRUE)
  ok <- identical(dirname(real), root) && !nzchar(Sys.readlink(d)) &&
    file.exists(file.path(d, "series.yml")) && file.exists(file.path(d, "copied.yml"))
  if (ok) {
    inside <- list.files(d, recursive = TRUE, all.files = TRUE, full.names = TRUE,
                         include.dirs = TRUE, no.. = TRUE)
    ok <- all(startsWith(normalizePath(inside, "/", mustWork = FALSE), paste0(real, "/")))
  }
  if (!ok) {
    stop(fn, ": ", d, " is not a copy of a series as tflplanner makes one (a folder of ",
         "spec/series/ with its series.yml and copied.yml, and no link out of it); nothing is ",
         "removed.", call. = FALSE)
  }
  real
}

#' Add or remove a template series of a study
#'
#' A study has one or more template series, each copied whole into the
#' study (`spec/series/<series>/`, with its `copied.yml`;
#' [tfl_copy_templates()]).  No series is the main one: a report names the
#' series it uses in its template, `<series>/<template>`.
#'
#' * `add_study_series()` copies each series named into the study, whole,
#'   as [create_study()] does.  A series the study has a copy of already
#'   stops ([tfl_recopy_templates()] copies its templates again).
#' * `remove_study_series()` deletes the study's copy of each series named:
#'   its folder `spec/series/<series>/`, its `copied.yml` with it.  It stops,
#'   deleting nothing, when the study would be left with no series (the
#'   last one cannot be removed), or when a report still names the series
#'   (`spec/outputs/`; the reports are listed).  It deletes only a copy
#'   tflplanner made -- a folder right under `spec/series/`, holding its
#'   `series.yml` and `copied.yml`, with no link out of it -- and nothing
#'   else: the study folder and its other files are kept.
#'
#' Both change the study folder's copies only.  A study held in R or open
#' in the app reads them when it is opened again ([open_study()]).
#'
#' @param study A registered study's id, or a study folder.
#' @param series Series names (`"tflspec_v1"`), each once.  To add: names
#'   of [tflspec::tfl_series_list()].  To remove: series the study has
#'   copied (by their `series.yml` `name:`).
#' @param home tflplanner's home.
#' @return `add_study_series()`: the files copied, as
#'   [tfl_copy_templates()] lists them, invisibly.  `remove_study_series()`:
#'   the names of the study's series left, invisibly.
#' @seealso [create_study()], [tfl_copy_templates()], [tfl_template_status()]
#' @export
add_study_series <- function(study, series, home = tflplanner_home()) {
  fn <- "add_study_series()"
  dir <- .series_study_dir(study, home, fn)
  series <- .check_series(series, several = TRUE)
  have <- intersect(series, names(.study_series_ymls(dir)))
  if (length(have)) {
    stop(fn, ": the study has a copy of the series ", paste(have, collapse = ", "),
         " already (spec/series/", have[[1L]], "/); tfl_recopy_templates() copies a template ",
         "of it again.", call. = FALSE)
  }
  invisible(tfl_copy_templates(dir, series = series))
}

#' @rdname add_study_series
#' @export
remove_study_series <- function(study, series, home = tflplanner_home()) {
  fn <- "remove_study_series()"
  dir <- .series_study_dir(study, home, fn)
  if (!is.character(series) || !length(series) || anyNA(series)) {
    stop(fn, ": `series` is series names, e.g. \"tflspec_v1\".", call. = FALSE)
  }
  series <- unique(trimws(series))
  for (s in series) .copy_check_name(s, fn)
  have <- .study_series_ymls(dir)
  miss <- setdiff(series, names(have))
  if (length(miss)) {
    stop(fn, ": the study has no copy of the series ", paste(miss, collapse = ", "),
         " (its series: ", if (length(have)) paste(names(have), collapse = ", ") else "none", ").",
         call. = FALSE)
  }
  left <- setdiff(names(have), series)
  if (!length(left)) {
    stop(fn, ": a study keeps one or more template series; ", paste(series, collapse = ", "),
         if (length(series) == 1L) " is its last one" else " are all it has",
         ". Add another first (add_study_series()).", call. = FALSE)
  }
  # (a report still naming a series keeps it: canon 12-04, a report's
  # series is its template's)
  used <- .study_reports_templates(dir, fn)
  ser <- vapply(used$template, function(x) .template_series(x)$series %||% NA_character_, "",
                USE.NAMES = FALSE)
  hit <- used[!is.na(ser) & ser %in% series, , drop = FALSE]
  if (nrow(hit)) {
    stop(fn, ": reports still name the series ", paste(unique(ser[!is.na(ser) & ser %in% series]),
                                                        collapse = ", "), ": ",
         paste0(hit$output_id, " (", hit$template, ")", collapse = ", "),
         ". Change their templates first; nothing is removed.", call. = FALSE)
  }
  # every folder checked before any is deleted
  root <- normalizePath(.series_copy_root(dir), "/", mustWork = TRUE)
  folders <- vapply(series, function(s) .series_copy_folder(have[[s]], root, fn), "",
                    USE.NAMES = FALSE)
  for (d in folders) {
    unlink(d, recursive = TRUE)
    if (dir.exists(d)) stop(fn, ": could not delete ", d, ".", call. = FALSE)
  }
  invisible(left)
}
