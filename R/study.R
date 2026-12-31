# A study is a folder.  `study.yml` marks it and says what it is; the rest is
# a fixed layout, so every study looks the same and the programs can name
# their files relative to the study folder -- a study can be moved, copied
# or zipped and still run.
#
#   <STUDY>/
#     study.yml            the study: id, title, compound, phase ...
#     <STUDY>.Rproj        opening it makes the study folder the working
#                          directory, which is where the programs run
#     data/adam/           input data: analysis datasets
#     data/sdtm/                       tabulation datasets
#     data/other/                      anything else (formats, lookups)
#     docs/                the study's documents for reference (SAP, the
#                          TOC / SHELL workbook); nothing writes here
#     spec/                the YAML spec: data.yml, defaults.yml, toc.yml,
#                          outputs/<id>.yml (tflspec's study files)
#     programs/            study_setup.R (what every program runs first),
#                          batch.R, autoexec_all.R (official runs)
#     programs/ard/        one ARD program per output, autoexec_ard.R
#     programs/tfl/        one program per report, autoexec_report.R
#     output/ard/report/   the study's working ARD, a file a report
#                          (<id>.rds, its record <id>.csv): what previews
#                          and hand runs of a program leave, for the design
#                          aids to read; not an official result
#     input/ard/           ARDs made elsewhere and taken in (import_ard()),
#                          with their record imports.csv; nothing else
#                          writes here
#     output/tfl/          the working reports: the RTF files of previews and
#                          hand runs
#     runs/                official runs: one batch folder each, a copy of
#                          the study the programs ran in: the logs, the
#                          results (the same output/ layout) and the code.  The screens read a report's state and
#                          RTF from the latest run that made it
#     logs/preview/        what a report program printed when last run on
#                          its own (a preview; not a log of record)
#
# Every program runs with the study folder as its working directory:
# RStudio does that when the .Rproj is opened, autoexec_report.R does it
# for the programs it runs, and the app runs everything through it.

#' The folder layout of a study
#'
#' @return A named character vector of folders, relative to the study
#'   folder.
#' @examples
#' study_layout()["adam"]
#' names(study_layout())
#' @export
study_layout <- function() {
  # (tflspec's: the study's program generator reads the same layout)
  tflspec::tfl_study_layout()
}

# The study SPEC's file name (study.yml): tflspec's table of the study's
# files (tflspec::.study_files())
.study_file <- function() tflspec::.study_file("study")
# the workbooks of an earlier tflplanner: not read (.study_format() says
# so), only named for the import's conversion (.old_book_name())
.table_file <- "table_spec.xlsx"
.report_file <- "report_spec.xlsx"

# The study's fields a person writes (study.yml's text fields: study_id,
# title ...), from tflspec's one list of study.yml's fields
# (tfl_study_fields(), inst/spec/study_fields.yml): no field named here.
# A function, so the installed tflspec says them, not the one tflplanner
# was built with.
.study_fields <- function() {
  f <- tflspec::tfl_study_fields()
  f$key[f$type == "text"]
}

.check_study_id <- function(id) {
  if (!is.character(id) || length(id) != 1L || is.na(id) ||
      !grepl("^[A-Za-z0-9][A-Za-z0-9._-]*$", id)) {
    stop("A study id is letters, digits, '.', '_' or '-' (e.g. ABC-101).",
         call. = FALSE)
  }
  id
}

# ---- study.yml written in place ---------------------------------------------
# study.yml holds the study's fields, the YAML spec's study part (settings,
# keys, setup code as !r, values tagged !series, !study, !unset ...) and
# blocks written by hand or by the AI screens.  A writer that reads the whole
# file and writes it back loses what the YAML reader does not keep: the tags
# (`setup: !r x <- 1` comes back as the text `x <- 1`), the comments, the
# quoting.  So every writer of study.yml changes its own key's lines in the
# text and leaves every other line as it was (.yml_set_key()).

# A file's lines (none when it is not there; a byte order mark left out)
.study_yml_lines <- function(f) {
  if (!file.exists(f)) return(character())
  lines <- readLines(f, encoding = "UTF-8", warn = FALSE)
  if (length(lines)) lines[1L] <- sub("^\ufeff", "", lines[1L])
  lines
}

.study_yml_write <- function(lines, f) {
  .save_write(f, .write_lf(lines, f))
  invisible(f)
}

# The lines of the key `key` at `indent` spaces, looked for in lines `from`
# to `to`: its line and the lines of its value (more indented; a sequence's
# `- ` at its own indent; blank and comment lines between them), the blank
# and comment lines at its end left out (they stay with what follows).
# None when the key is not there.
.yml_key_range <- function(lines, key, from = 1L, to = length(lines), indent = 0L) {
  if (to < from) return(integer())
  pad <- strrep(" ", indent)
  ind <- nchar(sub("^( *).*$", "\\1", lines))
  blank <- grepl("^[[:space:]]*$", lines)
  comment <- grepl("^[[:space:]]*#", lines)
  at <- NA_integer_
  for (i in seq.int(from, to)) {
    if (blank[i] || comment[i] || ind[i] != indent) next
    rest <- substring(lines[i], indent + 1L)
    k <- sub("[[:space:]]*:([[:space:]].*)?$", "", rest)
    if (identical(k, rest)) next
    if (identical(gsub("^[\"']|[\"']$", "", k), key)) {
      at <- i
      break
    }
  }
  if (is.na(at)) return(integer())
  end <- at
  i <- at + 1L
  while (i <= to) {
    item <- ind[i] == indent && grepl("^-( |$)", substring(lines[i], indent + 1L))
    if (!(blank[i] || comment[i] || ind[i] > indent || item)) break
    if (!blank[i] && !comment[i]) end <- i
    i <- i + 1L
  }
  at:end
}

# `lines` with the lines `r` replaced by `new`; no `r`: `new` put after line
# `after`
.yml_replace <- function(lines, r, new, after = length(lines)) {
  if (!length(r)) return(append(lines, new, after = after))
  c(lines[seq_len(r[1L] - 1L)], new, lines[-seq_len(r[length(r)])])
}

# A value's lines as the YAML package writes them, under `key`
.yml_value_lines <- function(key, value) {
  x <- stats::setNames(list(value), key)
  out <- yaml::as.yaml(x, handlers = list(logical = yaml::verbatim_logical))
  strsplit(sub("\n$", "", out), "\n", fixed = TRUE)[[1L]]
}

# `lines` (a YAML file's) with the top-level key `key` set to `value`, or,
# with `under`, the key `key` of the top-level block `under`: that key's
# lines replaced, or added at the end of the block (of the file), every other
# line as it was.  `value` NULL: the key's lines taken out.  A block written
# on its key's line (`ai: {run: one}`) is written again from what it says.
.yml_set_key <- function(lines, key, value, under = NULL) {
  lines <- as.character(lines %||% character())
  new <- function(pad) if (is.null(value)) character() else paste0(pad, .yml_value_lines(key, value))
  if (is.null(under)) return(.yml_replace(lines, .yml_key_range(lines, key), new("")))
  b <- .yml_key_range(lines, under)
  if (!length(b)) {
    if (is.null(value)) return(lines)
    return(c(lines, paste0(under, ":"), new("  ")))
  }
  if (!grepl(":[[:space:]]*(#.*)?$", lines[b[1L]])) {
    v <- tryCatch(yaml::yaml.load(paste(lines[b], collapse = "\n"))[[under]],
                  error = function(e) NULL)
    if (!is.list(v)) v <- list()
    v[[key]] <- value
    blk <- if (length(v)) .yml_value_lines(under, v) else paste0(under, ":")
    return(.yml_replace(lines, b, blk))
  }
  last <- b[length(b)]
  inner <- if (last > b[1L]) seq.int(b[1L] + 1L, last) else integer()
  inner <- inner[!grepl("^[[:space:]]*(#.*)?$", lines[inner])]
  indent <- if (length(inner)) nchar(sub("^( *).*$", "\\1", lines[inner[1L]])) else 2L
  r <- .yml_key_range(lines, key, b[1L] + 1L, last, indent)
  .yml_replace(lines, r, new(strrep(" ", indent)), after = last)
}

.write_meta <- function(meta, path) {
  meta$updated <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  meta$tflplanner <- as.character(utils::packageVersion("tflplanner"))
  meta <- lapply(meta, function(v) if (length(v) == 1L && is.na(v)) "" else v)
  f <- file.path(path, .study_file())
  # study.yml holds the YAML spec's study part too (its settings, keys,
  # setup code as !r, tagged values, comments): the fields' lines set, every
  # other line as it is
  lines <- .study_yml_lines(f)
  for (k in names(meta)) lines <- .yml_set_key(lines, k, meta[[k]])
  .study_yml_write(lines, f)
  invisible(meta)
}

.read_meta <- function(path) {
  f <- file.path(path, .study_file())
  if (!file.exists(f)) stop("Not a study folder (no study.yml): ", path,
                            call. = FALSE)
  .meta_fields(yaml::read_yaml(f))
}

# `m` with each study field one string, NA when not given (or empty): as
# study.yml is read back
.meta_fields <- function(m) {
  for (k in .study_fields()) {
    v <- as.character(m[[k]] %||% NA_character_)
    m[[k]] <- if (length(v) != 1L || is.na(v) || !nzchar(v)) NA_character_ else
      v
  }
  m
}

.rproj <- c("Version: 1.0", "", "RestoreWorkspace: No", "SaveWorkspace: No",
            "AlwaysSaveHistory: Default", "", "EnableCodeIndexing: Yes",
            "UseSpacesForTab: Yes", "NumSpacesForTab: 2", "Encoding: UTF-8")

# The keys a study decides for its specs: where the RTF files go and where
# the programs are, both relative to the study folder.
.study_spec_keys <- function(p) {
  p$study[["output_path"]] <- study_layout()[["tfl"]]
  p$study[["program_dir"]] <- study_layout()[["programs_tfl"]]
  p
}

#' Create, open, register and list studies
#'
#' A study is known to tflplanner by its saved state in the home
#' ([setup_tflplanner()]); its folder holds the data, the programs and the
#' deliverables.
#'
#' * `create_study()` makes the study folder -- layout, `study.yml`, an
#'   RStudio project, its copy of the template series it starts from
#'   (`spec/series/<series>/`, [tfl_copy_templates()]) -- and saves the
#'   study, which registers it.
#' * `open_study()` returns a study as it was last saved, its definition
#'   files compared with what tflplanner last wrote or read: one changed
#'   outside tflplanner (edited by hand, copied in) is read and taken in
#'   (`$spec` says what changed; see [reload_from_spec()]).  Given the
#'   folder of a study tflplanner does not know yet, it registers it first.
#'   A save that did not finish is put back first; one that may still be
#'   going on stops the open (see [save_study()]).
#' * `register_study()` adds an existing study folder: its `study.yml` and
#'   its YAML spec in `spec/`.  A folder unregistered
#'   before comes back as it was (its saved state, history and unsaved
#'   changes).  A folder with no RStudio project (`.Rproj`) gets one.
#' * `unregister_study()` takes a study off the list.  Its folder is not
#'   deleted: what tflplanner kept about it goes into the folder
#'   (`.tflplanner/`; into tflplanner's home when the folder cannot be
#'   reached), for `register_study()` to take back.  tflplanner
#'   never deletes a study folder; to delete one, delete it yourself (in the
#'   file manager it goes to the recycle bin).
#' * `list_studies()` lists the registered studies.
#'
#' @param study_id The study's id, which is also its folder name.
#' @param series The template series the study starts from, one of
#'   [tflspec::tfl_series_list()]'s names (such as `"tflspec_v1"`): the
#'   whole series is copied into the study, which reads its reports'
#'   templates and styles from that copy only.  There is no default: a
#'   study's series is chosen when it is made.  With `planner` from a study
#'   that has its own copy, that copy is taken as it is (its `copied.yml`
#'   too), and `series` is one of its series.
#' @param title,short_title,compound,phase,description What the study is
#'   (`short_title`: the title for a header or footer, `{STUDY_SHORT_TITLE}`).
#' @param planner An `tflplanner` to start from (e.g. an earlier study's
#'   `open_study(...)$planner`); `NULL` starts from the company standards:
#'   their study-default rows, analysis sets, data catalog and code lists
#'   (`spec/defaults.yml` `codelists:`).  A study copied from one with a
#'   folder takes that folder's own files too: the setup code
#'   (`programs/company_setup.R`, `programs/study_user.R`), the ARD functions
#'   and the R files those source, and what else its `spec/` holds; not its
#'   data, imported ARDs, results and runs, nor the old states kept in
#'   `spec/.backup/`.  A message names the reports that read an imported ARD
#'   and the R files outside the study folder, which are not copied.
#' @param root The folder the new study folder goes in; defaults to the
#'   one set up with [setup_tflplanner()].
#' @param study A registered study's id, or a study folder.
#' @param path A study folder.
#' @param home tflplanner's home.
#' @return `create_study()`, `open_study()` and `register_study()` return
#'   an `rtfstudy`: `path`, `meta` (the study.yml fields) and `planner`.
#'   `list_studies()` returns a data frame.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it writes the study's spec files)
#' s <- create_study("ABC-101", series = "tflspec_v1", title = "A phase 2 study")
#' list_studies()
#' s <- open_study("ABC-101")
#' }
#' options(old)
#' @export
create_study <- function(study_id, series, title = NA, compound = NA, phase = NA,
                         description = NA, short_title = NA, planner = NULL,
                         root = studies_root(home),
                         home = tflplanner_home()) {
  # (a tflspec of another SPEC form than tflplanner's would write a study
  # neither reads as the other does, 8-7-1-2)
  .check_pair()
  study_id <- .check_study_id(study_id)
  # (the series first: a study is made with its copy of one, canon 11-24;
  # a planner's study with a copy of its own gives that copy)
  src_series <- .study_series_copy_of(planner)
  series <- .check_series(series, src_series$series)
  if (!is.null(.read_state(study_id, home))) {
    stop("Study '", study_id, "' is already registered.", call. = FALSE)
  }
  path <- .study_path(root, study_id, home)
  if (file.exists(path)) {
    stop("A folder '", study_id, "' is already there: ", path, call. = FALSE)
  }
  meta <- list(study_id = study_id, title = as.character(title),
               short_title = as.character(short_title),
               compound = as.character(compound), phase = as.character(phase),
               description = as.character(description),
               created = format(Sys.Date()))
  # the whole new planner first, the folder after: what can stop (the
  # company standards, their code lists) stops before anything is written,
  # so a failed create leaves no folder and the same call can be run again.
  # The company standards of this home, read once: the study defaults,
  # analysis sets, data catalog, code lists and review depth all theirs.
  std <- company_standards(home)
  # (the study as its object at once: a new one from the company standards, its
  # rounding, setup code, subject key, analysis sets, data catalog and tokens in
  # it -- the series' tokens give a token the standards do not, so its words reach
  # the new study too; a planner's study with its own rounding said, the code
  # lists and the series being its copy of the series', series.yml `codelists:`,
  # none written into defaults.yml, 10-1-7, tflspec 5-3-12)
  fields <- c(.meta_fields(meta)[.study_fields()], created = meta$created)
  p <- if (is.null(planner)) {
    .standard_planner(study_id, std, fields, series = series,
                      series_tokens = .series_options_tokens(.copy_find(series)$path))
  } else {
    .new_study_rounding(planner, std)
  }
  p$spec <- .study_places(p$spec)
  p <- .study_spec_keys(p)
  # (the series the study is made with, its folder not there yet: .planner_series())
  p$series <- series
  # (its setup code read now: a series with none stops here)
  setup_code(study = src_series$dir, series = series)
  .make_dir(path)
  for (d in study_layout()) {
    dir.create(file.path(path, d), recursive = TRUE, showWarnings = FALSE)
  }
  # (study.yml says the SPEC's form from its first write: tflspec reads no
  # study.yml without it; the save writes the file again as tflspec does)
  .write_meta(c(meta, list(spec_version = .tflspec_spec_version())), path)
  writeLines(.rproj, file.path(path, paste0(study_id, ".Rproj")))
  .study_series_copy(path, series, src_series$dir)
  .study_own_files_copy(planner$spec$study$dir, path, study_id, p)
  for (m in if (is.null(planner)) .home_setup_left(series, std) else .study_copy_left(planner)) message(m)
  s <- .new_study(path, .read_meta(path)[.study_fields()], p)
  s <- save_study(s, home = home)
  # the company's review depth of the AI agent into study.yml (the study's
  # own from now on), and the state told of the file as it is now
  if (file.exists(file.path(path, .study_file()))) {
    .aitab_review_write(path, .ai_review_company(std))
    rel <- .study_file()
    if (!is.null(s$planner$spec$text[[rel]])) {
      s$planner$spec$text[[rel]] <- readLines(file.path(path, rel), encoding = "UTF-8", warn = FALSE)
    }
    .write_state(s, home, history = FALSE)
  }
  invisible(s)
}

# The series a study is made with: one name of tflspec::tfl_series_list()
# (canon 11-24, chosen when the study is made; 11-16, no default).  `of`:
# the series of the study copied from (its own copy), when it has one: the
# name is one of those.
.check_series <- function(series, of = character()) {
  if (missing(series) || !is.character(series) || length(series) != 1L || is.na(series) ||
      !nzchar(trimws(series))) {
    stop("`series` is the template series the study starts from: one name of ",
         "tflspec::tfl_series_list() (such as \"tflspec_v1\"). A study's series is chosen ",
         "when it is made.", call. = FALSE)
  }
  series <- trimws(series)
  if (length(of)) {
    if (!series %in% of) {
      stop("The study copied from has its own copy of the series ", paste(of, collapse = ", "),
           ": `series` is one of them, not ", series, ".", call. = FALSE)
    }
    return(series)
  }
  have <- .series_names()
  if (!series %in% have) {
    stop("No template series ", series, " (tflspec::tfl_series_list(): ",
         if (length(have)) paste(have, collapse = ", ") else "none", ").", call. = FALSE)
  }
  series
}

# The series a new study starts from, as a select: tflspec's series, the
# first chosen (a study is made with one: there is no "none")
# `fixed`: the series the study gets whatever is chosen, shown and not to be
# changed, with the reason `why` in the help
.series_select_input <- function(id, t = identity, width = NULL, fixed = NULL, why = NULL) {
  nm <- fixed %||% .series_names()
  help <- t("The template series the study starts from: it is copied into the study (spec/series/), and its reports' templates and styles are that copy.")
  w <- shiny::selectInput(id, with_tip(t("Template series"), paste(c(why, help), collapse = " ")),
                          choices = stats::setNames(nm, nm), selected = if (length(nm)) nm[[1L]],
                          selectize = is.null(fixed), width = width)
  if (is.null(fixed)) w else htmltools::tagQuery(w)$find("select")$addAttrs(disabled = NA)$allTags()
}

# The New study dialog's series: a choice for an empty study and the AI
# sample; the sample study's own; a copied study's, which `output$ns_series_copied`
# (.series_copied_input()) shows
.new_study_series_ui <- function(t = identity) {
  shiny::tagList(
    shiny::conditionalPanel("input.ns_from == 'empty' || input.ns_from == 'ai_sample'",
                            .series_select_input("ns_series", t, width = "100%")),
    shiny::conditionalPanel("input.ns_from == 'sample'",
                            .series_select_input("ns_series_sample", t, width = "100%", fixed = .sample_series,
                                                 why = t("The sample study is made with this series."))),
    shiny::conditionalPanel("input.ns_from == 'study'", shiny::uiOutput("ns_series_copied")))
}
# (a study with no copy of a series: the new one's is chosen)
.series_copied_input <- function(path, t = identity) {
  have <- .study_series_in(path)
  if (length(have)) {
    .series_select_input("ns_series_kept", t, width = "100%", fixed = have,
                         why = t("The new study gets the copied study's series, as it is there."))
  } else .series_select_input("ns_series_src", t, width = "100%")
}

# The names of tflspec's template series (tflspec::tfl_series_list()), the
# first found of a name kept; none for a tflspec with no series
.series_names <- function() {
  f <- .tpl_series_lister()
  s <- if (is.function(f)) tryCatch(f(), error = function(e) NULL)
  if (!is.data.frame(s) || !nrow(s) || !"name" %in% names(s)) return(character())
  unique(as.character(s$name))
}

# The study folder of a planner's study and the series it holds its own
# copy of (spec/series/<series>/series.yml): list(dir, series); none for no
# planner or a study with no copy (nor for a planner with no study folder,
# whose spec's folder is the session's, .spec_view_dir())
.study_series_copy_of <- function(planner) {
  dir <- planner$spec$study$dir
  if (!is.character(dir) || length(dir) != 1L || is.na(dir) || !dir.exists(dir) ||
      .spec_is_view_dir(dir)) {
    return(list(dir = NULL, series = character()))
  }
  s <- .study_series_in(dir)
  list(dir = if (length(s)) dir, series = s)
}
# ... of a study folder
.study_series_in <- function(dir) {
  root <- .series_copy_root(dir)
  s <- if (dir.exists(root)) basename(list.dirs(root, recursive = FALSE)) else character()
  s[file.exists(tflspec::.series_spec_file(file.path(root, s)))]
}

# A study uses one series: a folder with several (copied in by hand) is not
# opened (`tflplanner_several_series`), nothing says which its reports use
.check_one_series <- function(dir) {
  s <- .study_series_in(dir)
  if (length(s) > 1L) {
    .stop_said(paste("The study folder %s has several template series: %s. A study uses one:",
                     "leave the one its reports use in spec/series/, move the others out of the study,",
                     "then open it again."),
               dir, paste(s, collapse = ", "), class = "tflplanner_several_series")
  }
  invisible(s)
}

# A new study's copy of its series: the study copied from's copy as it is
# (`from`: its folder; every series in it, its copied.yml too, so the
# copies' status and differences still look at their sources), else the
# whole series copied from tflspec (tfl_copy_templates())
.study_series_copy <- function(path, series, from = NULL) {
  if (!is.null(from)) {
    to <- file.path(path, study_layout()[["spec"]])
    dir.create(to, recursive = TRUE, showWarnings = FALSE)
    if (!isTRUE(file.copy(.series_copy_root(from), to, recursive = TRUE, copy.date = TRUE))) {
      stop("Could not copy the study's copy of the series (", .series_copy_root(from), ").",
           call. = FALSE)
    }
    # (a copy whose series.yml names its package: R/ with it, from the
    # series' source, when the study copied from has none)
    .copy_r_fill(path)
    return(invisible(NULL))
  }
  invisible(tfl_copy_templates(path, series = series))
}

# What a study copied from (`from`: its folder) has of its own beside its
# definition, into the new study (`to`, its id `id`): the files its setup
# reads -- the company's and the user's setup code, its ARD functions, the R
# files those source -- and what its SPEC folder holds that no save writes
# (the levels read from its define, its assumptions).  Not its data, its
# imported ARDs, its programs, results and runs: the first save writes the
# programs.  Not the old states of its SPEC either (spec/.backup/,
# spec/.rejected/).
.study_own_files_copy <- function(from, to, id, planner) {
  if (!is.character(from) || length(from) != 1L || is.na(from) || !dir.exists(from) ||
      .spec_is_view_dir(from)) return(invisible(character()))
  under <- function(dir) {
    f <- list.files(file.path(from, dir), recursive = TRUE, all.files = TRUE)
    if (length(f)) file.path(dir, f) else character()
  }
  there <- function(f) f[file.exists(file.path(from, f))]
  setup <- there(c(.company_setup_path(), .study_user_path()))
  # (a study_setup.R of before the three files: the new study's first save
  # splits it, as the source's own would)
  old <- there(.study_setup_path())
  if (length(old) && .is_old_setup(file.path(from, old))) setup <- c(setup, old)
  fun <- under(.study_fun_dir)
  st <- planner$ard$study
  own <- as.character(unlist(lapply(st$value[st$key %in% "source"], .split_bar)))
  code <- c(setup, fun[grepl("[.][Rr]$", fun)], there(own))
  code <- unique(c(code, there(.sourced_files(from, file.path(from, code), code = planner$setup)$files)))
  # (inside the study only: another folder's file is read where it is)
  inside <- !grepl("^([/\\\\~]|[A-Za-z]:)", code) & !grepl("(^|[/\\\\])[.][.]([/\\\\]|$)", code)
  generated <- c(.study_setup_path(), .study_helpers_path())
  code <- setdiff(code[inside], setdiff(generated, setup))
  spec <- study_layout()[["spec"]]
  s <- under(spec)
  part <- substring(s, nchar(spec) + 2L)
  s <- s[!grepl(paste0("^(", tflspec::.study_file("outputs"), "|", tflspec::.study_file("series"), ")/"), part) &
           !grepl("(^|/)[.](rejected|backup)/", part) &
           !s %in% names(planner$spec$text)]
  files <- unique(c(code, fun, s))
  for (f in files) {
    g <- file.path(to, f)
    dir.create(dirname(g), recursive = TRUE, showWarnings = FALSE)
    if (!isTRUE(file.copy(file.path(from, f), g, overwrite = TRUE, copy.date = TRUE))) {
      stop("Could not copy the study's file ", f, ".", call. = FALSE)
    }
  }
  # (the setup's banner names the study)
  was <- planner$spec$study$study$study_id
  for (f in intersect(setup, files)) {
    g <- file.path(to, f)
    x <- readLines(g, warn = FALSE, encoding = "UTF-8")
    n <- which(!startsWith(x, "#"))[1L]
    top <- seq_len(if (is.na(n)) length(x) else n - 1L)
    y <- x
    if (length(was)) y[top] <- gsub(was, id, x[top], fixed = TRUE)
    if (!identical(x, y)) .write_bytes(.lines_text(y), g)
  }
  invisible(files)
}

# What a study copied from the study `src` needs and did not get, a text
# each (`t`: the app's translator): the reports that read an imported ARD,
# and the R files outside the study folder its setup code and ARD functions
# read
.study_copy_left <- function(src, t = identity) {
  from <- src$spec$study$dir
  if (!is.character(from) || length(from) != 1L || is.na(from) || !dir.exists(from) ||
      .spec_is_view_dir(from)) return(character())
  ids <- output_ids(src)
  ard <- vapply(ids, function(id) .ard_import_of(src, id) %||% NA_character_, "")
  ard <- ard[!is.na(ard)]
  st <- src$ard$study
  own <- as.character(unlist(lapply(st$value[st$key %in% "source"], .split_bar)))
  f <- .data_file(from, c(.company_setup_path(), .study_user_path(), own))
  f <- c(f, list.files(file.path(from, .study_fun_dir), "[.][Rr]$", recursive = TRUE, full.names = TRUE))
  read <- unique(c(own, .sourced_files(from, f[file.exists(f)], code = src$setup)$files))
  # (a file of the source by its whole path too: the copy's code reads it there)
  out <- read[.is_abs_path(read) | .data_outside(from, read)]
  c(character(), if (length(ard)) {
      sprintf(t("These reports read an ARD made elsewhere, which is not copied: %s. Take in this study's ARD under the same file name (\"ARDs taken in\", input/ard/)."),
              paste0(names(ard), " (", ard, ")", collapse = ", "))
    },
    if (length(out)) {
      sprintf(t("The setup code reads R files outside the study folder, which are not copied: %s. Check that the new study can read them and that they are right for it."),
              paste(out, collapse = ", "))
    })
}

# The form of the SPEC the installed tflspec reads and writes (study.yml's
# `spec_version`: tflspec's own number, not one of tflplanner's)
.tflspec_spec_version <- function() {
  get(".spec_version", envir = asNamespace("tflspec"), inherits = FALSE)
}

.new_study <- function(path, meta, planner) {
  structure(list(path = normalizePath(path, "/", mustWork = FALSE),
                 meta = meta, planner = .study_spec_keys(planner)),
            class = "rtfstudy")
}

# (the study's fields and the rows of its last save; its spec is its files',
# put in after (.spec_attach(), .study_of_state()).  Till then, and when neither
# they nor the copy kept of them read (.study_unshown()), an empty one marked
# `unread`: neither saved nor kept as a draft.  `refused`: the ids of the reports whose
# program could not be written at the last save)
.study_from_state <- function(st) {
  meta <- lapply(stats::setNames(.study_fields(), .study_fields()), function(k)
    as.character(st$meta[[k]] %||% NA_character_))
  s <- .new_study(st$path, meta, .planner_from_state(st))
  s$planner$spec <- .empty_spec()
  s$planner$spec$study$dir <- s$path
  s$planner$spec$unread <- TRUE
  s$planner <- .spec_of_fields(s$planner, meta)
  s$refused <- as.character(unlist(st$refused))
  s
}

# The study `s` (.study_from_state()) of which neither the files nor a copy
# read: it has no report, and the app shows only why (.no_copy_words)
.study_unshown <- function(s) {
  p <- .empty_view()
  p$spec <- s$planner$spec
  s$planner <- .study_spec_keys(p)
  s
}

# The study as its state has it, whatever its folder's files say now: with
# the spec of the files' text it was saved with.  NULL: a state of an earlier
# form, which has none
.study_of_state <- function(st, root = st$path) {
  if (!length(st$text)) return(NULL)
  s <- .study_from_state(st)
  s$path <- root
  s$planner$spec <- .spec_from_text(st$text, root)
  s$planner$spec$copy <- st$copy
  s$planner <- .spec_of_fields(s$planner, s$meta)
  s
}

#' @rdname create_study
#' @export
open_study <- function(study, home = tflplanner_home()) {
  # (a save that did not finish, before study.yml is read, #1125)
  if (dir.exists(study) && file.exists(file.path(study, .study_file()))) {
    .check_unfinished_save(study)
  }
  is_dir <- dir.exists(study) &&
    file.exists(file.path(study, .study_file()))
  id <- if (is_dir) .read_meta(study)$study_id else study
  st <- .read_state(id, home)
  if (is.null(st)) {
    if (is_dir) {
      # its programs as its setup has it, as below (#680)
      s <- register_study(study, home = home)
      .use_study(s$path)
      return(s)
    }
    stop("No study '", study, "': not registered and not a study folder.",
         call. = FALSE)
  }
  # a registered study whose folder has moved, opened from where it is now
  moved <- is_dir && !identical(st$path, normalizePath(study, "/"))
  if (moved) st$path <- normalizePath(study, "/")
  # (a study opened by its ID: its folder's save that did not finish)
  if (!is_dir) .check_unfinished_save(st$path)
  .check_one_series(st$path)
  # the definition files, compared with what was last written or read: a
  # file changed outside tflplanner is read and taken in (#274); a state of
  # an earlier version (no record, or an earlier form) reads them all once
  s <- .adopt_spec(st, home, full = .reads_whole(st))
  if (moved && !identical(s$spec$status, "invalid")) .write_state(s, home)
  .spec_note(s)
  # a report's argument saved as R code text by an old card (rtfreporter#958)
  .warn_deparsed_args(.deparsed_args(s$planner$spec$outputs %||% list()))
  .set_config("last_study", id, home)
  # its programs as its setup has it (its folders' variables, its packages)
  .use_study(s$path)
  s
}

# Is a package OLDER now than the one the study was last opened with (`packages` of a spec: package, was,
# now, older)?  Only then is "update the packages" the right advice for files nobody changed.
.packages_older <- function(pk) NROW(pk) > 0L && any(pk$older %in% TRUE)

# What open_study() and register_study() say at the console when the
# definition files were changed outside tflplanner
.spec_note <- function(s) {
  sp <- s$spec
  if (identical(sp$status, "invalid") && isTRUE(s$planner$spec$unread)) {
    if (.packages_older(sp$packages)) message("Update the packages (update_tflplanner()), start R again and open the study.")
    return(message(.no_copy_words, "\n",
                   paste0("  ", sp$problems$file, ": ", sp$problems$message, collapse = "\n"),
                   if (!is.null(again <- .copy_again_text(sp$problems$file, s$path))) paste0("\n", again)))
  }
  if (identical(sp$status, "adopted")) {
    message("The definition files were changed outside tflplanner; the ",
            "changes were loaded: ", paste(sp$files$file, collapse = ", "), ".")
  } else if (identical(sp$status, "invalid") && isTRUE(sp$old_form)) {
    message("The definition files are of an older form of the SPEC, which this ",
            "tflspec no longer reads; the study is open as last saved and cannot ",
            "be saved until they are changed as each line says (then ",
            "reload_from_spec()):\n",
            paste0("  ", sp$problems$file, ": ", sp$problems$message,
                   collapse = "\n"),
            if (!is.null(again <- .copy_again_text(sp$problems$file, s$path))) paste0("\n", again))
  } else if (identical(sp$status, "invalid") && isTRUE(sp$not_changed)) {
    pk <- sp$packages
    # (updating is the advice only when a package is OLDER than the one the study was last opened with;
    # else the files hold something this version does not read, and the reason says where and what to write)
    message(if (.packages_older(pk))
      paste0("The files below cannot be read with the packages installed now. ",
             "Nobody changed them, and they stay as they are; the study is open ",
             "as last saved and cannot be saved until this is put right. Update ",
             "the packages (update_tflplanner()), start R again and open the study.\n")
      else
      paste0("The files below hold something this version does not read. ",
             "Nobody changed them, and they stay as they are; the study is open ",
             "as last saved and cannot be saved until this is put right. Change ",
             "the files as each reason says (then reload_from_spec()); if a ",
             "reason is not clear, show this message to the person who looks ",
             "after tflplanner.\n"),
            if (NROW(pk)) paste0("  ", pk$package, ": last opened with ", pk$was, ifelse(pk$older, ", now an older one: ", ", now "),
                               pk$now, "\n", collapse = ""),
            paste0("  ", sp$problems$file, ": ", sp$problems$message,
                   collapse = "\n"))
  } else if (identical(sp$status, "invalid")) {
    message("The definition files were changed outside tflplanner but do not ",
            "read; the study is open as last saved and cannot be saved until ",
            "they are fixed (reload_from_spec()) or written back (write_spec()):\n",
            paste0("  ", sp$problems$file, ": ", sp$problems$message,
                   collapse = "\n"))
  }
  if (!identical(sp$status, "invalid") && isTRUE(sp$keys)) {
    kp <- sp$problems[sp$problems$severity %in% "warning", , drop = FALSE]
    message("Some keys of the definition files are not keys the SPEC takes; the ",
            "study is open without them. Change the files as each line says ",
            "(then reload_from_spec()):\n",
            paste0("  ", kp$file, ": ", kp$message, collapse = "\n"))
  }
  invisible(s)
}
