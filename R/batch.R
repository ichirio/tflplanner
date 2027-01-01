# Official runs and previews.
#
# A program run on its own -- from the app, or opened in RStudio -- is a
# preview or a hand run: it writes the study's working output
# (output/ard/report/<id>.rds, output/tfl/) so the next step can go on, and keeps no
# log.  That is a design aid's output: the builder and the figure designer
# read it.  What the screens show as a report's result (its state, its RTF,
# the report list's marks) is the latest official run's, read from runs/.
#
# An official run goes through an autoexec program, which makes a batch
# folder stamped with the date and time (runs/20260927_143000_all/), copies
# the study into it (programs/, spec/, input/, study.yml, renv.lock; with
# --data the data folders) and runs the programs THERE: each program's log
# (logrx), what it made (the study ARD, the RTFs) and the end record land in
# the folder, never in the study's output/.  The folder is the code: its own
# autoexec_*.R (and run_paths.R, which says where the data are) run it again
# elsewhere (--data-root=).  A run that would read or write outside its folder
# stops before any folder is made.  The study's output/ is the working output
# of previews and hand runs only.
#
#   programs/batch.R               the runner every autoexec sources
#   programs/ard/autoexec_ard.R    official run of the ARD programs
#   programs/tfl/autoexec_report.R official run of the report programs
#   programs/autoexec_all.R        both, the ARD first, into one batch folder

.batch_file <- "batch.R"
.fig_setup_file <- "fig_setup.R"
.autoexec_all_file <- "autoexec_all.R"
.autoexec_report_file <- "autoexec_report.R"

# Every file name tflplanner writes under programs/ (any folder: programs/,
# programs/ard/, programs/tfl/).  A report's program, or an ARD program's
# name (from its output ID), must not be one of them: the save writes the
# report's program and then this file over it.  A new generated file is added here --
# test-program-names.R fails when a save writes one that is not.  The
# setups tflplanner wrote before and a save removes (ard_setup.R,
# report_setup.R: tflspec#1038) stay reserved.
.generated_program_files <- function() {
  c(.ard_autoexec_file, .batch_file, .fig_setup_file,
    .autoexec_all_file, .autoexec_report_file,
    .study_setup_file, .study_helpers_file, .company_setup_file, .study_user_file,
    .def_file_name, .old_setup_files)
}

# the setups of before (tflspec#1038), which a save removes
.old_setup_files <- c("ard_setup.R", "report_setup.R")

#' The official-run programs of a study
#'
#' `batch_code()` is `programs/batch.R`: the study's programs (the ARD
#' programs, the report programs, what each report makes) and the runner
#' that runs them into a batch folder.  `autoexec_all_code()` is
#' `programs/autoexec_all.R` (the ARD, then the reports); see also
#' [ard_autoexec_code()] and [autoexec_code()].
#'
#' @param x A `tflplanner`.
#' @param date The date stamped in the banner.
#' @param root The study folder (the definition files it keeps with the
#'   code of a run are listed from it).
#' @return The program, one element per line.
#' @examples
#' x <- add_output(new_planner(series = "tflspec_v1"), "T-14-1-1", type = "table")
#' head(batch_code(x), 5)
#' @export
batch_code <- function(x, date = Sys.Date(), root = ".") {
  lay <- study_layout()
  spec <- x$ard %||% .empty_ard_spec()
  ids <- .ard_report_ids(x)
  ard_progs <- file.path(lay[["programs_ard"]],
                         vapply(ids, .ard_prog_name, ""))
  out_ids <- output_ids(x)
  infos <- lapply(out_ids, function(id) report_info(x, id))
  tfl_progs <- file.path(lay[["programs_tfl"]],
                         vapply(infos, `[[`, "", "program"))
  made <- lapply(infos, function(info) info$file)
  # the ARD each report declares it reads (#293, #790): see
  # .batch_report_reads(); a run that selects a report but not the reports it
  # declares does not start, nor one that selects a report whose read cannot
  # be worked out.  (A lookup that fails is that report's reason, not an error.)
  reads <- .batch_report_reads(x)
  need <- .batch_reads_needs(reads)
  names(need) <- tfl_progs[match(names(need), out_ids)]
  unresolved <- .batch_reads_unresolved(reads)
  names(unresolved) <- tfl_progs[match(names(unresolved), out_ids)]
  # a report with no program of its own (none is written for it) is in no
  # run: its rows go (an NA name would make batch.R fail to parse)
  need <- need[!is.na(names(need))]
  unresolved <- unresolved[!is.na(names(unresolved))]
  support <- .batch_support(spec, root)
  own_src <- .batch_own_sources(spec)
  # the study's id (study.yml's; a study folder is named by its id): each
  # run records it, and only its own runs count (tfl_run_index())
  sf <- file.path(root, .study_file())
  sid <- if (file.exists(sf)) tryCatch(.read_meta(root)$study_id,
                                       error = function(e) NA_character_)
  if (!length(sid) || is.na(sid)) {
    sid <- basename(normalizePath(root, winslash = "/", mustWork = FALSE))
  }
  made <- stats::setNames(lapply(made, as.character), tfl_progs)
  dat <- lapply(.batch_data_files(x), as.character)
  # the runner (tfl_runner_code()): the lists of the study's programs (the
  # manifest), then its lines
  manifest <- list(
    root = lay[["runs"]], study = sid, spec = lay[["spec"]],
    programs = list(ard = ard_progs, tfl = tfl_progs),
    ard_outputs = stats::setNames(as.character(ids), basename(ard_progs)),
    report_ids = stats::setNames(as.character(out_ids), tfl_progs),
    needs = lapply(need, as.character),
    unresolved = stats::setNames(as.character(unresolved), names(unresolved)),
    sets = lapply(batch_sets(x), as.character),
    outputs = made,
    support = list(ard = as.character(support$ard),
                   tfl = as.character(support$tfl),
                   all = as.character(support$all)),
    data = dat,
    data_vars = .batch_data_vars(dat),
    data_dirs = lay[c("adam", "sdtm", "other")],
    sources = own_src,
    check_code = .batch_check_code(root),
    kind = "run", paths = list())
  c(.banner(
      paste("Program    :", file.path("programs", .batch_file)),
      "The runner of the study's official runs: programs/ard/autoexec_ard.R,",
      "programs/tfl/autoexec_report.R and programs/autoexec_all.R source it.",
      "Each run makes a batch folder runs/<date>_<time>_<what>/ with the",
      "logs, what the run made, and the code it ran.",
      paste0("Generated  : tflplanner ", utils::packageVersion("tflplanner"),
             ", ", format(date, "%Y-%m-%d"))),
    "",
    tfl_runner_code(manifest),
    "")
}

# The files a run's programs source(), relative to the study folder, by the
# part whose programs source them (#792).  Every source() the generated code
# writes is named here, and nowhere else: a new one is added here (the test
# "every file the saved programs source() is in the batch's support list"
# fails when it is not).
#   ard  none of its own (tflspec#1038: one study setup)
#   tfl  a figure's programs/tfl/fig_setup.R
#   all  every ARD and report program sources the study's setup
#        (company_setup.R, study_setup.R, study_user.R), which sources
#        study_helpers.R and the study's own analysis functions (study key
#        `source`, in its ARD section); every autoexec program sources
#        programs/batch.R
.batch_sourced <- function(spec) {
  lay <- study_layout()
  list(
    ard = character(),
    tfl = file.path(lay[["programs_tfl"]], .fig_setup_file),
    all = c(unname(.study_setup_files()), .study_helpers_path(), .batch_own_sources(spec),
            file.path("programs", .batch_file)))
}

# The study's own analysis functions (study key `source`) as the ARD
# programs source them: tflspec's .path_code() with the study's folders
# (option tflspec.paths), so "./programs\\ard\\f.R" is programs/ard/f.R
.batch_own_sources <- function(spec) {
  src <- .split_bar(.study_value(spec, "source", NA))
  src <- src[!is.na(src) & nzchar(src)]
  if (!length(src)) return(character())
  path_code <- utils::getFromNamespace(".path_code", "tflspec")
  pv <- .study_path_vars()
  old <- options(tflspec.paths = pv)
  on.exit(options(old), add = TRUE)
  env <- list2env(as.list(pv), parent = baseenv())
  unique(vapply(src, function(s) {
    as.character(eval(str2lang(path_code(s)), env))
  }, "", USE.NAMES = FALSE))
}

# The files kept with the code of a run (the manifest's `support`): what
# the programs source (.batch_sourced()), the programs that start a run, and
# the definition (the YAML spec's files, study.yml)
.batch_support <- function(spec, root) {
  lay <- study_layout()
  spec_files <- setdiff(.spec_files_yaml(root), .study_file())
  src <- .batch_sourced(spec)
  list(
    ard = unique(c(src$ard, file.path(lay[["programs_ard"]], .ard_autoexec_file),
                   spec_files)),
    tfl = unique(c(src$tfl, file.path(lay[["programs_tfl"]], .autoexec_report_file),
                   spec_files)),
    all = unique(c(src$all, file.path("programs", .autoexec_all_file), .study_file())))
}

# The data-folder variable (path_adam, path_sdtm, path_other) the generated
# code reads each data catalog path through: tflspec's own rule
# (.path_code(): backslashes are slashes, a leading ./ goes), with the
# study's folders (option tflspec.paths).  "" when no data folder holds the
# path.  A named character vector, path -> variable.
.batch_data_vars <- function(dat) {
  paths <- unique(unlist(dat, use.names = FALSE))
  if (!length(paths)) return(character())
  path_code <- utils::getFromNamespace(".path_code", "tflspec")
  old <- options(tflspec.paths = .study_path_vars())
  on.exit(options(old), add = TRUE)
  vars <- vapply(paths, function(p) {
    code <- path_code(p)
    hit <- regmatches(code, regexec("^file[.]path[(](path_[A-Za-z_]+), ", code))[[1L]]
    v <- if (length(hit)) hit[2L] else code
    if (v %in% c("path_adam", "path_sdtm", "path_other")) v else ""
  }, "")
  stats::setNames(unname(vars), paths)
}

# The study's own code the runner scans for paths outside the batch folder:
# the company's and the user's setup (not the generated study_helpers.R: the
# user cannot fix it) and the study's own ARD functions
.batch_check_code <- function(root) {
  fun <- list.files(file.path(root, .study_fun_dir), pattern = "[.][Rr]$")
  c(.company_setup_path(), .study_user_path(),
    if (length(fun)) file.path(.study_fun_dir, sort(fun)))
}

# programs/tfl/fig_setup.R: the study's setup, the packages the figures'
# code uses (ggsurvfit for a KM ...), the figure
# style of the company standards, and fig_sized() -- tflspec writes it
# (tfl_setup_program(), G5-1b).  Kept with all it is made from (tflspec's version,
# which it names too, is the session's)
# `ids`: the figures whose packages it attaches
.fig_setup_code <- function(p = NULL, ids = .fig_setup_ids(p)) {
  s <- company_standards()
  ctx <- .setup_context_args()
  libs <- .fig_setup_libs(p, ids)
  o <- options()
  key <- list(s[c("figure_settings", "figure_colours", "figure_markers")], ctx, libs, study_layout(), Sys.Date(),
              o[sort(grep("^tflspec[.]", names(o), value = TRUE))])
  if (!identical(.fig_setup_cache$key, key)) {
    .fig_setup_cache$code <- tflspec::tfl_setup_program(
      "fig_setup", standards = key[[1L]], attached = ctx$attached, study_code = ctx$study_code, fig_libs = libs,
      layout = key[[4L]], date = key[[5L]])
    .fig_setup_cache$key <- key
  }
  .fig_setup_cache$code
}
.fig_setup_cache <- new.env(parent = emptyenv())

.fig_setup_path <- function() file.path(study_layout()[["programs_tfl"]], .fig_setup_file)
# does a program's code source it
.sources_fig_setup <- function(code) any(grepl(.fig_setup_path(), code, fixed = TRUE))

# ggplot2, patchwork, dplyr, and what the study's figures use
.fig_setup_ids <- function(p) Filter(function(id) identical(report_info(p, id)$type, "figure"),
                                     as.character(output_ids(p)))
.fig_setup_libs <- function(p = NULL, ids = .fig_setup_ids(p)) {
  base <- c("ggplot2", "patchwork", "dplyr")
  libs <- unlist(.code_hash_pass(lapply(ids, function(id) .fig_libs(p, id))))
  c(base, sort(setdiff(unique(libs), base)))
}

.autoexec_banner <- function(file, what, usage, date) {
  .banner(
    paste("Program    :", file),
    what,
    paste("  Rscript", file, "                 every program"),
    paste("  Rscript", file, usage),
    paste("  Rscript", file, "--no-code        the batch folder without the code"),
    paste("  Rscript", file, "--data           with the data files the programs read"),
    "Run it from the study folder.  It makes a batch folder",
    "runs/<date>_<time>_<what>/, copies the study into it and runs the",
    "programs there: each program's log (logrx), what the run made, the",
    "programs and definition workbooks it ran, the R and package versions",
    "(session_info.txt) and, with --data, the data it read.  The study's",
    "output/ is not touched.  The folder's own autoexec_*.R run it again.",
    paste0("Generated  : tflplanner ", utils::packageVersion("tflplanner"),
           ", ", format(date, "%Y-%m-%d")))
}

.autoexec_body <- function(parts) {
  c("",
    "if (!file.exists(\"study.yml\")) {",
    "  stop(\"Run it from the study folder (the one with study.yml).\")",
    "}",
    paste0("source(", encodeString(file.path("programs", .batch_file),
                                   quote = "\""), ")"),
    sprintf("run_batch(%s, commandArgs(trailingOnly = TRUE))",
            if (length(parts) == 1L) encodeString(parts, quote = "\"") else
              paste0("c(", paste(encodeString(parts, quote = "\""),
                                 collapse = ", "), ")")),
    "")
}

#' @rdname batch_code
#' @export
autoexec_all_code <- function(date = Sys.Date()) {
  c(.autoexec_banner(file.path("programs", .autoexec_all_file),
                     "Official run: the ARD programs, then the report programs.",
                     "T-14-1-1         only these", date),
    .autoexec_body(c("ard", "tfl")))
}

# The data files each program reads, by the data catalog: an ARD program
# its report's datasets (an analysis data's: those it is made from); a
# report program its datasets (a listing, a figure, a report of one's own
# code), or the ARD taken in it reads (input/ard/<file>).  A table's
# report program reads the study ARD, which the run keeps anyway.  A named
# list, program -> paths as the catalog gives them (relative to the study
# folder).  A dataset not in the catalog, or a file one's own code reads
# without naming it in the report list, is not known here.
.batch_data_files <- function(x) {
  lay <- study_layout()
  cat_ds <- ard_rows(x, "datasets")
  path_of <- function(ds) {
    p <- cat_ds$path[match(ds, cat_ds$dataset)]
    unique(p[!is.na(p) & nzchar(p)])
  }
  a_ids <- .ard_report_ids(x)
  ard <- lapply(a_ids, function(id) path_of(.report_datasets(x, id, "table")))
  names(ard) <- file.path(lay[["programs_ard"]], vapply(a_ids, .ard_prog_name, ""))
  ids <- output_ids(x)
  infos <- lapply(ids, function(id) report_info(x, id))
  tfl <- lapply(seq_along(ids), function(i) {
    imp <- .ard_import_of(x, ids[i])
    unique(c(if (!identical(infos[[i]]$type, "table"))
      path_of(.report_datasets(x, ids[i], infos[[i]]$type)),
      if (!is.null(imp)) file.path(lay[["ard_import"]], imp)))
  })
  names(tfl) <- file.path(lay[["programs_tfl"]], vapply(infos, `[[`, "", "program"))
  c(ard, tfl)
}

#' The data an official run would keep
#'
#' The data files the programs of a run read (by the data catalog, see
#' [run_batch()]'s `data`), with their size, as the study folder has them
#' now: what `run_batch(data = TRUE)` would copy into the batch folder.
#'
#' @param study An `rtfstudy`.
#' @param parts `"ard"`, `"tfl"` or both.
#' @param output_ids The reports of the run; `NULL` for every report.
#' @return A data frame: `path` (as the catalog gives it), `size` (bytes;
#'   `NA` when the file is not there), `programs` (the run's programs that
#'   read it, one string).
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it saves the sample study)
#' s <- save_study(create_sample_study(run = FALSE))
#' batch_data_plan(s)[c("path", "size")]  # the data files a run would keep
#' }
#' options(old)
#' @export
batch_data_plan <- function(study, parts = c("ard", "tfl"), output_ids = NULL) {
  parts <- match.arg(parts, c("ard", "tfl"), several.ok = TRUE)
  x <- study$planner
  lay <- study_layout()
  dat <- .batch_data_files(x)
  ids <- output_ids %||% output_ids(x)
  progs <- c(
    if ("ard" %in% parts) file.path(lay[["programs_ard"]], vapply(ids, .ard_prog_name, "")),
    if ("tfl" %in% parts) file.path(lay[["programs_tfl"]], vapply(ids, function(id)
      report_info(x, id)$program, "")))
  dat <- dat[intersect(names(dat), progs)]
  files <- unique(unlist(dat, use.names = FALSE))
  if (!length(files)) {
    return(data.frame(path = character(), size = numeric(), programs = character(),
                      stringsAsFactors = FALSE))
  }
  full <- .data_file(study$path, files)
  data.frame(
    path = files,
    size = unname(file.size(full)),
    programs = vapply(files, function(f) paste(basename(names(dat)[vapply(dat, function(v)
      f %in% v, NA)]), collapse = ", "), "", USE.NAMES = FALSE),
    stringsAsFactors = FALSE)
}

# the runner and the autoexec programs, written with the study
.batch_cache <- new.env()
# (`look`: .save_ard_programs()'s)
.save_batch_programs <- function(p, root, look = NULL) {
  lay <- study_layout()
  out <- data.frame(file = character(), status = character(),
                    stringsAsFactors = FALSE)
  put <- function(code, f) {
    f <- file.path(root, f)
    if (!is.null(look)) return(look(code, f))
    out[nrow(out) + 1L, ] <<- list(f, .put_program(code, f, root))
  }
  # (the same reports, ARD and definition files: the same program -- a
  # save after a table's card edit writes none again, #417)
  key <- list(p$ard, p$outputs, p$study, p$sheets$report, p$sheets$codelists, p$fig_designs,
              p$lf, .spec_files_yaml(root), root, Sys.Date(), .code_context$opts,
              .batch_check_code(root))
  if (!identical(.batch_cache$key, key)) {
    .batch_cache$code <- batch_code(p, root = root)
    .batch_cache$key <- key
  }
  put(.batch_cache$code, file.path("programs", .batch_file))
  # the figure style, written once here (the reports' page setup is
  # study_setup.R's page section)
  put(.fig_setup_code(p), .fig_setup_path())
  # a report_setup.R of before (tflspec#1038): no program sources it now
  old <- if (is.null(look)) .remove_old_generated(file.path(root, lay[["programs_tfl"]], .old_setup_files[2L]), root)
  if (!is.null(old)) out[nrow(out) + 1L, ] <- old
  put(autoexec_all_code(), file.path("programs", .autoexec_all_file))
  put(autoexec_code(p), file.path(lay[["programs_tfl"]], .autoexec_report_file))
  out
}

# A file tflplanner wrote before (it has a checksum) that it writes no
# more: removed, one edited by hand copied to programs/.edited/ first; the
# file's row of what the save did, or NULL (none there, or one of one's own)
.remove_old_generated <- function(f, root) {
  if (!file.exists(f)) return(NULL)
  have <- readLines(f, warn = FALSE, encoding = "UTF-8")
  chk <- sub("^#  Checksum   : *", "", grep("^#  Checksum   :", have, value = TRUE))
  if (!length(chk)) return(NULL)
  if (!.body_intact(have, chk)) .back_up_edited(f, root)
  file.remove(f)
  list(f, "removed")
}

#' Official runs of a study
#'
#' `run_batch()` runs the study's official-run program -- the ARD
#' (`programs/ard/autoexec_ard.R`), the reports
#' (`programs/tfl/autoexec_report.R`) or both (`programs/autoexec_all.R`)
#' -- which makes a batch folder `runs/<date>_<time>_<what>/` with each
#' program's log, what the run made, the R and package versions
#' (`session_info.txt`, and the study's `renv.lock` when it has one), with
#' the study's programs and definition files copied in (the folder is the
#' code: `code` is accepted and does nothing), and with
#' `data = TRUE` the data files its programs read.  `list_batches()` lists
#' a study's batch folders.
#'
#' The data kept are the files of the data catalog the run's programs read
#' ([batch_data_plan()]): each ARD program its report's datasets, each
#' report program its own (a listing's, a figure's) or the ARD taken in it
#' reads.  They go to the batch folder's `data/` under the path they have
#' in the study folder (`data/data/adam/adsl.rds`; a file outside it under
#' `data/external/`), listed in `data_manifest.csv` with their size, md5
#' and time.  With the code and the logs, that is everything the run read:
#' a run that can be made again.
#'
#' The programs are the saved ones: save the study first.  A program that is
#' not made from the SPEC as it is on file is written again before the run, as
#' [run_study()] says.
#'
#' @param study An `rtfstudy`.
#' @param parts `"ard"` (the ARD only) or `c("ard", "tfl")` (the ARD,
#'   then the reports from it).  There is no run of the reports alone:
#'   the reports of a run are made from the ARD the same run makes.
#' @param code Keep the code in the batch folder.
#' @param data Keep the data files the programs read in the batch folder.
#' @param only Programs or outputs to run; `NULL` for all.
#' @param exclude Reports to leave out (their ARD program and their report
#'   program), by output id or program name; `NULL` for none.  The batch
#'   folder's `batch.txt` lists the programs left out.
#' @param batch A named batch ([batch_sets()]): only its reports run, and
#'   the batch folder (`runs/<date>_<time>_<what>_<batch>/`) and its
#'   `batch.txt` name it.  `NULL`: every report (or `only` / `exclude`).
#' @param wait `FALSE` returns the running [processx::process] at once.
#'   The run goes on by itself: closing the app, or R, does not stop it,
#'   and a study runs one official run at a time.  On Windows the run
#'   keeps the R session's output open until it ends, so a script that
#'   reads R's output through a pipe waits for the run.
#' @return `run_batch()`: with `wait = TRUE`, a list: `ok`, `batch` (the
#'   batch folder), `result` (its run.csv), `left_out` (the
#'   reports asked for and not run: their program cannot be written from the
#'   SPEC, say; `output` tells why), `output` (what the run
#'   printed); otherwise the process.  `list_batches()`: a data frame, one
#'   row a batch folder, the newest first, with its `state` -- `"done"`
#'   (every program without error), `"failed"` (`errors` of `programs`),
#'   or `"incomplete"` (no record of its end yet: still running, or
#'   stopped) -- and when it `finished`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (needs the sample data and rtfreporter; the run is in child R processes)
#' s <- create_sample_study(run = FALSE)
#' id <- s$planner$outputs$output_id[1]  # one report
#' b <- run_batch(s, only = id)  # its ARD, then the report
#' b$ok
#' list_batches(s)[, c("batch", "state")]
#' }
#' options(old)
#' @export
run_batch <- function(study, parts = c("ard", "tfl"), code = TRUE, data = FALSE,
                      only = NULL, exclude = NULL, batch = NULL, wait = TRUE) {
  # the ARD only, or the ARD then the reports: the reports are made from
  # the ARD the same run makes, never from one an earlier run left (#790)
  parts <- match.arg(parts, c("ard", "tfl"), several.ok = TRUE)
  if (identical(parts, "tfl")) {
    stop("An official run is the ARD only (parts = \"ard\") or the ARD, ",
         "then the reports (parts = c(\"ard\", \"tfl\")): the reports are ",
         "made from the ARD the same run makes.", call. = FALSE)
  }
  # a save that did not finish, or going on: the programs may be half of
  # each (an open or a save puts them back, #1125)
  u <- .save_unfinished(study$path)
  if (!is.null(u) && u$state != "done") stop(.unfinished_condition(study$path, u))
  # one official run at a time in a study, whoever started it
  live <- .live_run(study$meta$study_id)
  if (!is.null(live)) {
    stop("An official run of ", study$meta$study_id, " is going on (started ",
         live$started, "): wait until it has finished.", call. = FALSE)
  }
  lay <- study_layout()
  prog <- if (length(parts) == 2L) file.path("programs", .autoexec_all_file) else
    file.path(lay[["programs_ard"]], .ard_autoexec_file)
  if (!file.exists(file.path(study$path, prog))) {
    stop("The study has no ", prog, " yet: save it first (an ARD definition ",
         "that does not hold writes no ARD program; see the Check tab).",
         call. = FALSE)
  }
  if (length(batch) && !batch %in% names(batch_sets(study$planner))) {
    stop("No batch named ", sQuote(batch), ": the study's are ",
         paste(sQuote(names(batch_sets(study$planner))), collapse = ", "),
         ".", call. = FALSE)
  }
  # a report whose template or code needs a package not installed: said
  # now, not as an error in the middle of the run (#682)
  if ("tfl" %in% parts) {
    .need_report_pkgs(study$planner, .batch_report_ids(study$planner, only, exclude, batch), study = study)
  }
  # the programs made from the SPEC as it is on file, never from the one
  # before: looked at once, here, before anything runs
  step <- .programs_in_step(study, .batch_report_ids(study$planner, only, exclude, batch),
                            tfl = "tfl" %in% parts, batch = TRUE)
  if (!is.null(step$problem)) {
    stop("Not run: the ARD definition does not hold, and the ARD programs there ",
         "are of the one before:\n", step$problem, call. = FALSE)
  }
  # leaving reports out, a named batch: the runner that knows how (a study
  # saved by an earlier tflplanner has an older programs/batch.R)
  runner <- readLines(file.path(study$path, "programs", .batch_file), warn = FALSE)
  if ((length(exclude) && !any(grepl("--exclude=", runner, fixed = TRUE))) ||
      (length(batch) && !any(grepl("--batch", runner, fixed = TRUE))) ||
      (isTRUE(data) && !any(grepl("--data", runner, fixed = TRUE)))) {
    stop("programs/batch.R was written by an earlier tflplanner and cannot leave ",
         "reports out, run a named batch or keep the data: save the study to ",
         "write it again.", call. = FALSE)
  }
  exclude <- c(exclude, step$stopped)
  before <- list_batches(study)$batch
  # (in the home, beside the run's record: an app opened while the run goes on, or after it ended
  # before its folder, finds it; one official run a study at a time)
  out <- .run_out_file(study$meta$study_id)
  dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
  unlink(c(out, paste0(out, ".guard")))
  # detached: the run goes on when the app (this R process) ends -- closing
  # the browser, [Close], starting the app again -- and is recorded in the
  # home so an app opened later finds it (live_runs.R)
  px <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    # the run's R reads neither the user's .Rprofile nor .Renviron (B2, the
    # user's decision 2026-11-24): its library paths are this R's, the
    # site's others after them (.child_r_env())
    c("--no-init-file", "--no-environ", prog,
      if (!code) "--no-code", if (isTRUE(data)) "--data", only,
      if (length(exclude)) paste0("--exclude=", .batch_exclude(study$planner, exclude)),
      if (length(batch)) c("--batch", batch)),
    wd = study$path,
    # the run's own R finds the packages this R does: its library paths, the
    # rest of the environment as it is ("current")
    env = c(.child_r_env(site_libs = TRUE, guard = "stop", guard_file = paste0(out, ".guard"), notify = FALSE),
            TFLPLANNER_RUN_PROGRAMS = paste(step$said, collapse = "\n"),
            TFLPLANNER_RUN_LEFT_OUT = paste(step$stopped, collapse = ", ")),
    stdout = out, stderr = "2>&1", cleanup = FALSE)
  rec <- tryCatch(.record_run(px, study, paste(parts, collapse = "+"), before, out = out),
                  error = function(e) NULL)
  if (!wait) return(px)
  px$wait()
  if (!is.null(rec)) unlink(rec)
  txt <- if (file.exists(out)) readLines(out, warn = FALSE) else character()
  b <- setdiff(list_batches(study)$batch, before)
  dir <- if (length(b)) file.path(study$path, lay[["runs"]], b[1L])
  csv <- if (!is.null(dir)) file.path(dir, "run.csv")
  list(ok = identical(px$get_exit_status(), 0L), batch = dir,
       result = if (!is.null(csv) && file.exists(csv))
         utils::read.csv(csv, colClasses = "character"),
       left_out = step$stopped, output = c(step$said, txt))
}

# The reports an official run was asked for and did not run (.programs_in_step()),
# as its batch.txt says
.run_left_out <- function(dir) {
  bt <- file.path(dir, "batch.txt")
  x <- if (file.exists(bt)) grep("^Not run +: ", readLines(bt, warn = FALSE), value = TRUE)
  as.character(unlist(strsplit(sub("^Not run +: ", "", x), ", ", fixed = TRUE)))
}

# The ARD each report reads, by the rules of the code a figure's program runs
# (.fig_ard_lines()): a report's own ARD (its id has analyses); a figure whose
# ARD source is its own or a table's reads that id, whether or not its code
# uses it.  What a report's code reads of another report's ARD is not found
# out here: that read stops the run when it happens.  A data.frame, one row
# per read:
#   report  the output id
#   reads   the id whose ARD it reads; NA when that cannot be worked out
#   kind    "own" (its own analyses) or "source" (a figure's own/table source)
#   reason  NA when resolved, else "source not in analyses", "source report
#           not found", or "lookup failed: <message>"
# A report that reads none has no row; a lookup that fails is that report's
# row, not an error.  A run must not start on a read not known.
.batch_report_reads <- function(x) {
  ids <- .ard_report_ids(x)
  out_ids <- output_ids(x)
  row <- .batch_reads_row
  got <- lapply(out_ids, function(id) tryCatch(.batch_reads_one(x, id, ids, out_ids), error = function(e) {
    row(id, NA_character_, "source", paste0("lookup failed: ", conditionMessage(e)))
  }))
  out <- do.call(rbind, c(list(row(character(), character(), character(), character())), got))
  rownames(out) <- NULL
  out
}

.batch_reads_row <- function(report, reads, kind, reason = NA_character_) {
  data.frame(report = report, reads = reads, kind = kind, reason = reason,
             stringsAsFactors = FALSE)
}

# One report's rows of .batch_report_reads(); `ids` the reports that make an
# ARD (.ard_report_ids()), `out_ids` every report.  The one decision of what
# a report reads: the official run (run_batch()) and run_study() both use it
.batch_reads_one <- function(x, id, ids = .ard_report_ids(x), out_ids = output_ids(x)) {
  row <- .batch_reads_row
  got <- if (id %in% ids) row(id, id, "own")
  if (identical(report_info(x, id)$type, "figure")) {
    src <- .fig_ard_source(x, id)
    if (src$kind %in% c("own", "table")) {
      if (src$id %in% ids) {
        if (!src$id %in% got$reads) got <- rbind(got, row(id, src$id, "source"))
      } else {
        why <- if (src$id %in% out_ids) "source not in analyses" else
          "source report not found"
        got <- rbind(got, row(id, NA_character_, "source", why))
      }
    }
  }
  got
}

# the needs of .batch_report_reads(): a named list, output id -> the ids whose
# ARD it reads (a report that reads none is not in it)
.batch_reads_needs <- function(reads) {
  r <- reads[!is.na(reads$reads), , drop = FALSE]
  lapply(split(r$reads, factor(r$report, unique(r$report))), unique)
}

# its unresolved: a named character, output id -> the reasons, joined with "; "
.batch_reads_unresolved <- function(reads) {
  r <- reads[!is.na(reads$reason), , drop = FALSE]
  vapply(split(r$reason, factor(r$report, unique(r$report))),
         function(v) paste(unique(v), collapse = "; "), "")
}

# (the needs only: a named list, output id -> output ids)
.batch_report_needs <- function(x) .batch_reads_needs(.batch_report_reads(x))

# The selected reports that read the ARD of a report that is not selected:
# a run builds the ARD of the selected reports only (#790).  `needs`: report
# -> the reports whose ARD it reads (.batch_report_needs()); `selected`: the
# reports of the run.  A data.frame, one row per pair: report, need.
.batch_missing_needs <- function(needs, selected) {
  report <- character()
  need <- character()
  for (r in intersect(names(needs), selected)) {
    m <- setdiff(needs[[r]], selected)
    report <- c(report, rep(r, length(m)))
    need <- c(need, m)
  }
  data.frame(report = report, need = need, stringsAsFactors = FALSE)
}

# The programs a report left out of a run is: its ARD program and its report
# program (an output id), or the program named
.batch_exclude <- function(x, exclude) {
  ids <- output_ids(x)
  progs <- unlist(lapply(exclude, function(e) {
    if (!e %in% ids) return(e)
    c(.ard_prog_name(e), report_info(x, e)$program)
  }))
  unique(progs[!is.na(progs) & nzchar(progs)])
}

#' @rdname run_batch
#' @export
list_batches <- function(study) {
  root <- file.path(study$path, study_layout()[["runs"]])
  dirs <- if (dir.exists(root)) sort(list.dirs(root, full.names = FALSE,
                                               recursive = FALSE),
                                     decreasing = TRUE) else character()
  # only real batch folders: a folder starting with "." (.lock ...) is the
  # runner's own
  dirs <- dirs[!startsWith(dirs, ".")]
  rows <- lapply(dirs, function(d) {
    csv <- file.path(root, d, "run.csv")
    r <- if (file.exists(csv)) tryCatch(
      utils::read.csv(csv, colClasses = "character"),
      error = function(e) NULL)
    # the programs the run left out (batch.txt's "Excluded :")
    bt <- file.path(root, d, "batch.txt")
    ex <- if (file.exists(bt)) sub("^Excluded :\\s*", "", grep("^Excluded :",
      readLines(bt, warn = FALSE), value = TRUE))
    ex <- if (length(ex) && !identical(ex[1L], "none")) ex[1L] else ""
    # (the folder's name gives when and what; the set is batch.txt's, below:
    # a name's _2, _3 is the suffix of a run started in the same second as
    # another, not a set)
    m <- regmatches(d, regexec("^([0-9]{8})_([0-9]{6})_(ard|report|all)(?:_(.*))?$",
                               d, perl = TRUE))[[1L]]
    # how it ran: batch.txt's "Kind :" (a preview), "Re-run :" (made again
    # elsewhere); only a run with `Verified : yes` is official
    btxt <- if (file.exists(bt)) readLines(bt, warn = FALSE) else character()
    kind <- if (any(grepl("^Kind +: *preview", btxt))) "preview" else
      if (any(grepl("^Re-run +:", btxt))) "rerun" else "run"
    # the named batch: batch.txt's "Batch set :" (the folder carries it too)
    set <- if (file.exists(bt <- file.path(root, d, "batch.txt"))) sub(
      "^Batch set :\\s*", "", grep("^Batch set :", readLines(bt, warn = FALSE),
                                   value = TRUE))
    set <- if (length(set) && !identical(set[1L], "none")) set[1L] else ""
    # its end: batch.txt's "Finished :" (written last); none yet, the run
    # goes on or was stopped
    fin <- if (file.exists(bt)) sub("^Finished :\\s*", "", grep(
      "^Finished :", readLines(bt, warn = FALSE), value = TRUE))
    fin <- if (length(fin)) fin[1L] else NA_character_
    errs <- if (is.null(r)) NA_integer_ else sum(r$status != "OK")
    data.frame(
      batch = d,
      started = if (length(m)) paste(
        format(as.Date(m[2L], "%Y%m%d")),
        paste(substring(m[3L], c(1L, 3L, 5L), c(2L, 4L, 6L)), collapse = ":"))
      else NA_character_,
      what = if (length(m)) m[4L] else NA_character_,
      set = set,
      programs = if (is.null(r)) NA_integer_ else nrow(r),
      errors = errs,
      state = if (is.na(fin) || is.null(r)) "incomplete" else
        if (errs > 0L) "failed" else "done",
      finished = fin,
      kind = kind,
      code = dir.exists(file.path(root, d, "programs")),
      data = dir.exists(file.path(root, d, "data")),
      excluded = ex,
      path = file.path(root, d), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, c(list(data.frame(
    batch = character(), started = character(), what = character(),
    set = character(), programs = integer(), errors = integer(),
    state = character(), finished = character(), kind = character(),
    code = logical(),
    data = logical(),
    excluded = character(), path = character())), rows))
  rownames(out) <- NULL
  out
}

# a time taken as people read it: 0:42, 12:05, 1:02:09
.elapsed_text <- function(secs) {
  secs <- max(0, round(as.numeric(secs)))
  h <- secs %/% 3600
  m <- (secs %% 3600) %/% 60
  s <- secs %% 60
  if (h > 0) sprintf("%d:%02d:%02d", h, m, s) else sprintf("%d:%02d", m, s)
}

#' Compare two official runs
#'
#' What changed between two batch folders of a study ([list_batches()]):
#' their inputs -- the data, by the md5 `data_manifest.csv` records, and
#' the code, by the md5 of the files `snapshot.csv` records, where both runs kept them
#' -- and their results (`output/`).  After a fix to the data or the
#' programs, it says whether only what was fixed changed.
#'
#' A result is `"identical"` (the same bytes), `"same but the time"` (a
#' report or a status file the same but the date and time it prints or
#' records), `"same object"` (an `.rds` read the same), `"different"`,
#' `"not made"` (the earlier run made it, this one did not) or `"new"`.
#' An input is `"added"`, `"removed"` or `"changed"` (one the same is not
#' listed); `"not kept"` when either run did not keep that input.
#'
#' @param study An `rtfstudy`.
#' @param batch A batch folder's name (`list_batches()$batch`): the later
#'   run.
#' @param against The earlier one; `NULL`: the run of the same kind (ARD,
#'   reports, both) before `batch`.
#' @return A data frame, `kind` (`"data"`, `"code"`, `"output"`), `file`,
#'   `result`; with `attr(, "batches")` (`against`, `batch`) and
#'   `attr(, "changed")` (a list: the `inputs` and the `outputs` that
#'   changed).
#' @examples
#' \donttest{
#' home <- tempfile()
#' old <- options(tflplanner.home = home)
#' setup_tflplanner(studies_root = file.path(home, "studies"))
#' p <- add_output(new_planner(series = "tflspec_v1"), "T-1")
#' s <- create_study("CMP", series = "tflspec_v1", planner = p)
#' d <- file.path(s$path, "runs")
#' # two batch folders as two official runs leave them (the second made a
#' # different RTF)
#' for (b in c("20260101_100000_report", "20260102_100000_report")) {
#'   dir.create(file.path(d, b, "output", "tfl"), recursive = TRUE)
#'   writeLines(b, file.path(d, b, "output", "tfl", "T-1.rtf"))
#'   writeLines(c("part,program,status", "tfl,programs/tfl/T-1.R,OK"),
#'              file.path(d, b, "run.csv"))
#'   writeLines("Finished : 2026-01-01 10:00:00", file.path(d, b, "batch.txt"))
#' }
#' compare_batches(s, "20260102_100000_report")
#' options(old)
#' }
#' @export
compare_batches <- function(study, batch, against = NULL) {
  lb <- list_batches(study)
  if (!batch %in% lb$batch) stop("No batch folder ", sQuote(batch), ".", call. = FALSE)
  against <- against %||% .batch_previous(lb, batch)
  if (is.na(against) || !against %in% lb$batch) {
    stop("No earlier official run to compare ", sQuote(batch), " with.", call. = FALSE)
  }
  a <- lb$path[match(against, lb$batch)]
  b <- lb$path[match(batch, lb$batch)]
  row <- function(kind, file, result) {
    data.frame(kind = rep(kind, length(file)), file = file, result = result,
               stringsAsFactors = FALSE)
  }
  # an input: by md5, where both runs kept it
  inputs <- function(kind, md5_of) {
    x <- md5_of(a)
    y <- md5_of(b)
    if (is.null(x) || is.null(y)) return(row(kind, "", "not kept"))
    f <- sort(union(names(x), names(y)))
    res <- vapply(f, function(k) {
      if (!k %in% names(x)) "added" else if (!k %in% names(y)) "removed" else
        if (identical(x[[k]], y[[k]])) "same" else "changed"
    }, "")
    row(kind, f, unname(res))[res != "same", , drop = FALSE]
  }
  data_md5 <- function(dir) {
    f <- file.path(dir, "data_manifest.csv")
    if (!file.exists(f)) return(NULL)
    m <- utils::read.csv(f, colClasses = "character")
    stats::setNames(m$md5, m$path)
  }
  code_md5 <- function(dir) {
    # the whole folder is the code: snapshot.csv records the md5 of the
    # study's files it copied (programs/, spec/, input/ ...)
    f <- file.path(dir, "snapshot.csv")
    if (!file.exists(f)) return(NULL)
    m <- utils::read.csv(f, colClasses = "character")
    m <- m[!startsWith(m$path, "data/"), , drop = FALSE]
    stats::setNames(m$md5, m$path)
  }
  outs <- sort(union(list.files(file.path(a, "output"), recursive = TRUE),
                     list.files(file.path(b, "output"), recursive = TRUE)))
  out_res <- vapply(outs, function(f) .batch_compare_file(file.path(a, "output", f),
                                                          file.path(b, "output", f)), "")
  out <- rbind(inputs("data", data_md5), inputs("code", code_md5),
               row("output", file.path("output", outs), unname(out_res)))
  rownames(out) <- NULL
  attr(out, "batches") <- c(against = against, batch = batch)
  attr(out, "changed") <- list(
    inputs = out$file[out$kind != "output" & out$result != "not kept"],
    outputs = out$file[out$kind == "output" &
                         out$result %in% c("different", "not made", "new")])
  out
}

# The official run of the same kind (ARD, reports, both) before a batch
# folder that ended (one that stopped has no results to compare); NA when
# there is none
.batch_previous <- function(lb, batch) {
  i <- match(batch, lb$batch)
  # (newest first)
  later <- seq_along(lb$batch) > i & lb$state %in% c("done", "failed")
  same <- later & lb$what %in% lb$what[i]
  k <- c(which(same), which(later))[1L]
  if (is.na(k)) NA_character_ else lb$batch[k]
}

# One result of two runs: the same bytes; else the same but the date and
# time a report prints ({DATETIME}) or a status file records; else (an
# .rds) the same R object; else different
.batch_compare_file <- function(x, y) {
  if (!file.exists(y)) return("not made")
  if (!file.exists(x)) return("new")
  if (identical(unname(tools::md5sum(x)), unname(tools::md5sum(y)))) return("identical")
  if (grepl("[.]rds$", x, ignore.case = TRUE)) {
    same <- tryCatch(identical(readRDS(x), readRDS(y)), error = function(e) FALSE)
    return(if (same) "same object" else "different")
  }
  if (grepl("[.](rtf|csv|txt)$", x, ignore.case = TRUE) &&
      identical(.batch_untimed(x), .batch_untimed(y))) return("same but the time")
  "different"
}

# a text file with its dates and times put aside: 2026-10-12 08:49:26,
# 12Oct2026  08:49 (a report's {DATETIME}), an RTF's \creatim ...; and the
# run's own folder in a path (a report's {PROGRAM_FULL}, tflspec#1300:
# runs/20261216_221051_all/programs/tfl/T-14-1-1.R): only the folder's
# name, runs/<stamp>_<what>[_<set>], is put aside, so that a program of
# another name, or of another folder, still differs
.batch_untimed <- function(f) {
  x <- readLines(f, warn = FALSE, encoding = "UTF-8")
  for (p in c("[0-9]{4}-[0-9]{2}-[0-9]{2}[ T][0-9]{2}:[0-9]{2}(:[0-9]{2})?",
              "[0-9]{1,2}[A-Za-z]{3}[0-9]{4} +[0-9]{1,2}:[0-9]{2}(:[0-9]{2})?",
              "\\\\(creatim|revtim|printim)[^}]*")) {
    x <- gsub(p, "<time>", x, perl = TRUE, useBytes = TRUE)
  }
  # (the separator / or \, which an RTF writes \\)
  gsub("(runs[/\\\\]+)[0-9]{8}_[0-9]{6}_(ard|report|all)(_[^/\\\\]*)?(?=[/\\\\])",
       "\\1<run>", x, perl = TRUE, useBytes = TRUE)
}

# A batch folder's state, short, for the runs table: running (and for how
# long, and how many of its programs are done, when its folder says so),
# done (when; how many without error), failed (how many errors), not
# finished.  `now`: the time it is (a running one's time taken).
.batch_state_text <- function(d, now = Sys.time(), t = identity) {
  started <- as.POSIXct(d$started, format = "%Y-%m-%d %H:%M:%S")
  fin <- as.POSIXct(d$finished, format = "%Y-%m-%d %H:%M:%S")
  vapply(seq_len(nrow(d)), function(i) switch(
    d$state[i],
    running = {
      took <- .elapsed_text(difftime(now, started[i], units = "secs"))
      n <- .run_progress(d$path[i])
      if (is.null(n)) sprintf(t("Running %s"), took) else
        sprintf(t("Running %s: %d of %d"), took, n[1L], n[2L])
    },
    done = sprintf(t("Done %s: %d of %d without error"), format(fin[i], "%H:%M"),
                   d$programs[i], d$programs[i]),
    failed = sprintf(t("%d errors (of %d), %s"), d$errors[i], d$programs[i],
                     format(fin[i], "%H:%M")),
    t("Not finished (stopped)")), "")
}

# How many of a running run's programs are done, and of how many (the
# runner's logs/.progress); NULL: not said (an earlier runner, or it ended)
.run_progress <- function(path) {
  f <- file.path(path, "logs", ".progress")
  if (!length(f) || !file.exists(f)) return(NULL)
  n <- tryCatch(scan(f, integer(), quiet = TRUE), error = function(e) NULL, warning = function(w) NULL)
  if (length(n) == 2L && !anyNA(n)) n
}

# a size in MB as people read it: 41 KB, 1.4 MB, 12 MB, 1.3 GB
.mb_text <- function(mb) {
  if (mb >= 1024) sprintf("%.1f GB", mb / 1024) else
    if (mb >= 10) sprintf("%.0f MB", mb) else
      if (mb >= 1) sprintf("%.1f MB", mb) else sprintf("%.0f KB", mb * 1024)
}

# What an official run made, from its batch folder: `reports` and `ards`
# (the programs of each part in run.csv), and `warnings` (issues.csv's
# warnings: output_id, text)
.run_counts <- function(path) {
  rd <- function(f) tryCatch(utils::read.csv(file.path(path, f), colClasses = "character"),
                             error = function(e) NULL, warning = function(w) NULL)
  r <- rd("run.csv")
  iss <- rd("issues.csv")
  w <- if (is.data.frame(iss) && all(c("level", "output_id", "text") %in% names(iss))) {
    iss[iss$level %in% "warning", c("output_id", "text"), drop = FALSE]
  } else data.frame(output_id = character(), text = character())
  part <- if (is.data.frame(r) && "part" %in% names(r)) r$part else character()
  list(reports = sum(part %in% "tfl"), ards = sum(part %in% "ard"), warnings = w)
}
