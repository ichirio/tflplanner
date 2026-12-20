# The runner of a study's official runs (moved from tflspec, tflspec#1412's
# follow-up: the app owns the workflow).
#
# The runner is base R, so the study's programs run without tflspec or
# tflplanner.  It makes a batch folder `runs/<date>_<time>_<what>/`, copies
# the study's `programs/`, `spec/`, `input/`, `study.yml` and `renv.lock`
# into it, and runs the programs there: what they make lands in the folder's
# own `output/` and `logs/`, never in the study's.  The data are read through
# the data root (`run_paths.R`).  The folder holds three entry files
# (`autoexec_all.R`, `autoexec_ard.R`, `autoexec_report.R`) that run it again
# elsewhere (never in place in a study's `runs/`) and, at the end,
# `issues.csv` and a `batch.txt` ending in `Verified : yes`.  Each ARD
# program saves its report's ARD to its own file
# (`output/ard/report/<id>.rds`); at the end of a run that made ARDs the
# runner calls the study's `collect_ard()` (`programs/study_helpers.R`)
# once, which writes the study ARD (`output/ard/ard.rds`) and
# `ard_status.csv`.  A path outside the study that a run would read stops it
# before any folder is made.
#
# .runner_file() is the runner file shipped with tflplanner
# (inst/batch/runner.R).  .runner_code() returns the code of a study's
# `batch.R` without its banner and without the call that starts a run (the
# program that sources the runner adds it, as it differs between the
# autoexec files): the lists of the study's programs, written as R, then the
# runner's lines.
#
# The manifest is a named list; every element is required.  Character
# vectors are never `NA`.
#   root        the folder of the runs (a string)
#   study       the study's id (study.yml's `study_id`), written into each
#               run's batch.txt: .run_index_read() counts only the runs of
#               its study
#   spec        the study's spec folder (a string), whose md5 batch.txt
#               records
#   programs    list(ard = , tfl = ) of the programs, each a character
#               vector of paths, in the order they run
#   ard_outputs named character: the ARD program's file name (a name of
#               `programs$ard`'s files) -> the output it makes
#   report_ids  named character: a report program (an element of
#               `programs$tfl`) -> its output id
#   needs       named list: a report program -> the reports whose ARD it
#               reads; list() for none
#   unresolved  named character: a report program -> why the ARD it reads
#               cannot be worked out (a run that selects it does not start);
#               character() for none
#   sets        named list: the name of a batch -> its outputs; list() for none
#   outputs     named list: a report program -> the files it makes
#   support     list(ard = , tfl = , all = ) of character vectors: the files
#               kept with the code of a run
#   data        named list: a program -> the data files it reads; list() for
#               none
#   data_vars   named character: a data catalog path -> the data-folder
#               variable (`path_adam`) the generated code reads it through,
#               or "" when no variable maps it.  A path of `data` that no
#               variable maps stops the run, except the files of input/ard/
#   data_dirs   named character: the layout key -> the study's data folder,
#               copied with --data; a string in the study's code that starts
#               with one stops the run (it bypasses the data root)
#   sources     the files the study's keys `source` name; each inside
#               programs/, spec/ or input/
#   check_code  the study's own code files the user writes (company_setup.R,
#               study_user.R, programs/ard/functions/*.R; not the generated
#               study_helpers.R), scanned before the run: a string constant
#               with the shape of an absolute path (/dir/, //server/, C:/,
#               ~/), one holding a separator and a `..` segment, or one that
#               starts with a data folder stops the run, naming file and
#               line.  A line ending in `# tfl: not a path` is not scanned.
#   kind        "run" (an official run) or "preview"; batch.txt records it;
#               only a "run" ends in `Verified : yes`
#   paths       named list with optional `data` (named character, dataset ->
#               file; a preview reads these outside the study),
#               `company_setup`, `study_user` and `output` (strings); list()
#               when not used.  A "run" takes none.
#
# The end record.  A program's `status` is ERROR when its exit status is not
# 0, or when it has an error-level issue from any source (a log line, an
# error stored in the ARD, a condition of class error, a declared output not
# made).  An ERROR program with no error issue gets one from the log, "the
# program ended with status N; see <log>".  The log patterns match R's own
# prefixes in English and Japanese.  `errors` in run.csv, `Errors :` and
# `N of M program(s) without error` in batch.txt follow the same rule, and
# the runner ends with status 1 when any program is ERROR.
#
# A missing or wrong element of the manifest stops with a message that
# names it.  Returns the code, one element per line.
.runner_code <- function(manifest) {
  .runner_check(manifest)
  m <- manifest
  bq <- function(x) encodeString(x, quote = "`")
  vec <- function(v, names = NULL, indent = "  ") {
    if (!length(v)) return("character()")
    s <- .runner_q(v)
    if (!is.null(names)) s <- paste(bq(names), "=", s)
    paste0("c(\n", paste0(indent, s, collapse = ",\n"), ")")
  }
  vlist <- function(...) {
    v <- list(...)
    paste0("list(\n", paste0("  ", names(v), " = ",
                             vapply(v, vec, "", indent = "    "),
                             collapse = ",\n"), "\n)")
  }
  # (an empty vector is character(): c() would be NULL)
  inline <- function(v) {
    if (!length(v)) return("character()")
    paste0("c(", paste(.runner_q(v), collapse = ", "), ")")
  }
  # a named list of vectors: one element per line, `name` = c(...)
  nlist <- function(l, one) {
    if (!length(l)) return("list()")
    paste0("list(\n", paste0("  ", bq(names(l)), " = ", vapply(l, one, ""),
                             collapse = ",\n"), ")")
  }
  paths_code <- if (!length(m$paths)) "list()" else {
    one <- vapply(names(m$paths), function(k) {
      if (identical(k, "data")) vec(unname(m$paths$data), names(m$paths$data), indent = "    ")
      else .runner_q(m$paths[[k]])
    }, "")
    paste0("list(\n", paste0("  ", bq(names(m$paths)), " = ", one, collapse = ",\n"), ")")
  }
  c("# ---- the study's programs, in the order they run ---------------------------",
    paste0(".batch_root <- ", .runner_q(m$root)),
    paste0(".batch_study <- ", .runner_q(m$study)),
    paste0(".batch_spec <- ", .runner_q(m$spec)),
    paste0(".batch_programs <- ", vlist(ard = m$programs$ard,
                                        tfl = m$programs$tfl)),
    "# the output each ARD program makes",
    paste0(".batch_ard_outputs <- ", vec(unname(m$ard_outputs),
                                         names(m$ard_outputs))),
    "# the output each report program makes",
    paste0(".batch_report_ids <- ", vec(unname(m$report_ids),
                                        names(m$report_ids))),
    "# a report program -> the reports whose ARD it reads (a run that selects",
    "# the report but not these reports does not start)",
    paste0(".batch_needs <- ", nlist(m$needs, function(v) vec(v, indent = "    "))),
    "# a report program -> why the ARD it reads cannot be worked out (a run",
    "# that selects it does not start)",
    paste0(".batch_unresolved <- ", vec(unname(m$unresolved), names(m$unresolved))),
    "# the named batches (the report list's `batches`): name -> outputs",
    paste0(".batch_sets <- ", nlist(m$sets, inline)),
    "# what each report program makes",
    paste0(".batch_outputs <- ", nlist(m$outputs, inline)),
    "# kept with the code of a run",
    paste0(".batch_support <- ", vlist(ard = m$support$ard, tfl = m$support$tfl,
                                       all = m$support$all)),
    "# the data files each program reads (the data catalog's; --data keeps them)",
    paste0(".batch_data <- ", nlist(m$data, inline)),
    "# a catalog path -> the data-folder variable that reads it (\"\": none)",
    paste0(".batch_data_vars <- ", vec(unname(m$data_vars), names(m$data_vars))),
    "# the data folders: copied with --data; no string of the code may start with one",
    paste0(".batch_data_dirs <- ", vec(unname(m$data_dirs), names(m$data_dirs))),
    "# the files the study's keys `source` name: inside programs/, spec/ or input/",
    paste0(".batch_sources <- ", inline(m$sources)),
    "# the study's own code, scanned for paths outside the folder",
    paste0(".batch_check_code <- ", inline(m$check_code)),
    "# run or preview",
    paste0(".batch_kind <- ", .runner_q(m$kind)),
    "# a preview's files outside the study (data, company_setup, study_user, output)",
    paste0(".batch_paths <- ", paths_code),
    "",
    readLines(.runner_file(), warn = FALSE, encoding = "UTF-8"))
}

# The manifest .runner_code() takes: every field there, of its type, and the
# names agreeing with each other.  Stops with a message naming the field.
.runner_fields <- c("root", "study", "spec", "programs", "ard_outputs", "report_ids",
                    "needs", "unresolved", "sets", "outputs", "support", "data",
                    "data_vars", "data_dirs", "sources", "check_code", "kind", "paths")

.runner_check <- function(manifest) {
  bad <- function(field, what) {
    stop(".runner_code(): `manifest$", field, "` ", what, call. = FALSE)
  }
  is_chr <- function(x) is.character(x) && !anyNA(x)
  is_str <- function(x) is_chr(x) && length(x) == 1L && nzchar(x)
  named <- function(x) !is.null(names(x)) && !anyNA(names(x)) &&
    all(nzchar(names(x))) && !anyDuplicated(names(x))
  if (!is.list(manifest) || is.data.frame(manifest) ||
      (length(manifest) && !named(manifest))) {
    stop(".runner_code(): `manifest` must be a named list.", call. = FALSE)
  }
  miss <- setdiff(.runner_fields, names(manifest))
  if (length(miss)) bad(miss[[1L]], "is missing.")
  extra <- setdiff(names(manifest), .runner_fields)
  if (length(extra)) bad(extra[[1L]], "is not a field of the manifest.")
  m <- manifest
  for (f in c("root", "study", "spec")) {
    if (!is_str(m[[f]])) bad(f, "must be one non-empty string.")
  }
  p <- m$programs
  if (!is.list(p) || !all(c("ard", "tfl") %in% names(p))) {
    bad("programs", "must be a list with `ard` and `tfl`.")
  }
  for (f in c("ard", "tfl")) {
    if (!is_chr(p[[f]])) {
      bad("programs", paste0("`", f, "` must be a character vector."))
    }
  }
  named_chr <- function(f) {
    x <- m[[f]]
    if (!is_chr(x) || (length(x) && !named(x))) {
      bad(f, "must be a named character vector (unique names).")
    }
  }
  named_lst <- function(f) {
    x <- m[[f]]
    if (!is.list(x) || !all(vapply(x, is_chr, NA)) ||
        (length(x) && !named(x))) {
      bad(f, "must be a named list of character vectors (unique names).")
    }
  }
  named_chr("ard_outputs")
  named_chr("report_ids")
  named_chr("unresolved")
  named_chr("data_vars")
  named_chr("data_dirs")
  for (f in c("sources", "check_code")) {
    if (!is_chr(m[[f]])) bad(f, "must be a character vector.")
  }
  if (!is_str(m$kind) || !m$kind %in% c("run", "preview")) {
    bad("kind", "must be \"run\" or \"preview\".")
  }
  pa <- m$paths
  if (!is.list(pa) || is.data.frame(pa) || (length(pa) && !named(pa)) ||
      !all(names(pa) %in% c("data", "company_setup", "study_user", "output"))) {
    bad("paths", paste("must be a named list with elements among `data`,",
                       "`company_setup`, `study_user` and `output`."))
  }
  for (k in intersect(names(pa), c("company_setup", "study_user", "output"))) {
    if (!is_str(pa[[k]])) bad("paths", paste0("`", k, "` must be one non-empty string."))
  }
  if ("data" %in% names(pa) &&
      (!is_chr(pa$data) || (length(pa$data) && !named(pa$data)))) {
    bad("paths", "`data` must be a named character vector (dataset -> file).")
  }
  if (identical(m$kind, "run") && length(pa)) {
    bad("paths", "must be list() for a kind of \"run\".")
  }
  named_lst("needs")
  named_lst("sets")
  named_lst("outputs")
  named_lst("data")
  s <- m$support
  if (!is.list(s) || !all(c("ard", "tfl", "all") %in% names(s)) ||
      !all(vapply(s[c("ard", "tfl", "all")], is_chr, NA))) {
    bad("support", paste("must be a list with character vectors `ard`,",
                         "`tfl` and `all`."))
  }
  # the runner finds an ARD program's output by its file name: one name, one
  # program
  d <- basename(p$ard)[duplicated(basename(p$ard))]
  if (length(d)) {
    bad("programs", paste0("`ard` has two programs named ", d[[1L]], "."))
  }
  # the names agree
  not_in <- function(x, set) setdiff(x, set)
  d <- not_in(names(m$ard_outputs), basename(p$ard))
  if (length(d)) {
    bad("ard_outputs", paste0("names an ARD program that is not in ",
                              "`programs$ard`: ", d[[1L]], "."))
  }
  for (f in c("report_ids", "needs", "unresolved", "outputs")) {
    d <- not_in(names(m[[f]]), p$tfl)
    if (length(d)) {
      bad(f, paste0("names a program that is not in `programs$tfl`: ",
                    d[[1L]], "."))
    }
  }
  d <- not_in(p$tfl, names(m$report_ids))
  if (length(d)) {
    bad("report_ids", paste0("has no output for the program ", d[[1L]], "."))
  }
  d <- not_in(p$tfl, names(m$outputs))
  if (length(d)) {
    bad("outputs", paste0("has no files for the program ", d[[1L]], "."))
  }
  if (!file.exists(.runner_file()) || !nzchar(.runner_file())) {
    stop(".runner_code(): the runner file is not installed.", call. = FALSE)
  }
  invisible(TRUE)
}

.runner_file <- function() {
  system.file("batch", "runner.R", package = "tflplanner")
}

# A string as an R string literal in the runner's head: tflspec's quoter
# (its q(), tflspec#1179 E1), so batch.R reads the same as the programs
# tflspec writes.  `"` and `\` are escaped, a control character too; NA is
# NA.  A letter beyond ASCII stays as it is where R runs in UTF-8; in
# another locale it is written \uXXXX (base R would write <U+30C6>, which R
# does not read back).
.runner_q <- function(x) {
  x <- enc2utf8(as.character(x))
  out <- encodeString(x, quote = '"')
  if (isTRUE(l10n_info()[["UTF-8"]])) return(out)
  wide <- which(!is.na(x) & grepl("[^ -~\t\n\r]", x, useBytes = TRUE))
  out[wide] <- vapply(x[wide], function(s) {
    one <- vapply(utf8ToInt(s), function(k) {
      if (k > 0xFFFF) return(sprintf("\\U%08x", k))
      if (k > 127L) return(sprintf("\\u%04x", k))
      e <- encodeString(intToUtf8(k), quote = '"')
      substr(e, 2L, nchar(e) - 1L)
    }, "")
    paste0('"', paste(one, collapse = ""), '"')
  }, "", USE.NAMES = FALSE)
  out
}
