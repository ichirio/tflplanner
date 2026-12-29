withr_tempdir <- function(env = parent.frame()) {
  d <- tempfile("tflplanner-test")
  dir.create(d)
  withr_defer <- function() {
    # (a study in it goes with it: no later test's programs are written for
    # its setup and its series, which are no longer there)
    root <- .code_context$root
    if (!is.null(root) && startsWith(.real_path(root), paste0(.real_path(d), "/"))) {
      .code_context$opts <- NULL
      .code_context$root <- NULL
    }
    unlink(d, recursive = TRUE)
  }
  do.call(on.exit, list(substitute(withr_defer()), add = TRUE), envir = env)
  d
}

# The app looks for a newer version on the network when it starts; not in
# the tests.
options(tflplanner.check_updates = FALSE)

# shiny keeps the call stack of every promise step for its error traces; a
# whole app in shiny::testServer() has very many of them.  Not in the tests.
options(shiny.deepstacktrace = FALSE)

# a figure design of the sample study (its YAML spec, as the app reads it)
sample_fig_design <- function(id) {
  .planner_from_yaml(
    system.file("sample", "SAMPLE-01", package = "tflplanner"))$fig_designs[[id]]
}

# The study code context (.use_study()) is the R session's: no test starts
# with one another test left (#680).  Reset when the helpers load, and for
# each test that makes a home (local_home()): none while it runs, the one
# before put back after it.
.code_context$opts <- NULL
.code_context$root <- NULL
local_code_context <- function(env = parent.frame()) {
  old <- list(opts = .code_context$opts, root = .code_context$root)
  .code_context$opts <- NULL
  .code_context$root <- NULL
  restore <- function() {
    .code_context$opts <- old$opts
    .code_context$root <- old$root
  }
  do.call(on.exit, list(substitute(restore()), add = TRUE), envir = env)
  invisible(old)
}

# The slowest test files (the whole app's server driven through
# shiny::testServer(), whole-study builds) start with skip_if_quick(): the
# quick check on a pull request into next sets TFLPLANNER_QUICK=true and leaves
# them out.  They run everywhere else -- locally, on each push to next, on pull
# requests into main and nightly (R-CMD-check.yaml).
skip_if_quick <- function() {
  if (identical(tolower(Sys.getenv("TFLPLANNER_QUICK")), "true")) {
    testthat::skip("slow file: left out of the quick check (TFLPLANNER_QUICK=true)")
  }
  invisible(TRUE)
}

# The tflspec of tflplanner#742's pair: adam_levels define_xml /
# define_spec / none (unset none).  Until it is installed the tests that
# write a study's programs under those values are skipped.
skip_if_no_define_levels <- function() {
  ok <- tryCatch({
    tflspec:::.adam_levels_check("define_xml", "adam_levels")
    TRUE
  }, error = function(e) FALSE)
  testthat::skip_if_not(ok, "tflspec does not take adam_levels: define_xml yet (tflplanner#742's pair)")
}

# The sample study as create_sample_study(run = FALSE) makes it, built once
# per R session (each test process) into a cache folder under tempdir() and
# taken off the cache home's list (unregister_study(): what tflplanner keeps
# goes into the folder, .tflplanner/).  A test gets its own copy of the
# folder, registered in its own home (register_study() takes the kept state
# back), its code context set as create_sample_study() sets it: about 1 s
# instead of 13 (#747).  The cache is never a test's study:
# each test copies it, so the tests stay independent.  test-sample*.R and
# test-study.R test create_sample_study() itself.
.sample_cache <- new.env(parent = emptyenv())
.sample_cache_dir <- function() {
  d <- .sample_cache$dir
  if (!is.null(d) && dir.exists(d)) return(d)
  h <- tempfile("tflplanner-sample-cache")
  dir.create(h)
  old_home <- options(tflplanner.home = h)
  # the test's code context and program cache as they were (as
  # .with_study_context() keeps them): the build leaves nothing behind
  old_ctx <- list(opts = .code_context$opts, root = .code_context$root)
  old_cache <- as.list(.program_cache, all.names = TRUE)
  on.exit({
    options(old_home)
    .code_context$opts <- old_ctx$opts
    .code_context$root <- old_ctx$root
    rm(list = ls(.program_cache, all.names = TRUE), envir = .program_cache)
    list2env(old_cache, envir = .program_cache)
  }, add = TRUE)
  suppressMessages(setup_tflplanner(studies_root = file.path(h, "ws")))
  s <- suppressMessages(create_sample_study(run = FALSE, home = h))
  unregister_study(s$meta$study_id, home = h)
  .sample_cache$dir <- s$path
  s$path
}
sample_study_copy <- function(home = tflplanner_home()) {
  src <- .sample_cache_dir()
  root <- studies_root(home)
  to <- file.path(root, basename(src))
  if (file.exists(to)) stop("A folder '", basename(src), "' is already there: ", to, call. = FALSE)
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  if (!file.copy(src, root, recursive = TRUE, copy.date = TRUE)) {
    stop("The sample study cache was not copied to ", root, call. = FALSE)
  }
  s <- suppressMessages(register_study(to, home = home))
  # the code context create_sample_study() leaves (its save_study()): the
  # programs written as this study's setup has them (#680)
  .use_study(s$path)
  s
}

# The company's tokens of the core series tflspec_v1 (its options.yml
# `tokens:`: COMPANY, STATUS), which tflspec's built-in page header says.  A
# token with no value stops a report's code (tflspec#1065), so a study made
# from a bare planner (new_planner()) is given them: `p` with them as the
# tokens sheet's study rows.  `sample_tokens_file()`: the file itself, for a folder
# that has no study made by the app.
sample_tokens_file <- function() {
  f <- file.path(tflspec::tfl_series_dir("tflspec_v1"), "options.yml")
  stopifnot(file.exists(f))
  f
}
with_sample_tokens <- function(p) {
  tk <- yaml::read_yaml(sample_tokens_file())$tokens
  p$sheets$tokens <- rbind(.normalize_sheet(p$sheets$tokens, "tokens"), .normalize_sheet(
    data.frame(output_id = NA_character_, name = names(tk), value = unlist(tk, use.names = FALSE)), "tokens"))
  p
}

# The study's setup a planner's save writes (programs/study_setup.R,
# study_setup_code(): its sections common, ARD and page, tflspec#1038)
setup_code_of <- function(p, meta = list(study_id = "X")) {
  i <- .study_setup_inputs(p)
  study_setup_code(meta, study = i$study, ard = i$ard, setup = i$setup)
}

# study_setup.R's record_report(), the function alone, from its lines,
# after the folders' names it reads (path_spec ...: the series' R files in
# its fingerprint; the data folders, read from the data root, left out), as
# study_setup.R sets them above it
record_report_code <- function(code) {
  i <- grep("^record_report <- function", code)
  c(grep('^path_[a-z_]+ *<- "[^"]*"$', code, value = TRUE),
    code[i:(i - 1L + match("}", code[i:length(code)]))])
}

# a line put into a file after the line that starts with `head`, its bytes
# otherwise kept (its line ends too)
insert_after_line <- function(f, head, line) {
  txt <- rawToChar(readBin(f, "raw", file.size(f)))
  nl <- if (grepl("\r\n", txt, fixed = TRUE)) "\r\n" else "\n"
  at <- regexpr(paste0("(^|\n)", head, "[^\n]*\n"), txt, useBytes = TRUE)
  stopifnot(at > 0L)
  end <- at + attr(at, "match.length") - 1L
  bytes <- charToRaw(txt)
  writeBin(c(bytes[seq_len(end)], charToRaw(paste0(line, nl)),
             bytes[-seq_len(end)]), f)
}

# SAMPLE-01 with a report whose template has a column header argument (T-HDR)
header_study <- function(home) {
  s <- suppressMessages(sample_study_copy(home))
  # (its copy of the series: tflspec's as installed)
  file.copy(list.files(tflspec::tfl_series_dir("tflspec_v1"), full.names = TRUE),
            file.path(tflspec::.study_series_root(s$path), "tflspec_v1"), recursive = TRUE, overwrite = TRUE)
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(
    "T-HDR", "table", label = "Demographics",
    template = list(name = "tflspec_v1/t_summary",
                    args = list(population = "SAF", by = "TRT01A", continuous = "AGE", total = TRUE))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "Demographics", population = "SAF")
  suppressWarnings(suppressMessages(save_study(s, home = home)))
}
