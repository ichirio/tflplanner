# The study's programs, run as an official run runs them (#e2e, 10/29): a
# study saved (save_study()), its programs run in a child R (run_batch())
# that attaches only what programs/study_setup.R attaches and finds the
# packages through R_LIBS -- every kind of report the app makes: the
# sample's tables, figures and listing; tables from templates converted to
# code and a listing started from the data; one report set's run; a report
# adopted from the AI's draft;
# every template of tflspec.  A report that fails for a known reason of
# tflspec's (its message below) is skipped, so the test runs it again once
# tflspec is fixed; any other failure fails.
#
# Slow (several minutes): not on CRAN, not on CI.

# tflspec's known failures, by their message (none now: the four found on
# 10/29 -- tfl_tpl() without tflspec::, PARAMN, ancova's endsWith(), a
# record-level grade taken from ADSL -- were fixed in tflspec 45b466be and
# eb4d6e05; a new one goes here while tflspec fixes it)
e2e_known <- character()

e2e_skip <- function() {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("rtfreporter")
}

# the child R finds this session's packages (a library set by .libPaths()
# is not the child's otherwise)
e2e_libs <- function(env = parent.frame()) {
  withr::local_envvar(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep), .local_envir = env)
}

# The reports' programs (programs/ard/<id>.R, then programs/tfl/<id>.R) run
# again after the official run, each by a child R whose library has this
# session's packages but not tflspec nor tflplanner (an official run gives
# its children this R's library): a generated program runs without them
# (tflspec 6-2-7).  Fails for each program that stops, with its output's end.
e2e_expect_no_tflspec <- function(s, ids) {
  lib <- withr::local_tempdir()
  link <- if (.Platform$OS.type == "windows") Sys.junction else file.symlink
  for (l in setdiff(normalizePath(.libPaths()), normalizePath(.Library))) {
    for (p in setdiff(list.files(l), c("tflspec", "tflplanner"))) {
      if (!file.exists(file.path(lib, p))) link(file.path(l, p), file.path(lib, p))
    }
  }
  # (no user's .Renviron either: its R_LIBS_USER would come back)
  renv <- file.path(lib, ".Renviron")
  file.create(renv)
  env <- c("current", R_LIBS = lib, R_LIBS_USER = lib, R_LIBS_SITE = lib, R_ENVIRON_USER = renv)
  rscript <- file.path(R.home("bin"), "Rscript")
  run <- function(args) processx::run(rscript, args, wd = s$path, env = env, error_on_status = FALSE,
                                      stderr_to_stdout = TRUE, timeout = 300)
  expect_identical(run(c("-e", "cat(requireNamespace('tflspec', quietly = TRUE))"))$stdout, "FALSE")
  # (every ARD first: a figure may read another report's)
  for (f in c(file.path("programs", "ard", paste0(ids, ".R")), file.path("programs", "tfl", paste0(ids, ".R")))) {
    if (!file.exists(file.path(s$path, f))) next
    r <- run(f)
    if (r$status != 0L) {
      code <- readLines(file.path(s$path, f), warn = FALSE)
      fail(sprintf("%s without tflspec: exit status %s; its output ends:\n%s\n(its lines naming tflspec: %s)",
                   f, r$status, paste(utils::tail(strsplit(r$stdout, "\n")[[1L]], 6L), collapse = "\n"),
                   paste(trimws(grep("tflspec::", code, value = TRUE, fixed = TRUE)), collapse = " | ")))
    }
  }
  invisible(TRUE)
}

# An official run, waited for.  A run that makes no batch folder stopped
# before any program ran (its runner, programs/batch.R, in the child R):
# every report is "not run" and no report's log says why -- the child's
# exit status and the end of its output are the failure
e2e_run <- function(s, ...) {
  r <- run_batch(s, c("ard", "tfl"), ..., wait = TRUE)
  if (is.null(r$batch)) {
    fail(sprintf("the official run made no batch folder (exit status %s); its output ends:\n%s",
                 if (isTRUE(r$ok)) "0" else "not 0",
                 paste(utils::tail(r$output, 30L), collapse = "\n")))
  }
  invisible(r)
}

# a study of tflspec's example ADaM, registered in the test's home
e2e_study <- function(id, datasets, home) {
  d <- file.path(studies_root(home), id)
  dir.create(file.path(d, study_layout()[["adam"]]), recursive = TRUE)
  dat <- list()
  for (x in datasets) {
    e <- new.env()
    utils::data(list = x, package = "tflspec", envir = e)
    dat[[x]] <- e[[x]]
    saveRDS(e[[x]], file.path(d, study_layout()[["adam"]], paste0(x, ".rds")))
  }
  invisible(tfl_ai_study_init(d, adam = study_layout()[["adam"]], study_id = id, overwrite = TRUE))
  # (the study's copy of the whole series, as create_study() makes one:
  # tflspec's kit copies none)
  invisible(tfl_copy_templates(d, series = test_series))
  invisible(suppressMessages(register_study(d, home = home)))
  list(path = d, data = dat)
}

# each report's status after the run, and the first error its logs say
e2e_results <- function(s, ids) {
  st <- study_status(s)
  st <- st[st$output_id %in% ids, c("output_id", "status"), drop = FALSE]
  st$error <- vapply(st$output_id, function(id) {
    lg <- list.files(s$path, paste0("^", id, "[.]log$"), recursive = TRUE, full.names = TRUE)
    msg <- ""
    for (g in lg) {
      x <- readLines(g, warn = FALSE)
      e <- grep("Error|error", x)
      if (length(e)) msg <- paste(msg, paste(x[e[1]:min(length(x), e[1] + 3L)], collapse = " "))
    }
    # (the run's logs keep the error's first line only: its ARD program
    # run again for the whole message)
    if (!st$status[match(id, st$output_id)] %in% c("ok", "current", "done")) {
      f <- file.path("programs", "ard", paste0(id, ".R"))
      if (file.exists(file.path(s$path, f))) {
        out <- tryCatch(processx::run(file.path(R.home("bin"), "Rscript"), f, wd = s$path,
                                      env = c("current", R_LIBS = Sys.getenv("R_LIBS")),
                                      error_on_status = FALSE, timeout = 300),
                        error = function(e) list(stdout = "", stderr = conditionMessage(e)))
        out <- c(out$stdout, out$stderr)
        msg <- paste(msg, paste(out, collapse = " "))
      }
    }
    msg
  }, "", USE.NAMES = FALSE)
  st
}

# every report ok; one failing for a known reason of tflspec's skipped
e2e_expect_ok <- function(res) {
  ok <- res$status %in% c("ok", "current", "done")
  known <- vapply(res$error, function(m) {
    k <- names(e2e_known)[vapply(e2e_known, function(p) grepl(p, m), NA)]
    if (length(k)) k[1L] else NA_character_
  }, "", USE.NAMES = FALSE)
  for (i in which(!ok & is.na(known))) {
    fail(sprintf("%s: %s (%s)", res$output_id[i], res$status[i], trimws(res$error[i])))
  }
  expect_true(any(ok) || any(!is.na(known)))
  if (any(!ok & !is.na(known))) {
    skip(sprintf("tflspec, known: %s", paste(sprintf("%s (%s)", res$output_id[!ok & !is.na(known)],
                                                     known[!ok & !is.na(known)]), collapse = ", ")))
  }
}

test_that("the sample study's official run makes every report", {
  e2e_skip()
  home <- local_home()
  e2e_libs()
  s <- suppressMessages(create_sample_study(run = FALSE, home = home))
  s <- suppressMessages(save_study(s, home = home, fill_widths = TRUE))
  e2e_run(s)
  res <- e2e_results(s, s$planner$outputs$output_id)
  expect_identical(nrow(res), nrow(s$planner$outputs))
  e2e_expect_ok(res)
  e2e_expect_no_tflspec(s, s$planner$outputs$output_id)
})

# a report from a template, converted to code as the template card's
# button does it (tflspec::tfl_template_to_spec()); `population` the
# report's (the argument's, for a template that still takes it)
e2e_tpl_code <- function(p, id, name, args, kind = "table", population = args$population %||% NA_character_) {
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(id, kind, label = name,
                           template = list(name = name, args = args)), population)
  sp <- .code_spec(p)
  b <- tflspec::tfl_template_to_spec(o, sp$study)
  # (a code report names its kind's style, PR-3b: no template report)
  expect_false(.names_template(b, sp$study$dir))
  .spec_add_output(p, b, label = name, population = population)
}

test_that("tables from templates converted to code and a listing started from the data run; a report set's run makes its own", {
  e2e_skip()
  home <- local_home()
  e2e_libs()
  st <- e2e_study("CODE-1", c("adsl", "adae"), home)
  s <- suppressMessages(open_study("CODE-1", home = home))
  p <- s$planner
  p <- e2e_tpl_code(p, "C-DM", "demog", list(by = "TRT01A", continuous = "AGE", categorical = "SEX"),
                    population = "SAF")
  p <- e2e_tpl_code(p, "C-AE", "hierarchical", list(population = "SAF", by = "TRT01A", hierarchy = c("AEBODSYS", "AEDECOD")))
  p <- e2e_tpl_code(p, "C-AEGR", "ae_max_grade", list(population = "SAF", by = "TRT01A"))
  p <- first_listing(p, "F-LAE", file.path(study_layout()[["adam"]], "adae.rds"), st$data$adae, columns = c("USUBJID", "AEDECOD", "AESEV"),
                     group = "TRT01A")
  p <- .set_report_batches(p, "C-DM", "Topline")
  s$planner <- p
  s <- suppressMessages(save_study(s, home = home, fill_widths = TRUE))
  # (code reports: no template left in their files, only their style)
  for (id in c("C-DM", "C-AE", "C-AEGR")) {
    o <- tflspec::tfl_read_output(file.path(s$path, "spec", "outputs", paste0(id, ".yml")))
    expect_false(.names_template(o, s$path), info = id)
  }
  # the report set alone: its programs only
  before <- list_batches(s)$batch
  e2e_run(s, batch = "Topline")
  b <- setdiff(list_batches(s)$batch, before)
  expect_length(b, 1L)
  r <- utils::read.csv(file.path(s$path, "runs", b, "run.csv"), stringsAsFactors = FALSE)
  expect_setequal(r$program, c("programs/ard/C-DM.R", "programs/tfl/C-DM.R"))
  expect_true(all(r$status == "OK"))
  # every report
  e2e_run(s)
  e2e_expect_ok(e2e_results(s, c("C-DM", "C-AE", "C-AEGR", "F-LAE")))
})

test_that("a report adopted from the AI's draft is in the run and runs", {
  e2e_skip()
  home <- local_home()
  e2e_libs()
  st <- e2e_study("AI-2", c("adsl"), home)
  s <- suppressMessages(open_study("AI-2", home = home))
  s$planner <- first_table(s$planner, "F-DM", file.path(study_layout()[["adam"]], "adsl.rds"), st$data$adsl, population = "SAFFL",
                           group = "TRT01A", variables = c("AGE", "SEX"))
  s <- suppressMessages(save_study(s, home = home))
  # the AI's draft of another report: that report's file under a new id
  o <- tflspec::tfl_read_output(file.path(st$path, "spec", "outputs", "F-DM.yml"))
  o$id <- "A-DM"
  dir.create(file.path(st$path, "ai", "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
  tflspec::tfl_write_output(o, file.path(st$path, "ai", "spec", "outputs", "A-DM.yml"))
  invisible(suppressMessages(tfl_ai_adopt(st$path, "A-DM")))
  s <- suppressMessages(reload_from_spec("AI-2", home = home))
  expect_true("A-DM" %in% s$planner$outputs$output_id)
  s <- suppressMessages(save_study(s, home = home, fill_widths = TRUE))
  e2e_run(s)
  e2e_expect_ok(e2e_results(s, c("F-DM", "A-DM")))
})

test_that("every template of tflspec makes its report in an official run", {
  e2e_skip()
  home <- local_home()
  e2e_libs()
  st <- e2e_study("TPL-ALL", c("adsl", "adae", "adlb", "adtte", "adrs", "advs", "adex", "adtr"), home)
  s <- suppressMessages(open_study("TPL-ALL", home = home))
  dat <- st$data
  first <- function(x) as.character(unique(x[!is.na(x)]))[1L]
  # (a visit with the most changes from baseline of the parameter: an
  # ANCOVA needs subjects in each arm)
  lb <- dat$adlb[dat$adlb$PARAMCD %in% first(dat$adlb$PARAMCD) & !is.na(dat$adlb$CHG) &
                   !is.na(dat$adlb$AVISIT) & dat$adlb$AVISIT != "BASELINE", ]
  visit <- names(sort(table(as.character(lb$AVISIT)), decreasing = TRUE))[1L]
  # what the dialog's fields would hold, as typed
  typed <- list(population = "SAF", hierarchy = c("AEBODSYS", "AEDECOD"), by = "TRT01A",
                group = "TRT01A", visit = visit,
                params = as.character(unique(dat$adlb$PARAMCD))[1:2], variable = "AGE",
                columns = "USUBJID\nAEDECOD\nAESEV")
  param_of <- list(ancova = first(dat$adlb$PARAMCD), mean_ci = first(dat$adlb$PARAMCD),
                   mean_se = first(dat$adlb$PARAMCD), forest_hr = first(dat$adtte$PARAMCD),
                   waterfall = first(dat$adtr$PARAMCD))
  data_of <- list(ancova = "ADLB", listing = "ADAE", param_change = "ADLB")
  # (km_table and stat_block read an ARD defined in the ARD step: not from
  # the template alone; pk_conc reads ADPC, which this study has not: its ARD
  # definition would not hold, and no report would have an ARD)
  tp <- tflspec::tfl_templates()
  # (disposition needs its status variable, EOSSTT, which this study has not)
  tp <- tp[!tp$name %in% c("km_table", "stat_block", "pk_conc", "disposition"), , drop = FALSE]
  pops <- s$planner$ard$populations
  saf <- as.list(pops[match("SAF", pops$population_id), intersect(c("population_id", "dataset", "where"),
                                                                    names(pops)), drop = FALSE])
  p <- s$planner
  ids <- character()
  for (i in seq_len(nrow(tp))) {
    n <- tp$name[i]
    prm <- tflspec::tfl_template_params(n)
    args <- list()
    for (x in .tpl_shown(prm)) {
      if (!isTRUE(x$required)) next
      v <- switch(x$name, param = param_of[[n]], data = data_of[[n]], typed[[x$name]])
      args[[x$name]] <- .tpl_value(v, .tpl_type(x), x)
    }
    if (n %in% c("summary", "demog", "stf_t02_demog")) {
      args <- c(args, list(continuous = "AGE", categorical = "SEX"))
    }
    # (km's param is not required, but ADTTE has several: tflspec#727 stops then)
    if (identical(n, "km")) args$param <- first(dat$adtte$PARAMCD)
    # (the analysis set: an argument, or the report's `population:` when the
    # template hides it -- demog, stf_t02_demog)
    pop <- if ("population" %in% names(prm)) "SAF" else NA_character_
    steps <- NULL
    if (.tpl_own_data(prm)) {
      steps <- .tpl_steps_from("ADTTE", saf, first(dat$adtte$PARAMCD))
      pop <- "SAF"
    }
    id <- paste0("X-", gsub("_", "-", n))
    o <- tflspec::tfl_output(id, tp$kind[i], label = n,
                             template = list(name = n, args = args),
                             data = if (length(steps)) list(steps = steps))
    if (!is.na(pop)) o <- tflspec::tfl_set_report_set(o, pop)
    p <- .spec_add_output(p, o, label = n, population = pop)
    ids <- c(ids, id)
  }
  if ("X-forest-hr" %in% ids) p <- set_fig_ard_source(p, "X-forest-hr", "own")
  s$planner <- p
  s <- suppressWarnings(suppressMessages(save_study(s, home = home, fill_widths = TRUE)))
  e2e_run(s)
  res <- e2e_results(s, ids)
  expect_identical(sort(res$output_id), sort(ids))
  e2e_expect_ok(res)
  e2e_expect_no_tflspec(s, ids)
})

test_that("a figure of a series template, the same as figure: {name, args} and a table's ARD taken in run (tflspec 6-2-7)", {
  e2e_skip()
  home <- local_home()
  e2e_libs()
  st <- e2e_study("NOTFL-1", c("adsl", "adtte"), home)
  s <- suppressMessages(open_study("NOTFL-1", home = home))
  args <- list(by = "TRT01A", population = "SAF", param = "PFS")
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output("F-KM", "figure", label = "KM",
                           template = list(name = "tflspec_v1/km_simple", args = args)), "SAF")
  p <- .spec_add_output(s$planner, o, label = "KM", population = "SAF")
  p <- e2e_tpl_code(p, "C-KM", "tflspec_v1/km_simple", args, kind = "figure", population = "SAF")
  p <- e2e_tpl_code(p, "C-DM", "demog", list(by = "TRT01A", continuous = "AGE", categorical = "SEX"),
                    population = "SAF")
  s$planner <- p
  s <- suppressMessages(save_study(s, home = home, fill_widths = TRUE))
  km <- tflspec::tfl_read_output(file.path(s$path, "spec", "outputs", "C-KM.yml"))
  expect_identical(km$figure$name, "km_curves")
  e2e_run(s)
  # C-DM's ARD, handed over as another program's, then used by C-DM
  f <- file.path(withr_tempdir(), "c_dm_cro.rds")
  saveRDS(study_ard_rows(s, "C-DM"), f)
  import_ard(s, f, output_id = "C-DM")
  s$planner <- use_imported_ard(s$planner, "C-DM", "c_dm_cro.rds")
  s <- suppressMessages(save_study(s, home = home, fill_widths = TRUE))
  expect_true(any(grepl("c_dm_cro.rds", readLines(file.path(s$path, "programs", "tfl", "C-DM.R")),
                        fixed = TRUE)))
  e2e_run(s)
  e2e_expect_ok(e2e_results(s, c("F-KM", "C-KM", "C-DM")))
  e2e_expect_no_tflspec(s, c("F-KM", "C-KM", "C-DM"))
})
