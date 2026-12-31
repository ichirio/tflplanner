# The study's programs, run as an official run runs them (#e2e, 10/29): a
# study saved (save_study()), its programs run in a child R (run_batch())
# that attaches only what programs/study_setup.R attaches and finds the
# packages through R_LIBS -- every kind of report the app makes: the
# sample's tables, figures and listing; tables from templates converted to
# code and a listing of l_records; one report set's run; a report
# adopted from the AI's draft;
# every template of the series.  A report that fails for a known reason of
# tflspec's (its message below) is skipped, so the test runs it again once
# tflspec is fixed; any other failure fails.
#
# Slow (several minutes): not on CRAN, and only with TFLPLANNER_HEAVY=true (the
# whole suites before a merge, the night's run), as the other heavy tests.

# tflspec's known failures, by their message (none now: the four found on
# 10/29 were fixed in tflspec 45b466be and eb4d6e05; a new one goes here
# while tflspec fixes it)
e2e_known <- character()

e2e_skip <- function() {
  skip_on_cran()
  skip_if_not(identical(tolower(Sys.getenv("TFLPLANNER_HEAVY")), "true"),
              "heavy test: set TFLPLANNER_HEAVY=true")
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
  sp <- .code_spec(p)
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(id, kind, label = name,
                           template = list(name = name, args = args)), population, sp$study)
  b <- tflspec::tfl_template_to_spec(o, sp$study)
  # (a code report names its kind's style, PR-3b: no template report)
  expect_false(.names_template(b, sp$study$dir))
  .spec_add_output(p, b, label = name, population = population)
}

test_that("tables from templates converted to code and a listing of l_records run; a report set's run makes its own", {
  e2e_skip()
  home <- local_home()
  e2e_libs()
  st <- e2e_study("CODE-1", c("adsl", "adae"), home)
  s <- suppressMessages(open_study("CODE-1", home = home))
  p <- s$planner
  p <- e2e_tpl_code(p, "C-DM", "tflspec_v1/t_summary", list(population = "SAF", by = "TRT01A",
                                                             continuous = "AGE", categorical = "SEX"))
  p <- e2e_tpl_code(p, "C-AE", "tflspec_v1/t_hierarchy", list(population = "SAF", by = "TRT01A",
                                                               hierarchy = c("AEBODSYS", "AEDECOD")))
  p <- e2e_tpl_code(p, "C-AEGR", "tflspec_v1/t_hierarchy", list(population = "SAF", by = "TRT01A",
                                                                 worst_var = "AESEV",
                                                                 worst_levels = c("MILD", "MODERATE", "SEVERE")))
  # the listing as the app adds one now: a report of l_records, converted to code
  p <- e2e_tpl_code(p, "F-LAE", "tflspec_v1/l_records", list(
    population = "SAF", from = "ADAE",
    columns = list(list(vars = "USUBJID"), list(vars = "AEDECOD"), list(vars = "AESEV"))),
    kind = "listing")
  p <- .set_report_batches(p, list(`C-DM` = "Topline"))
  s$planner <- p
  s <- suppressMessages(save_study(s, home = home, fill_widths = TRUE))
  # (code reports: no template left in their files, only their style)
  for (id in c("C-DM", "C-AE", "C-AEGR", "F-LAE")) {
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

# a converted template report as an AI's draft: without plan_empty()'s `records_none()`, which a draft may not call
e2e_draft_content <- function(o) Filter(function(it) !identical(it$fn, "plan_empty"), o$content)

test_that("a report adopted from the AI's draft is in the run and runs", {
  e2e_skip()
  home <- local_home()
  e2e_libs()
  st <- e2e_study("AI-2", c("adsl"), home)
  s <- suppressMessages(open_study("AI-2", home = home))
  s$planner <- e2e_tpl_code(s$planner, "F-DM", "tflspec_v1/t_summary", list(
    population = "SAF", by = "TRT01A", continuous = "AGE", categorical = "SEX"))
  s <- suppressMessages(save_study(s, home = home))
  # the AI's draft of another report: that report's file under a new id
  o <- tflspec::tfl_read_output(file.path(st$path, "spec", "outputs", "F-DM.yml"))
  o$id <- "A-DM"
  o$content <- e2e_draft_content(o)
  dir.create(file.path(st$path, "ai", "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
  tflspec::tfl_write_output(o, file.path(st$path, "ai", "spec", "outputs", "A-DM.yml"))
  invisible(suppressMessages(tfl_ai_adopt(st$path, "A-DM")))
  s <- suppressMessages(reload_from_spec("AI-2", home = home))
  expect_true("A-DM" %in% s$planner$outputs$output_id)
  s <- suppressMessages(save_study(s, home = home, fill_widths = TRUE))
  e2e_run(s)
  e2e_expect_ok(e2e_results(s, c("F-DM", "A-DM")))
})

test_that("an adopted draft without a label: the list's title fills it, and a report with no title anywhere warns in the official run", {
  e2e_skip()
  home <- local_home()
  e2e_libs()
  st <- e2e_study("AI-3", c("adsl"), home)
  s <- suppressMessages(open_study("AI-3", home = home))
  s$planner <- e2e_tpl_code(s$planner, "F-DM", "tflspec_v1/t_summary", list(
    population = "SAF", by = "TRT01A", continuous = "AGE", categorical = "SEX"))
  s <- suppressMessages(save_study(s, home = home))
  # two drafts of that report with no `label:`; the list of reports has a title for one
  o <- tflspec::tfl_read_output(file.path(st$path, "spec", "outputs", "F-DM.yml"))
  o$label <- NA_character_
  o$content <- e2e_draft_content(o)
  dir.create(file.path(st$path, "ai", "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
  for (id in c("A-TITLED", "A-NONE")) {
    o$id <- id
    tflspec::tfl_write_output(o, file.path(st$path, "ai", "spec", "outputs", paste0(id, ".yml")))
  }
  tf <- file.path(st$path, "spec", "toc.yml")
  toc <- tflspec::.yaml_read(tf)
  toc$outputs <- c(toc$outputs, list(list(id = "A-TITLED", kind = "table", label = "Title of the list")))
  writeLines(yaml::as.yaml(toc), tf)
  r <- suppressMessages(tfl_ai_adopt(st$path, c("A-TITLED", "A-NONE")))
  expect_identical(stats::setNames(r$title, r$output_id), c(`A-TITLED` = "filled", `A-NONE` = "missing"))
  s <- suppressMessages(reload_from_spec("AI-3", home = home))
  s <- suppressMessages(save_study(s, home = home, fill_widths = TRUE))
  run <- e2e_run(s)
  # the page of the filled one has the list's title; the other has none, and the run says so
  prog <- function(id) readLines(file.path(s$path, "programs", "tfl", paste0(id, ".R")), warn = FALSE)
  expect_false(any(grepl("^# untitled:", prog("A-TITLED"))))
  expect_true(any(grepl("Title of the list", prog("A-TITLED"), fixed = TRUE)))
  expect_true(any(grepl("^# untitled:", prog("A-NONE"))))
  bp <- if (dir.exists(run$batch)) run$batch else file.path(s$path, run$batch)
  iss <- utils::read.csv(file.path(bp, "issues.csv"), colClasses = "character")
  w <- iss[iss$level == "warning" & grepl("has no title", iss$text), , drop = FALSE]
  expect_true("A-NONE" %in% w$output_id)
  expect_false("A-TITLED" %in% w$output_id)
  e2e_expect_ok(e2e_results(s, c("F-DM", "A-TITLED", "A-NONE")))
})

test_that("every template of the study's series makes its report in an official run", {
  e2e_skip()
  home <- local_home()
  e2e_libs()
  st <- e2e_study("TPL-ALL", c("adsl", "adae", "adlb", "adtte", "adrs", "advs", "adex", "adtr"), home)
  s <- suppressMessages(open_study("TPL-ALL", home = home))
  dat <- st$data
  p <- s$planner
  ids <- character()
  # (the values of the test: helper-template-values.R, the quick check's too)
  for (cs in template_value_cases(s$path, dat)) {
    o <- tflspec::tfl_set_report_set(tflspec::tfl_output(cs$id, cs$kind, label = cs$short,
                                                         template = list(name = cs$name, args = cs$args)), "SAF")
    p <- .spec_add_output(p, o, label = cs$short, population = "SAF")
    ids <- c(ids, cs$id)
  }
  s$planner <- p
  s <- suppressWarnings(suppressMessages(save_study(s, home = home, fill_widths = TRUE)))
  e2e_run(s)
  res <- e2e_results(s, ids)
  expect_identical(sort(res$output_id), sort(ids))
  e2e_expect_ok(res)
  e2e_expect_no_tflspec(s, ids)
})

test_that("a figure of a series template, the same as its content card and a table's ARD taken in run (tflspec 6-2-7)", {
  e2e_skip()
  home <- local_home()
  e2e_libs()
  st <- e2e_study("NOTFL-1", c("adsl", "adtte"), home)
  s <- suppressMessages(open_study("NOTFL-1", home = home))
  args <- list(by = "TRT01A", population = "SAF", param = "PFS")
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output("F-KM", "figure", label = "KM",
                           template = list(name = "tflspec_v1/f_km_fn", args = args)), "SAF")
  p <- .spec_add_output(s$planner, o, label = "KM", population = "SAF")
  p <- e2e_tpl_code(p, "C-KM", "tflspec_v1/f_km_fn", args, kind = "figure", population = "SAF")
  p <- e2e_tpl_code(p, "C-DM", "tflspec_v1/t_dm_baseline", list(population = "SAF", by = "TRT01A",
                                                                 continuous = "AGE", categorical = "SEX"))
  s$planner <- p
  s <- suppressMessages(save_study(s, home = home, fill_widths = TRUE))
  km <- tflspec::tfl_read_output(file.path(s$path, "spec", "outputs", "C-KM.yml"))
  expect_null(km$figure)
  expect_identical(km$content[[1L]]$fn, "km_curves")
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

# The cells of a table's RTF that hold numbers, in the order they stand (the
# page's date and program name are no cell of a table)
e2e_number_cells <- function(f) {
  x <- paste(readLines(f, warn = FALSE), collapse = "\n")
  x <- gsub("\\\\u160\\?", " ", x)
  cells <- strsplit(x, "\\cell", fixed = TRUE)[[1L]]
  cells <- trimws(gsub("\\s+", " ", gsub("\\\\[a-z]+-?[0-9]* ?|[{}]", "", sub("^.*\\\\ri[0-9]+ ", "", cells))))
  cells[grepl("^[-0-9. ,()%]+$", cells) & nzchar(cells)]
}

test_that("the difference columns, sort_by risk_diff, min_diff, min_pct_in a group: official run, the program's RTF equals the preview's numbers, no expression left as text", {
  e2e_skip()
  home <- local_home()
  e2e_libs()
  st <- e2e_study("DIFF-1", c("adsl", "adae"), home)
  # (three groups: a third of Drug X's subjects are Drug Y's)
  for (x in c("adsl", "adae")) {
    a <- st$data[[x]]
    a$TRT01A <- as.character(a$TRT01A)
    a$TRT01A[a$USUBJID %in% unique(st$data$adsl$USUBJID[st$data$adsl$TRT01A == "Drug X"])[c(TRUE, FALSE, FALSE)]] <- "Drug Y"
    saveRDS(a, file.path(st$path, study_layout()[["adam"]], paste0(x, ".rds")))
  }
  s <- suppressMessages(open_study("DIFF-1", home = home))
  p <- s$planner
  mk <- function(p, id, name, args, kind = "table") {
    o <- tflspec::tfl_set_report_set(tflspec::tfl_output(id, kind, label = id, template = list(name = name, args = args)), "SAF")
    .spec_add_output(p, o, label = id, population = "SAF")
  }
  three <- c("Drug X", "Drug Y")
  ev <- list(list(id = "ANY", label = "Any adverse event", where = "TRUE", data = "rec_sub"))
  p <- mk(p, "D-HD", "tflspec_v1/t_hierarchy", list(population = "SAF", by = "TRT01A", hierarchy = c("AEBODSYS", "AEDECOD"),
            ref_group = "Control", compare = three, min_diff = 5, sort_by = "risk_diff"))
  p <- mk(p, "D-HP", "tflspec_v1/t_hierarchy", list(population = "SAF", by = "TRT01A", hierarchy = c("AEBODSYS", "AEDECOD"),
            min_pct = 10, min_pct_in = "Drug X"))
  p <- mk(p, "D-EV", "tflspec_v1/t_event", list(population = "SAF", by = "TRT01A", from = "ADAE", ref_group = "Control", compare = three,
            events = ev))
  p <- mk(p, "D-RP", "tflspec_v1/f_rate_plot", list(population = "SAF", by = "TRT01A", ref_group = "Control", compare = "Drug X",
            row_var = "AEDECOD", min_pct = 20, min_pct_in = "Drug X", sort_by = "none"), kind = "figure")
  s$planner <- p
  s <- suppressWarnings(suppressMessages(save_study(s, home = home, fill_widths = TRUE)))
  e2e_run(s)
  ids <- c("D-HD", "D-HP", "D-EV", "D-RP")
  res <- e2e_results(s, ids)
  expect_identical(sort(res$output_id), sort(ids))
  e2e_expect_ok(res)
  e2e_expect_no_tflspec(s, ids)
  # (no R expression written into a program as text)
  for (id in ids) for (k in c("ard", "tfl")) {
    f <- file.path(s$path, "programs", k, paste0(id, ".R"))
    expect_true(file.exists(f), info = f)
    x <- readLines(f, warn = FALSE)
    x <- x[!grepl("^\\s*#", x)]
    expect_false(any(grepl("\"[^\"]*(local\\(|study\\$|function\\()[^\"]*\"", x)), info = f)
  }
  # (the official run's tables, then the preview's: the same numbers)
  rtf <- function(id) list.files(s$path, paste0("^", id, "[.]rtf$"), recursive = TRUE, full.names = TRUE)[1L]
  official <- lapply(c("D-HD", "D-HP", "D-EV"), function(id) { f <- rtf(id); expect_true(file.exists(f), info = id); e2e_number_cells(f) })
  for (id in c("D-HD", "D-HP", "D-EV", "D-RP")) expect_true(file.exists(rtf(id)), info = id)
  # (the rate plot's order, sort_by: written into its program)
  expect_true(any(grepl("sort_by", readLines(file.path(s$path, "programs", "tfl", "D-RP.R"), warn = FALSE))))
  for (i in seq_along(official)) expect_true(length(official[[i]]) > 3L, info = as.character(i))
  for (i in seq_along(official)) {
    id <- c("D-HD", "D-HP", "D-EV")[i]
    tflspec::tfl_run_output(id, dir = s$path)
    expect_identical(e2e_number_cells(rtf(id)), official[[i]], info = id)
  }
})

# the printed page of a report of a run, as text
e2e_page_text <- function(s, run, id) {
  bp <- if (dir.exists(run$batch)) run$batch else file.path(s$path, run$batch)
  paste(readLines(file.path(bp, "output", "tfl", paste0(id, ".rtf")), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

test_that("a study's lists (defaults.yml) reach the pages the app's saved programs print: an arm with no subject a column of N = 0, a category a row of 0; a report that names its own list is not touched (SR1546, SR1548)", {
  e2e_skip()
  home <- local_home()
  e2e_libs()
  st <- e2e_study("LISTS-1", "adsl", home)
  writeLines(c("codelists:", "  TRT01A:", "    - {value: Control, label: Study Comparator}",
               "    - {value: Placebo, label: Study Placebo}", "    - {value: Drug X, label: Study Active}",
               "  RACE:", "    - {value: WHITE, label: Study White}", "    - {value: NATIVE, label: Study Native}"),
             file.path(st$path, "spec", "defaults.yml"))
  s <- suppressMessages(open_study("LISTS-1", home = home))
  args <- list(population = "SAF", by = "TRT01A", categorical = "RACE")
  p <- e2e_tpl_code(s$planner, "T-STUDY", "tflspec_v1/t_summary", args)
  p <- e2e_tpl_code(p, "T-OWN", "tflspec_v1/t_summary", args)
  o <- .spec_output(p, "T-OWN")
  o$codelists <- list(RACE = list(list(value = "WHITE", label = "Own White"), list(value = "ASIAN", label = "Own Asian"),
                                    list(value = "BLACK OR AFRICAN AMERICAN", label = "Own Black"), list(value = "OTHER", label = "Own Other")))
  p <- .spec_set_output(p, "T-OWN", o)
  s$planner <- p
  s <- suppressMessages(save_study(s, home = home, fill_widths = TRUE))
  run <- e2e_run(s)
  e2e_expect_ok(e2e_results(s, c("T-STUDY", "T-OWN")))
  pg <- e2e_page_text(s, run, "T-STUDY")
  expect_match(pg, "Study Placebo", fixed = TRUE)
  expect_match(pg, "(N=0)", fixed = TRUE)
  expect_match(pg, "Study Native", fixed = TRUE)
  own <- e2e_page_text(s, run, "T-OWN")
  expect_match(own, "Own White", fixed = TRUE)
  expect_no_match(own, "Study Native", fixed = TRUE)
  expect_no_match(own, "Study White", fixed = TRUE)
})
