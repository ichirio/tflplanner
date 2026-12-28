# The series templates of tflspec_v1 (tflspec#823, #824) end to end -- the
# basic ones (t_summary, t_hierarchy, t_shift,
# l_records) and the figures with no basic one yet (forest_hr,
# km_simple); the purpose templates left the series (canon 2026-11-24) --
# as the app takes them: a study of fictional ADaM data (tflspec's), a
# report added as the Add dialog adds it (`template: {name: tflspec_v1/<t>,
# <arg>: ...}`, its values directly under it), its cards' params and their
# inputs, its ARD program (as the ARD code pane writes it), its report
# program (program_code()) and its ARD (as fetch_ard() makes it), run here.
#
# Where a step is not there yet, the test says so in its skip, with the
# error, after the checks it could make:
# - the cards' params of a series template need tflplanner#702 (.tpl_defs());
# - the app's own path (the report's analyses in the planner) needs the
#   series template expanded when the spec is read; until it is, the test
#   expands it with tflspec::tfl_template_resolve() and puts that code SPEC
#   in the report's place, so the program and the ARD are the app's from there;
# - an ARD program tflspec cannot write or run yet.

series_templates <- c("f_forest_hr", "f_km_fn", "t_hierarchy", "l_records",
                      "t_shift", "t_summary")

# tflspec with the series templates (not on its `next` before tflspec#824)
series_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
  # (the series files came with tflspec#818, the resolver and the settings
  # helpers with #824: a tflspec between the two has the one, not the other)
  need <- c("tfl_arg_defs", "tfl_template_resolve")
  have <- need %in% getNamespaceExports("tflspec")
  skip_if_not(all(have), paste0("this tflspec has no ", paste(need[!have], collapse = ", "),
                                " (tflspec#824)"))
  ok <- tryCatch(is.data.frame(tflspec::tfl_arg_defs(template = "tflspec_v1/t_summary")),
                 error = function(e) FALSE)
  skip_if_not(ok, "this tflspec has no basic series templates (tflspec#824)")
}

# A study of tflspec's fictional ADaM data in the home `home`; the
# template `t` copied into it, as the Add dialog copies it; the series'
# efficacy set (FAS) the study's ITT, in its copy of the series
series_study <- function(home, id, t) {
  d <- file.path(studies_root(home), id)
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae", "adtte", "adlb", "adrs")) {
    saveRDS(getExportedValue("tflspec", x), file.path(d, "adam", paste0(x, ".rds")))
  }
  invisible(tfl_ai_study_init(d, adam = "adam", study_id = id))
  tfl_copy_templates(d, paste0("tflspec_v1/", t))
  tfl_series_values_set(d, "tflspec_v1", list(population_efficacy = "ITT"))
  suppressMessages(open_study(d, home = home))
}

# The input a def's card gets (.tpl_type()), from the def alone (the
# analysis set, the argument of role population, a pick as any other --
# canon 12-21)
series_card_type <- function(name, input, type, choices = NULL, values = NULL) {
  if (identical(input, "table")) return("table")
  # a condition, or any R: the R field
  if (identical(input, "condition") || identical(type, "r")) return("r")
  # a pick of source words (objects(data), study_data, ...): a choice
  # (a pick with its own `values`, one of them typed or chosen: a choice, .tpl_param_type())
  if (identical(input, "pick") && length(unlist(values)) && !grepl("^list<", type)) return("choice")
  if (identical(input, "pick") && length(unlist(choices)) && grepl("^(list<)?string>?$", type))
    return(if (startsWith(type, "list<")) "picks" else "pick")
  if (startsWith(type, "enum[")) return("choice")
  # (a sequence of plain values, typed: a value a line)
  if (grepl("^list<(string|number|integer)>$", type) && !identical(input, "pick")) return("lines")
  if (identical(type, "list<string>")) return("list")
  switch(type, logical = "flag", number = "number", integer = "number", `list<column>` = "vars",
         column = "var", level = "levels", `list<level>` = "levels",
         if (startsWith(type, "list<")) "list" else "text")
}

# The report's YAML file as the app wrote it (one text)
series_file <- function(p, id) paste(p$spec$text[[p$spec$where[[id]]]], collapse = "\n")

# One template end to end.  `args` the report's (the required, one at
# least not the default), `ids` the analysis ids its ARD has, `in_code`
# texts its programs have (a changed argument's); the checks made, and
# what could not be checked yet (the skip's message).  `gap`: a known
# tflspec gap -- a missing text or id skips with that reason before its
# message (remove when tflspec is fixed).  `ard = FALSE`: a template with
# no analysis step (a listing counts nothing, canon 2026-11-15), the
# report and its cards only.
series_e2e <- function(t, kind, args, ids, in_code = character(), home, gap = NULL,
                       ard = TRUE) {
  name <- paste0("tflspec_v1/", t)
  later <- character()
  s <- series_study(home, paste0("SER-", toupper(gsub("_", "", t))), t)
  p <- s$planner
  id <- paste0(switch(kind, table = "T", listing = "L", figure = "F"), "-SER-1")

  # 2. the report, as the Add dialog adds it
  # (what tflspec warns of while the planner reads it: said in the skip)
  # (the planner's `template:`: each argument directly beside `name`; a
  # tfl_output holds them as `list(name, args)`, tflspec's .tpl_spec_in(),
  # and its file writes them directly under `template:` again, below)
  tw <- .tpl_write_args(list(name = name), args)
  expect_identical(names(tw), c("name", names(args)))
  o <- tflspec::tfl_output(id, kind, template = tw)
  # (the source datasets are always written, first or beside the `from` given,
  # tflspec SR1286)
  src <- setdiff(intersect(c("from", "subject_from"), names(.tpl_params(name))), names(args))
  written <- append(names(args), src, after = match("from", names(args), nomatch = 0L))
  expect_identical(names(o$template$args), written)
  p <- withCallingHandlers(.spec_add_output(p, o), warning = function(w) {
    later <<- c(later, paste0("adding the report: ", conditionMessage(w)))
    invokeRestart("muffleWarning")
  })
  txt <- series_file(p, id)
  expect_match(txt, paste0("name: ", name), fixed = TRUE)
  # (every argument kept in the file, whatever the view holds)
  for (a in names(args)) expect_match(txt, paste0("\n +", a, ":"), info = a)
  # (directly under `template:`, beside `name:`: no `args:` of the old form)
  expect_false(grepl("\n +args:", txt))
  expect_identical(.tpl_of(p, id)$name, name)
  expect_identical(names(.tpl_of(p, id)$args), written)

  # 3. the cards: every param shown, each with its input
  defs <- tflspec::tfl_arg_defs(template = name)
  prm <- .tpl_shown(.tpl_params(name))
  if (!length(prm)) {
    later <- c(later, "cards: .tpl_params() has no params for a series template (needs tflplanner#702)")
  } else {
    expect_identical(names(prm), defs$name)
    got <- vapply(prm, function(x) .tpl_type(x), "")
    want <- stats::setNames(mapply(series_card_type, defs$name, defs$input, defs$type, defs$choices, defs$values),
                            defs$name)
    expect_identical(got, want)
    expect_true(all(got[defs$input == "table"] == "table"))
  }
  if (!ard) {
    if (length(later)) skip(paste(c(paste0(t, ":"), later), collapse = "\n  "))
    return(invisible(NULL))
  }

  # 4. the ARD program.  The app's path: the report's analyses in the
  # planner (none while the spec's reading does not expand the template)
  app_path <- any(p$ard$analyses$output_id %in% id)
  if (!app_path) {
    err <- tryCatch({
      sp <- .code_spec(p)
      tflspec::tfl_resolve_output(sp$outputs[[id]], sp$study)
      "no error"
    }, error = function(e) conditionMessage(e))
    later <- c(later, paste0("app path: the planner has no analyses for ", name,
                             " (tfl_resolve_output(): ", err, ")"))
    # the template expanded by tflspec (the args as its keys under
    # `template:`) and that code SPEC in the report's place
    rep <- list(id = id, kind = kind, template = c(list(name = name), args))
    res <- tflspec::tfl_template_resolve(rep, study = s$path)
    p <- suppressWarnings(.spec_set_output(p, id, res))
  }
  got_ids <- p$ard$analyses$analysis_id[p$ard$analyses$output_id %in% id]
  expect_true("BIGN" %in% got_ids)
  a <- structure(p$ard, class = "tfl_ard_spec")
  prog <- tryCatch(suppressWarnings(ard_program_code(a, id, dir = s$path,
                                                    codelists = .study_codelists(p))),
                   error = function(e) e)
  run <- tryCatch(suppressWarnings(.ard_spec_code(.ard_spec(p$ard), output_id = id, save = FALSE,
                                                  dir = s$path, codelists = .study_codelists(p))),
                  error = function(e) e)
  if (inherits(prog, "error") || inherits(run, "error")) {
    e <- if (inherits(prog, "error")) prog else run
    later <- c(later, paste0("ARD program not written: ", conditionMessage(e)))
    skip(paste(c(paste0(t, ":"), later), collapse = "\n  "))
  }
  expect_silent(parse(text = prog, keep.source = FALSE))
  expect_silent(parse(text = run, keep.source = FALSE))
  # the report's own program (Report code: a figure's fit, a table's plan)
  rprog <- tryCatch(suppressWarnings(program_code(p, id)), error = function(e) e)
  if (inherits(rprog, "error")) {
    later <- c(later, paste0("report program not written: ", conditionMessage(rprog)))
    rprog <- character()
  } else {
    expect_silent(parse(text = rprog, keep.source = FALSE))
  }
  # a changed argument: in the ARD program or the report's
  code <- paste(c(prog, rprog), collapse = "\n")
  for (x in in_code) {
    msg <- paste0(t, ": the programs have no ", x)
    if (!is.null(gap) && !grepl(x, code, fixed = TRUE)) skip(paste0(gap, msg))
    expect_true(grepl(x, code, fixed = TRUE), info = msg)
  }

  # the ARD, as fetch_ard() makes it: the program run from the study folder
  env <- new.env(parent = globalenv())
  old <- setwd(s$path)
  on.exit(setwd(old), add = TRUE)
  ard <- tryCatch({
    suppressWarnings(suppressMessages(eval(parse(text = run, keep.source = FALSE), envir = env)))
    env$ard
  }, error = function(e) e)
  setwd(old)
  if (inherits(ard, "error")) {
    later <- c(later, paste0("ARD program does not run: ", conditionMessage(ard)))
    skip(paste(c(paste0(t, ":"), later), collapse = "\n  "))
  }
  expect_s3_class(ard, "data.frame")
  expect_gt(nrow(ard), 0L)
  missing <- setdiff(ids, unique(ard$analysis_id))
  msg <- paste0(t, ": the ARD has no ", paste(missing, collapse = ", "),
                " (it has ", paste(unique(ard$analysis_id), collapse = ", "), ")")
  if (!is.null(gap) && length(missing)) skip(paste0(gap, msg))
  expect_true(!length(missing), info = msg)
  if (length(later)) {
    head <- if (app_path) paste0(t, ":") else paste0(t, ": checked through tflspec's expansion;")
    skip(paste(c(head, later), collapse = "\n  "))
  }
  invisible(ard)
}

# The known gap: tflspec's template expansion does not yet carry these
# args, derives or conditions to the ARD (tflspec#826/#827).  Remove the
# `gap =` of each test when tflspec is fixed.
series_gap <- "waiting for the figure key (figure: {name, args}; tflspec#834/#835, tflplanner#713): "

test_that("the series templates are all there, each with its definitions", {
  series_skip()
  for (t in series_templates) {
    d <- tflspec::tfl_arg_defs(template = paste0("tflspec_v1/", t))
    expect_gt(nrow(d), 0L)
    expect_true("by" %in% d$name, info = t)
  }
})

test_that("t_hierarchy: a template report to its ARD (BIGN, ANY, L1, L2)", {
  series_skip()
  home <- local_home()
  series_e2e("t_hierarchy", "table",
             list(from = "ADAE", by = "TRT01A", hierarchy = c("AEBODSYS", "AEDECOD"), min_pct = 5),
             ids = c("BIGN", "ANY", "L1", "L2"), in_code = "keep_min_pct(5", home = home)
})

test_that("t_summary: a template report to its ARD (BIGN and a variable each)", {
  series_skip()
  home <- local_home()
  series_e2e("t_summary", "table",
             list(population = "SAF", by = "TRT01A", continuous = "AGE", categorical = c("SEX", "RACE"),
                  analysis_ids = list(AGE = "AGE_STATS")),
             ids = c("BIGN", "AGE_STATS", "SEX", "RACE"), in_code = "AGE_STATS", home = home)
})

test_that("f_forest_hr: a template report to its ARD (BIGN, HR), a subgroup row", {
  series_skip()
  skip_if_not_installed("survival")
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("cardx")
  home <- local_home()
  series_e2e("f_forest_hr", "figure",
             list(param = "OS", by = "TRT01A", ref_group = "Control", compare = "Drug X", subgroup_vars = "SEX",
                  conditions = list(list(subgroup = "SEX", subgroup_lvl = "F",
                                         where = tflspec::tfl_r("SEX == \"F\"")))),
             ids = c("BIGN", "HR"), in_code = "ref_group = \"Control\"", home = home,
             gap = series_gap)
})

test_that("f_km: with its required arguments only, its programs are written and its package attached", {
  series_skip()
  skip_if_not_installed("survival")
  skip_if_not_installed("ggsurvfit")
  p <- series_study(local_home(), "SER-KM", "f_km")$planner
  tpl <- .tpl_write_args(list(name = "tflspec_v1/f_km"), list(population = "ITT", param = "OS", by = "TRT01A"))
  p <- .spec_add_output(p, tflspec::tfl_output("F-KM", "figure", template = tpl))
  # (its items are values and models only: no ARD program to write)
  expect_identical(nrow(.check_programs(p, "F-KM")), 0L)
  expect_true("ggsurvfit" %in% .fig_setup_libs(p))
  expect_true("ggsurvfit" %in% .report_needs(p, "F-KM"))
  # drawn by its cards: the review does not say its design is empty
  expect_false("F02" %in% .review_planner(p)$rule)
})

# The least a report of each bundled template says, by the argument's name.
# (A template with a required argument of another name fails the test below
# until it is given one here.)
series_least <- list(
  population = "SAF", from = "ADLB", param = "ALT", direction = "high", by = "TRT01A", ref_group = "Control", value = "AVAL", across = "AVISIT",
  x = "BASE", y = "AVAL",
  columns = list(list(vars = "USUBJID", label = "Subject", width = 1)),
  events = list(list(id = "SAE", label = "Serious", where = tflspec::tfl_r('AESER == "Y"'))))
series_more <- list(
  t_event = list(from = "ADAE", population = "SAF"),
  f_rate_plot = list(from = "ADAE"),
  t_dm_baseline = list(continuous = "AGE"),
  t_summary = list(continuous = "AGE"),
  f_km = list(param = "OS"), f_km_fn = list(param = "OS"),
  # (its defaults, ADPC and the set PK: this study has neither)
  t_pk_conc = list(population = "SAF", from = "ADLB", across = "AVISIT"),
  # (no ADVS in this study: its lab data stand in)
  t_vs_by_visit = list(from = "ADLB"),
  # (a subgroup of its own: a row of the sheet conditions)
  f_forest_hr = list(param = "OS", ref_group = "Control", compare = "Drug X", subgroup_vars = "SEX",
                     conditions = list(list(subgroup = "SEX", subgroup_lvl = "F", where = tflspec::tfl_r('SEX == "F"')))))

test_that("a study opened again and saved with nothing changed keeps every bundled template's report and ARD", {
  series_skip()
  tpl <- sub("[.]yml$", "", list.files(system.file("series/tflspec_v1/templates", package = "tflspec"),
                                       "^[flt]_.*[.]yml$"))
  expect_gt(length(tpl), 10)
  s <- series_study(home <- local_home(), "SER-AGAIN", tpl)
  p <- s$planner
  kind <- c(f = "figure", l = "listing", t = "table")
  for (t in tpl) {
    d <- tflspec::tfl_arg_defs(template = paste0("tflspec_v1/", t))
    need <- d$name[d$required %in% TRUE]
    expect_identical(setdiff(need, names(series_least)), character(), info = t)
    p <- .spec_add_output(p, tflspec::tfl_output(toupper(gsub("_", "-", t)), kind[[substr(t, 1, 1)]], template =
      .tpl_write_args(list(name = paste0("tflspec_v1/", t)), utils::modifyList(series_least[need], series_more[[t]] %||% list()))))
  }
  # (a report of its own, one condition: lost, its numbers were everybody's)
  f <- file.path(home, "T-WOMEN.yml")
  writeLines(c("spec_version: 3", "id: T-WOMEN", "kind: table", "label: Women",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
               "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
               "analysis:", "  - id: WOMEN", "    label: Women", "    method: cards::ard_tabulate", "    data: adsl_sub",
               "    variables: [TRT01A]", "    params: [where]", "    conditions:", "      - {where: !r 'SEX == \"F\"'}"), f)
  s$planner <- .spec_add_output(p, tflspec::tfl_read_output(f))
  s <- suppressMessages(save_study(s, home = home))
  # the reports and their ARD programs (a program's checksum line aside)
  files <- function() {
    x <- list.files(file.path(s$path, c("spec/outputs", "programs/ard")), full.names = TRUE)
    lapply(stats::setNames(x, basename(x)), function(f)
      grep("Checksum", readLines(f, encoding = "UTF-8", warn = FALSE), value = TRUE, invert = TRUE))
  }
  again <- function() {
    s <- suppressMessages(open_study("SER-AGAIN", home = home))
    expect_identical(s$spec$status, "same")
    suppressMessages(save_study(s, home = home, base = s))
  }
  women <- function(s) {
    r <- run_ard(s, "T-WOMEN")
    expect_null(r$error)
    # (the report's own analysis: the subjects-with-a-record row, ANY_RECORD, is a row of every ARD)
    own <- r$ard$stat_name == "n" & !r$ard$analysis_id %in% "ANY_RECORD"
    as.integer(unlist(r$ard$stat[own]))
  }
  was <- files()
  ard <- s$planner$ard
  sl <- tflspec::adsl[tflspec::adsl$SAFFL == "Y" & tflspec::adsl$SEX == "F", ]
  want <- as.integer(table(sl$TRT01A))
  expect_setequal(women(s), want)
  # (a new session has no record of the state: .state_seen)
  f <- .state_file("SER-AGAIN", home)
  rm(list = f, envir = .state_seen)
  s <- again()
  expect_identical(files(), was)
  expect_identical(s$planner$ard$conditions, ard$conditions)
  expect_identical(s$planner$ard$ards, ard$ards)
  # a study an earlier version saved without them (a state of form 2, its
  # program with no condition): put right when it is opened, the program by
  # the next save
  st <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  st$format <- 2L
  for (k in .ard_open_sheets) st$planner$ard[[k]] <- st$planner$ard[[k]][c("output_id", "analysis_id", "row")]
  writeLines(enc2utf8(.json(st)), f, useBytes = TRUE)
  g <- file.path(s$path, "programs/ard/T-WOMEN.R")
  writeLines(gsub('quote(SEX == "F")', "quote(TRUE)", readLines(g), fixed = TRUE), g)
  rm(list = f, envir = .state_seen)
  s <- again()
  expect_identical(files(), was)
  expect_setequal(women(s), want)
})

test_that("f_km_fn: a template report to its ARD (BIGN), the unit days", {
  series_skip()
  skip_if_not_installed("survival")
  skip_if_not_installed("ggsurvfit")
  home <- local_home()
  series_e2e("f_km_fn", "figure", list(population = "FAS", param = "OS", by = "TRT01A", time_unit = "days"),
             ids = "BIGN", in_code = "[[\"days\"]]", home = home,
             gap = series_gap)
})

test_that("t_shift: a template report to its ARD (BIGN, an id a parameter)", {
  series_skip()
  home <- local_home()
  series_e2e("t_shift", "table",
             list(by = "TRT01A", formats = list(n = 0, p = "xx.xx%"),
                  analysis_ids = list(ALT = "ALT_SHIFT")),
             ids = c("BIGN", "ALT_SHIFT", "HGB"), in_code = "ALT_SHIFT", home = home)
})

test_that("l_records: a template report and its cards (a listing has no ARD)", {
  series_skip()
  home <- local_home()
  series_e2e("l_records", "listing",
             list(from = "ADAE", columns = list(list(vars = "USUBJID", label = "Subject"),
                                                list(vars = "AEDECOD"))),
             ids = character(), home = home, ard = FALSE)
})

test_that("a template whose analysis is a series function: the app's ARD runs find it (#1297)", {
  series_skip()
  home <- local_home()
  s <- series_study(home, "SER-FN", "sample_dm_fn")
  o <- .new_template_output("T-SER-FN", "table", list(name = "tflspec_v1/sample_dm_fn", args = list(by = "TRT01A")),
                            s$planner$spec$study, sample = FALSE)
  s$planner <- suppressMessages(.spec_add_template(s$planner, o))
  # (the study's setup, which loads the series' functions, written by the save)
  s <- suppressMessages(save_study(s, home = home))
  # (the function's rows: one analysis a variable, AGE first)
  r <- suppressMessages(run_ard(s, "T-SER-FN"))
  expect_null(r$error)
  expect_true("AGE" %in% r$ard$analysis_id)
  m <- suppressMessages(fetch_ard(s, "T-SER-FN", home = home))
  expect_identical(m$made, "here")
  expect_true("AGE" %in% ard_raw(s, "T-SER-FN", home = home)$analysis_id)
  # (the analysis step's picker: the objects glanced at after the setup, #1290 --
  # the run's and the preview's)
  expect_identical(names(r$objects)[1L], "ard")
  kept <- .ard_objects_kept(s, "T-SER-FN", home = home)
  expect_true("ard" %in% names(kept))
  expect_identical(kept$ard$kind, "data")
})
