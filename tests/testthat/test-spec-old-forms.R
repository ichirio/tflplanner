# The old forms of the SPEC (tflspec's `tflspec_old_form`, spec_version 2):
# what tflplanner writes is the current form, and a study of an old form
# says what to write instead -- not a spec that quietly does not read.

skip_on_cran()

of_home <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "ws")))
  home
}

of_study <- function(id) {
  p <- add_output(new_planner(), "T-1")
  save_study(new_study(id, planner = add_output(p, "T-2")))
}

test_that("a new study is written in the current form, and tflspec reads it", {
  of_home()
  s <- of_study("OF1")
  y <- yaml::read_yaml(file.path(s$path, "study.yml"))
  expect_identical(as.integer(y$spec_version), .tflspec_spec_version())
  expect_gte(as.integer(y$spec_version), 2L)
  st <- expect_no_error(tflspec::tfl_read_study_spec(s$path))
  expect_null(st$patterns)
  out <- expect_no_error(tflspec::tfl_read_outputs(s$path))
  expect_setequal(names(out), c("T-1", "T-2"))
  expect_false(dir.exists(file.path(s$path, "spec", "patterns")))
  # (no report file has an old key: a report-level settings:, last_step:)
  for (f in list.files(file.path(s$path, "spec", "outputs"), "\\.yml$", full.names = TRUE)) {
    k <- names(yaml::read_yaml(f))
    expect_false(any(c("settings", "last_step", "population") %in% k), info = basename(f))
  }
  # and opened again as it was saved
  s2 <- open_study("OF1")
  expect_identical(s2$spec$status, "same")
  expect_false(is.null(s2$planner$spec))
})

test_that("a study.yml with no spec_version opens with the old-form stop, as files that do not read", {
  home <- of_home()
  s <- of_study("OF2")
  f <- file.path(s$path, "study.yml")
  x <- readLines(f, encoding = "UTF-8")
  writeLines(x[!startsWith(x, "spec_version:")], f)
  e <- tryCatch(tflspec::tfl_read_study_spec(s$path), error = function(e) e)
  expect_s3_class(e, "tflspec_old_form")
  # the files changed outside tflplanner: read, and the stop said
  s2 <- suppressMessages(open_study("OF2"))
  expect_identical(s2$spec$status, "invalid")
  expect_true(s2$spec$old_form)
  expect_true(any(grepl("spec_version", s2$spec$problems$message, fixed = TRUE)))
  expect_message(.spec_note(s2), "older form of the SPEC", fixed = TRUE)
  expect_error(reload_from_spec("OF2"), "spec_version", class = "tflplanner_spec_invalid")
  # the files as the state last recorded them (no change outside): the same
  # stop, not a spec that quietly does not read
  st <- .study_from_state(.read_state("OF2", home))
  .write_state(st, home)
  s3 <- suppressMessages(open_study("OF2"))
  expect_identical(s3$spec$status, "invalid")
  expect_true(s3$spec$old_form)
  expect_identical(s3$spec$problems$file, "study.yml")
  expect_match(s3$spec$problems$message, "spec_version", fixed = TRUE)
  expect_null(s3$planner$spec)
  # a save does not write over it: the stop reaches the user
  expect_error(save_study(s3), class = "tflspec_old_form")
  expect_false(any(startsWith(readLines(f), "spec_version:")))
})

test_that("every file of an old form is listed at once, not the first one only (tflplanner#939)", {
  home <- of_home()
  s <- of_study("OF3")
  # (both reports with the old analysis key `ard:`)
  for (id in c("T-1", "T-2")) {
    f <- file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
    write("ard: {}", file = f, append = TRUE)
  }
  s2 <- suppressMessages(open_study("OF3"))
  expect_identical(s2$spec$status, "invalid")
  expect_true(s2$spec$old_form)
  pr <- s2$spec$problems
  expect_setequal(pr$file, c("spec/outputs/T-1.yml", "spec/outputs/T-2.yml"))
  expect_true(all(grepl("ard:", pr$message, fixed = TRUE)))
  # and as the state last recorded them (the other way the open reads)
  st <- .study_from_state(.read_state("OF3", home))
  .write_state(st, home)
  s3 <- suppressMessages(open_study("OF3"))
  expect_true(s3$spec$old_form)
  expect_setequal(s3$spec$problems$file, c("spec/outputs/T-1.yml", "spec/outputs/T-2.yml"))
})

test_that("1-1-8-3: a study with the bundled series' old template names is not opened; the one line that fixes it is said", {
  of_home()
  s <- of_study("OF4")
  f <- file.path(s$path, "spec", "outputs", "T-1.yml")
  y <- yaml::read_yaml(f)
  # (an old name from tflspec's map, R/spec_rename.R: a rename leaves it old)
  y$template <- list(name = paste0("tflspec_v1/", names(get(".tpl_renamed", asNamespace("tflspec")))[[1L]]))
  yaml::write_yaml(y, f)
  e <- tryCatch(suppressMessages(open_study("OF4")), error = function(e) e)
  expect_s3_class(e, "tflplanner_old_template_names")
  expect_match(conditionMessage(e), "old names of the bundled templates (T-1.yml)", fixed = TRUE)
  expect_match(conditionMessage(e), sprintf("tflspec::tfl_spec_rename_templates(\"%s\")",
                                            normalizePath(s$path, "/")), fixed = TRUE)
})

test_that("tflspec#1340: an old study's report on a registered template opens while tflspec reads it, and is the study's read error once tflspec stops on it", {
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  id <- s$study_id %||% "SAMPLE-01"
  f <- file.path(s$path, "spec", "outputs", "T-14-1-1.yml")
  y <- yaml::read_yaml(f)
  # (a template outside the series, as the Add-report list once offered)
  y$template <- list(name = "demog", by = "TRT01A", continuous = "AGE")
  y$content <- NULL
  yaml::write_yaml(y, f)
  # a tflspec that still reads it: the study opens, the report's card is
  # drawn with no argument of its own (no templates outside the series in
  # the lists), its argument kept as written and said
  s1 <- suppressMessages(open_study(id, home = home))
  expect_false(identical(s1$spec$status, "invalid"))
  expect_identical(.tpl_of(s1$planner, "T-14-1-1")$name, "demog")
  expect_false("demog" %in% .tpl_list("table", s1$path)$name)
  expect_identical(.tpl_params("demog"), list())
  shiny::testServer(server_for(id), {
    session$setInputs(target = "T-14-1-1", nav = "make", step = "content", content_nav = "content")
    head <- paste(as.character(output$tpl_card_head$html), collapse = "")
    expect_match(head, "Not arguments of this template, kept as written", fixed = TRUE)
    expect_match(head, "<option value=\"demog\" selected disabled>demog</option>", fixed = TRUE)
  })
  # a tflspec that stops on it (its old form, tflspec#1340 A3): the study
  # opens with the file's read error -- tflspec's message, as any other
  # report file of a form it does not read
  msg <- paste("tfl_read_output(): T-14-1-1.yml: the registered template `demog` is no longer read:",
               "write `template: tflspec_v1/t_dm_baseline` (a series template).")
  check <- get(".tpl_old_name_check", asNamespace("tflspec"))
  testthat::local_mocked_bindings(
    .tpl_old_name_check = function(name, where, study_dir = NULL) {
      nm <- as.character(unlist(name))
      if (length(nm) && !any(grepl("/", nm, fixed = TRUE))) {
        stop(structure(class = c("tflspec_old_form", "tflspec_spec_form", "error", "condition"),
                       list(message = msg, call = NULL, form = "registered_template", where = where)))
      }
      check(name, where, study_dir)
    }, .package = "tflspec")
  s2 <- suppressMessages(open_study(id, home = home))
  expect_identical(s2$spec$status, "invalid")
  expect_true(s2$spec$old_form)
  expect_identical(s2$spec$problems$file, "spec/outputs/T-14-1-1.yml")
  expect_identical(s2$spec$problems$message, msg)
  # (the app starts on it, as on any study whose files do not read)
  shiny::testServer(server_for(id), {
    expect_no_error(session$setInputs(target = "T-14-1-1", nav = "make"))
  })
})

test_that("an old form found when a read may fail quietly is raised again", {
  e <- structure(class = c("tflspec_old_form", "tflspec_spec_form", "error", "condition"),
                 list(message = "old", call = NULL, form = "x", where = "study.yml"))
  expect_error(.old_form_reraise(e), class = "tflspec_old_form")
  expect_null(.old_form_reraise(simpleError("other")))
  pr <- .old_form_problems(structure(class = c("tflspec_old_form", "tflspec_spec_form",
                                               "error", "condition"),
                                     list(message = "m", call = NULL, form = "patterns_dir",
                                          where = "tfl_read_study_spec(): spec/patterns/")),
                           tempdir())
  expect_identical(pr$file, "spec/patterns/")
  expect_identical(pr$message, "m")
})

test_that("the sample study is of the current form: tflspec reads it, its notes too", {
  d <- system.file("sample", "SAMPLE-01", package = "tflplanner")
  y <- yaml::read_yaml(file.path(d, "study.yml"))
  expect_identical(as.integer(y$spec_version), .tflspec_spec_version())
  expect_no_error(tflspec::tfl_read_study_spec(d))
  out <- expect_no_error(tflspec::tfl_read_outputs(d))
  notes <- vapply(out, function(o) !is.null(o$note), NA)
  expect_gte(sum(notes), 13L)
})
