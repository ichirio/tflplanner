# A study's series is chosen and copied when the study is made (canon 11-24:
# 新しい試験を作る時にコピーするシリーズを選べる; 11-16: no default series):
# create_study(series =), the copy of a study copied from taken as it is,
# and no copy on first use -- the add-report list shows the study's copies
# only.  Fictional names only.

sac_home <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  home
}

test_that("create_study() needs a series: none, or one tflspec does not have, stops before a folder is made", {
  skip_on_cran()
  home <- sac_home()
  expect_error(suppressMessages(create_study("SAC-001")), "`series` is the template series")
  expect_error(suppressMessages(create_study("SAC-001", series = NA)), "`series` is the template series")
  expect_error(suppressMessages(create_study("SAC-001", series = "no_such_series")), "No template series no_such_series")
  expect_false(dir.exists(file.path(studies_root(home), "SAC-001")))
})

test_that("create_study() copies the whole series into the study, its copied.yml too", {
  skip_on_cran()
  home <- sac_home()
  s <- suppressMessages(create_study("SAC-002", series = "tflspec_v1"))
  root <- file.path(s$path, "spec", "series", "tflspec_v1")
  expect_true(file.exists(file.path(root, "series.yml")))
  expect_true(file.exists(file.path(root, "copied.yml")))
  src <- tflspec::tfl_series_list()
  src <- src$path[src$name == "tflspec_v1"][1L]
  expect_setequal(list.files(file.path(root, "templates")), list.files(file.path(src, "templates")))
  # (the add-report list: the study's copies, each a series template)
  tp <- .tpl_list("table", s$path)
  expect_true(any(startsWith(tp$name, "tflspec_v1/")))
  expect_true(all(vapply(tp$name[grepl("/", tp$name)], .tpl_is_copied, NA, dir = s$path)))
})

test_that("a study copied from one with its own copy takes that copy as it is; another series stops", {
  skip_on_cran()
  home <- sac_home()
  a <- suppressMessages(create_study("SAC-003", series = "tflspec_v1"))
  # (the source's copy changed by the study: the new one has the change)
  f <- list.files(file.path(a$path, "spec", "series", "tflspec_v1", "templates"), "[.]yml$",
                  full.names = TRUE)[1L]
  writeLines(c(readLines(f, warn = FALSE), "# SAC-003's note"), f)
  src <- open_study("SAC-003")
  expect_error(suppressMessages(create_study("SAC-004", series = "other_series", planner = src$planner)),
               "has its own copy of the series tflspec_v1")
  b <- suppressMessages(create_study("SAC-004", series = "tflspec_v1", planner = src$planner))
  to <- file.path(b$path, "spec", "series", "tflspec_v1")
  expect_identical(readLines(file.path(to, "templates", basename(f))), readLines(f))
  expect_identical(readLines(file.path(to, "copied.yml")),
                   readLines(file.path(a$path, "spec", "series", "tflspec_v1", "copied.yml")))
})

test_that("no copy on first use: a template of a series the study has not copied is not listed", {
  skip_on_cran()
  root <- withr_tempdir()
  dir.create(file.path(root, "spec"), recursive = TRUE)
  expect_false(any(grepl("/", .tpl_list("table", root)$name)))
  expect_false(.tpl_is_copied(root, "tflspec_v1/t_summary"))
  expect_true(.tpl_is_copied(root, "demog"))
  expect_false(exists(".tpl_copy_into_study", envir = asNamespace("tflplanner"), inherits = FALSE))
  invisible(tfl_copy_templates(root, series = "tflspec_v1"))
  expect_true(.tpl_is_copied(root, "tflspec_v1/t_summary"))
  expect_true("tflspec_v1/t_summary" %in% .tpl_list("table", root)$name)
})

test_that("the series select lists tflspec's series, the first chosen", {
  nm <- .series_names()
  skip_if(!length(nm), "this tflspec has no series")
  h <- as.character(.series_select_input("ns_series"))
  expect_match(h, "ns_series", fixed = TRUE)
  expect_match(h, sprintf("<option value=\"%s\" selected>", nm[[1L]]), fixed = TRUE)
})

# ---- R/ comes with a series.yml that names its package ----

# a study whose copy of tflspec_v1 names its package (series.yml) but has
# no R/: the R files and their records taken away
sac_copy_without_r <- function(path) {
  to <- file.path(path, "spec", "series", "tflspec_v1")
  unlink(file.path(to, "R"), recursive = TRUE)
  cp <- yaml::read_yaml(file.path(to, "copied.yml"))
  cp <- cp[!startsWith(names(cp), "R/")]
  writeLines(yaml::as.yaml(cp), file.path(to, "copied.yml"))
  to
}
sac_r_files <- function() {
  sort(list.files(file.path(tflspec::tfl_series_dir("tflspec_v1"), "R"), "[.][Rr]$"))
}

test_that("a study copied from one whose copy names its package but has no R/ takes R/ from the source", {
  skip_on_cran()
  home <- sac_home()
  a <- suppressMessages(create_study("SAC-005", series = "tflspec_v1"))
  from <- sac_copy_without_r(a$path)
  expect_false(dir.exists(file.path(from, "R")))
  expect_false(is.null(yaml::read_yaml(file.path(from, "series.yml"))$package))
  src <- open_study("SAC-005")
  b <- suppressMessages(create_study("SAC-006", series = "tflspec_v1", planner = src$planner))
  to <- file.path(b$path, "spec", "series", "tflspec_v1")
  expect_identical(sort(list.files(file.path(to, "R"), "[.][Rr]$")), sac_r_files())
  expect_true(all(paste0("R/", sac_r_files()) %in% names(yaml::read_yaml(file.path(to, "copied.yml")))))
})

test_that("a copy that names its package but has no R/ takes R/ at the next copy of a template", {
  skip_on_cran()
  home <- sac_home()
  a <- suppressMessages(create_study("SAC-007", series = "tflspec_v1"))
  to <- sac_copy_without_r(a$path)
  r <- suppressMessages(tfl_copy_templates(a$path, "tflspec_v1/t_summary"))
  expect_identical(sort(list.files(file.path(to, "R"), "[.][Rr]$")), sac_r_files())
  expect_true(all(r$status[startsWith(basename(r$file), "sample_")] == "copied"))
})

test_that("a study copied from one with files of its own has them all: its setup runs, and a report", {
  skip_on_cran()
  local_home()
  a <- suppressMessages(.create_sample01(run = FALSE))
  put <- function(lines, ...) {
    f <- file.path(a$path, ...)
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    writeLines(lines, f)
  }
  add <- function(lines, ...) put(c(readLines(file.path(a$path, ...)), lines), ...)
  add("company_word <- \"changed in this study\"", "programs", "company_setup.R")
  add("source(\"programs/shared/own.R\")", "programs", "study_user.R")
  put(c("own_word <- 1", "source(\"programs/shared/more.R\")"), "programs", "shared", "own.R")
  put("more_word <- 2", "programs", "shared", "more.R")
  put("a note of the study's", "spec", "notes", "a.md")
  put("- text: agreed with the team", "spec", "_assumptions.yml")
  put("not the study's", "runs", "old", "x.txt")
  put("an old state", "spec", ".backup", "20261201-100000", "toc.yml")
  put("an old state", "spec", ".rejected", "T-1.yml")
  src <- open_study("SAMPLE-01")
  expect_identical(.study_copy_left(src$planner), character())
  b <- suppressMessages(create_study("COPY-01", series = "tflspec_v1", planner = src$planner))
  expect_false(any(dir.exists(file.path(b$path, "spec", c(".backup", ".rejected")))))
  own <- c("programs/ard/functions/ard_cv_geomean.R", "programs/study_user.R", "programs/shared/own.R",
           "programs/shared/more.R", "spec/notes/a.md", "spec/_assumptions.yml",
           "spec/adam_meta/define_xml.yml", "spec/series/tflspec_v1/templates/compact.yml")
  for (f in own) expect_identical(readLines(file.path(b$path, f)), readLines(file.path(a$path, f)), label = f)
  expect_false(file.exists(file.path(b$path, "runs", "old", "x.txt")))
  x <- readLines(file.path(b$path, "programs", "company_setup.R"))
  expect_false(any(grepl("SAMPLE-01", x, fixed = TRUE)))
  expect_true("company_word <- \"changed in this study\"" %in% x)
  # every report's definition as it was, no other SPEC file
  ls <- function(s) list.files(file.path(s$path, "spec"), recursive = TRUE)
  expect_setequal(ls(b), ls(a))
  # (the data are not a copy's: put there by hand)
  d <- list.files(file.path(a$path, "data", "adam"), full.names = TRUE)
  file.copy(d, file.path(b$path, "data", "adam"))
  words <- .run_rscript(c("source(\"programs/study_setup.R\")", "cat(company_word, own_word + more_word)"),
                        wd = b$path, timeout = 120)
  expect_identical(words$status, 0L)
  expect_match(words$stdout, "changed in this study 3", fixed = TRUE)
  r <- suppressMessages(run_batch(open_study("COPY-01"), only = "T-14-1-1"))
  expect_true(r$ok)
  expect_length(list.files(b$path, "T-14-1-1[.]rtf$", recursive = TRUE), 1L)
})

test_that("a study's copy names what it needs and did not get: imported ARDs, R files outside the folder", {
  skip_on_cran()
  local_home()
  a <- suppressMessages(.create_sample01(run = FALSE))
  shared <- tempfile("shared-", fileext = ".R")
  writeLines("shared_word <- 1", shared)
  on.exit(unlink(shared), add = TRUE)
  shared <- normalizePath(shared, "/")
  f <- file.path(a$path, "programs", "study_user.R")
  writeLines(c(readLines(f), sprintf("source(\"%s\")", shared), "source(\"../common/words.R\")"), f)
  src <- open_study("SAMPLE-01")
  src$planner <- use_imported_ard(src$planner, "T-14-1-1", "cro_t1.rds")
  said <- character()
  b <- withCallingHandlers(
    create_study("COPY-02", series = "tflspec_v1", planner = src$planner),
    message = function(m) {
      said <<- c(said, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
  expect_match(said, "T-14-1-1 (cro_t1.rds)", fixed = TRUE, all = FALSE)
  expect_match(said, paste0(shared, ", ../common/words.R"), fixed = TRUE, all = FALSE)
  expect_identical(.ard_import_of(open_study("COPY-02")$planner, "T-14-1-1"), "cro_t1.rds")
  # (read where they are: neither is in the copy)
  expect_false(any(basename(shared) == basename(list.files(b$path, recursive = TRUE))))
  expect_length(.study_copy_left(src$planner, function(x) "said: %s"), 2L)
})

test_that("the app says after a copy what was not copied, until it is closed", {
  skip_on_cran()
  local_home()
  a <- suppressMessages(.create_sample01(run = FALSE))
  s <- open_study("SAMPLE-01")
  s$planner <- use_imported_ard(s$planner, "T-14-1-1", "cro_t1.rds")
  suppressMessages(save_study(s))
  said <- list()
  local_mocked_bindings(showNotification = function(ui, ..., type = "default", duration = 5) {
    said[[length(said) + 1L]] <<- list(text = as.character(ui), type = type, stays = is.null(duration))
    invisible("id")
  }, .package = "shiny")
  suppressMessages(suppressWarnings(shiny::testServer(server_for("SAMPLE-01"), {
    session$setInputs(new_study = 1L)
    session$setInputs(ns_from = "study", ns_src = "SAMPLE-01", ns_id = "COPY-04", ns_root = studies_root(),
                      ns_title = "", ns_compound = "", ns_phase = "", ns_description = "")
    session$setInputs(ns_ok = 1L)
  })))
  expect_true("COPY-04" %in% list_studies()$study_id)
  hit <- Filter(function(x) any(grepl("T-14-1-1 (cro_t1.rds)", x$text, fixed = TRUE)), said)
  expect_length(hit, 1L)
  expect_identical(hit[[1L]]$type, "warning")
  expect_true(hit[[1L]]$stays)
})
