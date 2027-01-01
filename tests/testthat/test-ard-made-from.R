# An ARD is current only when the program and the setup the SPEC gives now are
# the ones it was made with (R/ard_made_from.R): a change of the study's copy
# of ard_methods.yml changed neither the definition's fingerprint nor what a
# preview compared, and the old numbers were shown as current.

mf_id <- "14.3.5"
# (the user's sample, whose tables ask for the series' own statistics)
mf_sample <- function() {
  s <- tflplanner::create_sample_study(run = FALSE)
  for (id in setdiff(s$planner$outputs$output_id, c(mf_id, "14.3.3.1", "14.1.1"))) {
    s$planner <- remove_output(s$planner, id)
  }
  s
}

# A study of the sample with one report run officially, its working ARD and
# its preview made
mf_study <- function() {
  s <- suppressMessages(save_study(mf_sample()))
  r <- suppressMessages(run_batch(s, only = mf_id))
  stopifnot(all(r$status %in% "OK"))
  s <- suppressMessages(open_study(s$path))
  stopifnot(suppressMessages(update_study_ard(s, mf_id))$ok)
  suppressMessages(fetch_ard(s, mf_id))
  s
}
mf_open <- function(s) suppressMessages(open_study(s$path))
mf_part <- function(s, f) file.path(s$path, "spec", "series", "tflspec_v1", f)
mf_sub <- function(f, from, to) {
  x <- readLines(f, encoding = "UTF-8", warn = FALSE)
  stopifnot(any(grepl(from, x, fixed = TRUE)))
  writeLines(sub(from, to, x, fixed = TRUE), f, useBytes = TRUE)
}
# a default of the method, seen in the ARD: the mean's label
mf_method <- function(s, label) {
  f <- mf_part(s, "ard_methods.yml")
  m <- tflspec::tfl_read_ard_methods(f)
  m$defaults[m$method == "continuous"] <- sprintf("stat_label = everything() ~ list(mean = \"%s\")", label)
  tflspec::tfl_write_ard_methods(m, f)
}
mf_statistic <- function(s) {
  f <- mf_part(s, "ard_statistics.yml")
  m <- tflspec::tfl_read_ard_statistics(f)
  m$fun[m$statistic == "se"] <- "function(x) 1000"
  tflspec::tfl_write_ard_statistics(m, f)
}
mf_marks <- function(s, id = mf_id) {
  c(run = .ard_status(s, "run", only = id)$state, report = .report_run_state(s, id)$state,
    working = .ard_status(s, only = id)$state, preview = ard_preview_state(s, id))
}
mf_ok <- c(run = "built", report = "ok", working = "built", preview = "current")
mf_old <- c(run = "outdated", report = "outdated", working = "outdated", preview = "outdated")
mf_label <- function(d) unique(unlist(d$stat_label[d$stat_name == "mean"]))
mf_se <- function(d) unique(unlist(d$stat[d$stat_name == "se"]))

test_that("methods, statistics, setup code, a series function changed: every mark says so, before and after a save", {
  skip_on_cran()
  local_home()
  s <- mf_study()
  expect_identical(mf_marks(s), mf_ok)
  st <- .ard_status(s, only = mf_id)
  expect_identical(.ard_rows_where(s, mf_id, st), "work")
  sources <- list(
    methods = list(mf_part(s, "ard_methods.yml"), function() mf_method(s, "Acme mean")),
    statistics = list(mf_part(s, "ard_statistics.yml"), function() mf_statistic(s)),
    setup = list(file.path(s$path, .company_setup_path()),
                 function() cat("days_per_week <- 8\n", file = file.path(s$path, .company_setup_path()), append = TRUE)),
    functions = list(mf_part(s, "R/sample_shift_ard.R"),
                     function() cat("acme <- 1\n", file = mf_part(s, "R/sample_shift_ard.R"), append = TRUE)))
  for (k in names(sources)) {
    f <- sources[[k]][[1L]]
    was <- readBin(f, "raw", file.size(f))
    sources[[k]][[2L]]()
    s <- mf_open(s)
    expect_identical(mf_marks(s), mf_old, info = paste(k, "before a save"))
    expect_true(is.na(.ard_rows_where(s, mf_id, .ard_status(s, only = mf_id))), info = k)
    s <- mf_open(suppressMessages(save_study(s)))
    expect_identical(mf_marks(s), mf_old, info = paste(k, "after a save"))
    # (the old code again: the ARDs are those of now)
    writeBin(was, f)
    s <- mf_open(s)
    # (a report's own rule asks the study_setup.R on disk, the changed one
    # till the save: "outdated" there is on the safe side)
    ard <- c("run", "working")
    expect_identical(mf_marks(s)[ard], mf_ok[ard], info = paste(k, "back, before a save"))
    s <- mf_open(suppressMessages(save_study(s)))
    expect_identical(mf_marks(s), mf_ok, info = paste(k, "back, after a save"))
  }
  # what a methods or statistics file does not say otherwise is no change:
  # another layout, a comment, another time
  for (f in c("ard_methods.yml", "ard_statistics.yml")) {
    x <- readLines(mf_part(s, f), encoding = "UTF-8", warn = FALSE)
    writeLines(c("# a comment", x, ""), mf_part(s, f), useBytes = TRUE)
  }
  s <- mf_open(s)
  expect_identical(.ard_status(s, "run", only = mf_id)$state, "built")
  expect_identical(.ard_status(s, only = mf_id)$state, "built")
  # a title's text changed: the ARD is what it was
  mf_sub(file.path(s$path, "spec", "toc.yml"), "Vital Signs by Visit: Values and Change", "Another title")
  s <- mf_open(s)
  expect_identical(.ard_status(s, "run", only = mf_id)$state, "built")
  expect_identical(.ard_status(s, only = mf_id)$state, "built")
  expect_identical(ard_preview_state(s, mf_id), "current")
})

test_that("a preview never takes the old rows, and after an official run it is what the run made", {
  skip_on_cran()
  local_home()
  s <- mf_study()
  rows <- function(s) ard_raw(s, mf_id, rows = TRUE)
  mf_method(s, "Acme mean")
  s <- mf_open(s)
  m <- suppressMessages(fetch_ard(s, mf_id))
  expect_identical(m$made, "here")
  expect_identical(mf_label(rows(s)), "Acme mean")
  # nothing was remade by itself: the working ARD and the run's are the old
  # ones, and say so
  expect_identical(mf_marks(s)[c("run", "report", "working")], mf_old[c("run", "report", "working")])
  mf_statistic(s)
  s <- mf_open(suppressMessages(save_study(mf_open(s))))
  expect_identical(suppressMessages(fetch_ard(s, mf_id))$made, "here")
  expect_identical(mf_se(rows(s)), 1000)
  r <- suppressMessages(run_batch(s, only = mf_id))
  expect_true(all(r$status %in% "OK"))
  s <- mf_open(s)
  # the working ARD of the old program beside the new run: marked, not read
  expect_identical(mf_marks(s), c(run = "built", report = "ok", working = "outdated", preview = "current"))
  root <- .ard_run_current(s, mf_id)
  expect_identical(.ard_rows_where(s, mf_id, .ard_status(s, only = mf_id)), root)
  official <- readRDS(.run_ard_file(root))
  official <- official[official$output_id == mf_id, ]
  expect_identical(suppressMessages(fetch_ard(s, mf_id))$made, "study")
  expect_identical(rows(s)$stat, official$stat)
  expect_identical(mf_label(study_ard_rows(s, mf_id)), "Acme mean")
  expect_identical(mf_label(official), "Acme mean")
  # a run that kept no copy of its programs: by the md5 it recorded
  unlink(file.path(root, "programs"), recursive = TRUE)
  expect_identical(.ard_status(s, "run", only = mf_id)$state, "built")
  mf_method(s, "Another mean")
  s <- mf_open(s)
  expect_identical(.ard_status(s, "run", only = mf_id)$state, "outdated")
  s <- mf_open(suppressMessages(save_study(s)))
  expect_identical(.ard_status(s, "run", only = mf_id)$state, "outdated")
})

test_that("a save in the session the methods changed in writes the new program", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(save_study(mf_sample()))
  f <- file.path(s$path, "programs", "ard", paste0(mf_id, ".R"))
  expect_false(any(grepl("Acme mean", readLines(f))))
  mf_method(s, "Acme mean")
  suppressMessages(save_study(mf_open(s)))
  expect_true(any(grepl("Acme mean", readLines(f))))
})

test_that("the generated setup edited by hand: an ARD is held to it while a run keeps it", {
  skip_on_cran()
  local_home()
  s <- mf_study()
  f <- file.path(s$path, .study_setup_path())
  hand <- function(at, line) {
    x <- readLines(f, encoding = "UTF-8", warn = FALSE)
    writeLines(append(x, line, which(startsWith(x, at))[1L]), f, useBytes = TRUE)
  }
  # its page section: no ARD reads it
  hand("# ==== page:", "options(acme = 1)")
  expect_identical(mf_marks(s)[c("run", "working")], mf_ok[c("run", "working")])
  # its ARD section: a run and a preview source the file as it is there
  hand("# ==== ARD:", "options(digits = 5)")
  expect_identical(mf_marks(s), mf_old)
  s <- mf_open(s)
  expect_identical(mf_marks(s), mf_old)
  # ... made with it: current
  suppressMessages(fetch_ard(s, mf_id))
  expect_true(suppressMessages(update_study_ard(s, mf_id))$ok)
  expect_identical(mf_marks(s), c(mf_old[c("run", "report")], mf_ok[c("working", "preview")]))
  r <- suppressMessages(run_batch(s, only = mf_id))
  expect_true(all(r$status %in% "OK"))
  expect_true(any(grepl("digits = 5", readLines(f), fixed = TRUE)))
  s <- mf_open(s)
  expect_identical(mf_marks(s), mf_ok)
  # the SPEC's setup is another one too: no run says which holds, none is current
  g <- mf_part(s, "ard_statistics.yml")
  was <- readBin(g, "raw", file.size(g))
  mf_statistic(s)
  s <- mf_open(s)
  expect_identical(.ard_made_now(s, mf_id)$setup(), "unknown")
  expect_identical(mf_marks(s), mf_old)
  writeBin(was, g)
  # the next save writes the file anew
  s <- mf_open(s)
  s <- mf_open(suppressMessages(save_study(s)))
  expect_false(any(grepl("digits = 5", readLines(f), fixed = TRUE)))
  expect_identical(mf_marks(s), mf_old)
  # the file of the last save behind an unsaved change is no hand edit: a
  # preview made of the change is current
  mf_statistic(s)
  s <- mf_open(s)
  expect_identical(mf_marks(s)[c("run", "working")], mf_old[c("run", "working")])
  expect_false(identical(.ard_made_now(s, mf_id)$setup(), "unknown"))
})

test_that("a mere save, a new comment, a new date of a file: no ARD is marked", {
  skip_on_cran()
  local_home()
  s <- mf_study()
  ard <- c("run", "working", "preview")
  prog <- file.path(s$path, "programs", "ard", paste0(mf_id, ".R"))
  setup <- file.path(s$path, .study_setup_files())
  expect_true(all(file.exists(c(prog, setup))))
  s <- mf_open(suppressMessages(save_study(s)))
  expect_identical(mf_marks(s), mf_ok)
  for (f in c(prog, setup)) {
    Sys.setFileTime(f, Sys.time() + 3600)
    expect_identical(mf_marks(s)[ard], mf_ok[ard], info = paste(basename(f), "another date"))
    x <- readLines(f, encoding = "UTF-8", warn = FALSE)
    at <- c(which(startsWith(x, "# ==== ARD:")), 1L)[1L]
    writeLines(append(x, "# a comment typed by hand", at), f, useBytes = TRUE)
    expect_identical(mf_marks(s)[ard], mf_ok[ard], info = paste(basename(f), "a comment"))
  }
  s <- mf_open(s)
  expect_identical(mf_marks(s)[ard], mf_ok[ard])
  # (the save writes the generated ones anew)
  s <- mf_open(suppressMessages(save_study(s)))
  expect_identical(mf_marks(s)[ard], mf_ok[ard])
  # ... and a line of code there is a change
  cat("acme <- 1\n", file = setup[length(setup)], append = TRUE)
  expect_identical(mf_marks(s), mf_old)
})

test_that("an ARD program edited by hand: an ARD is held to it while a run keeps it", {
  skip_on_cran()
  local_home()
  s <- mf_study()
  f <- file.path(s$path, "programs", "ard", paste0(mf_id, ".R"))
  x <- readLines(f, encoding = "UTF-8", warn = FALSE)
  writeLines(append(x, "ard$stat_label[ard$stat_name == \"mean\"] <- \"By hand\"", which(startsWith(x, "save_ard("))[1L] - 1L),
             f, useBytes = TRUE)
  expect_identical(mf_marks(s), mf_old)
  s <- mf_open(s)
  expect_identical(mf_marks(s), mf_old)
  # a preview runs the SPEC's own: not what a run gives, and it says so
  expect_identical(suppressMessages(fetch_ard(s, mf_id))$made, "here")
  expect_false("By hand" %in% mf_label(ard_raw(s, mf_id, rows = TRUE)))
  expect_identical(ard_preview_state(s, mf_id), "outdated")
  # an official run keeps the edited program: its ARD is current, and the
  # preview takes it
  r <- suppressMessages(run_batch(s, only = mf_id))
  expect_true(all(r$status %in% "OK"))
  s <- mf_open(s)
  expect_identical(mf_marks(s), c(run = "built", report = "ok", working = "outdated", preview = "outdated"))
  expect_identical(suppressMessages(fetch_ard(s, mf_id))$made, "study")
  expect_identical(mf_label(ard_raw(s, mf_id, rows = TRUE)), "By hand")
  expect_true(suppressMessages(update_study_ard(s, mf_id))$ok)
  expect_identical(mf_marks(s), mf_ok)
  # the SPEC changed too: a run writes the program anew
  o <- .spec_output(s$planner, mf_id)
  o$template$args$param <- o$template$args$param[1:2]
  expect_length(o$template$args$param, 2L)
  s$planner <- .spec_set_output(s$planner, mf_id, o)
  expect_identical(mf_marks(s), mf_old)
  s <- mf_open(suppressMessages(save_study(s)))
  expect_identical(mf_marks(s), mf_old)
  expect_false(any(grepl("By hand", readLines(f), fixed = TRUE)))
})

test_that("an ARD program edited by hand is never taken for the one the SPEC gives", {
  skip_on_cran()
  local_home()
  s <- mf_study()
  f <- file.path(s$path, "programs", "ard", paste0(mf_id, ".R"))
  now <- .code_file_md5(f)
  given <- function(s) {
    .ard_made_cache$env <- NULL
    .ard_made_now(s, mf_id)$program(mf_id, own = TRUE)
  }
  expect_identical(given(s), now)
  hand <- function(own_checksum = FALSE) {
    x <- append(readLines(f, encoding = "UTF-8", warn = FALSE), "acme <- 1", 30L)
    # (its banner made to fit the edit)
    if (own_checksum) x <- sub("^(#  Checksum   : ).*", paste0("\\1", .body_hash(x)), x)
    writeLines(x, f, useBytes = TRUE)
    stopifnot(!identical(.code_file_md5(f), now))
  }
  # a save writes it anew before it is read: in the session that wrote it, in
  # another one, and with a checksum that fits
  for (k in 1:3) {
    hand(own_checksum = k == 3L)
    if (k > 1L) for (e in list(.ard_prog_cache, .put_cache)) rm(list = ls(e), envir = e)
    s <- mf_open(suppressMessages(save_study(s)))
    expect_identical(.code_file_md5(f), now, info = k)
    expect_identical(given(s), now, info = k)
  }
  # a definition that does not hold: no program is written, none is read
  hand()
  bad <- s
  a <- ard_rows(bad$planner, "analyses", "")
  a$method[1L] <- "cards::ard_nope"
  bad$planner <- set_ard_rows(bad$planner, "analyses", "", a)
  kept <- .code_hash_entries()[[.ard_code_rec(mf_id)]]
  files <- .save_ard(bad$planner, s$path)
  expect_false(is.null(attr(files, "problem")))
  expect_identical(.code_hash_entries()[[.ard_code_rec(mf_id)]], kept)
  expect_identical(given(s), now)
})

test_that("a program is compared as R reads it", {
  a <- c("# a comment", "x <- f(1,  2)", "", "save_ard(ard, report_id, definition = \"aa\")")
  b <- c("x <- f(", "  1, 2 # one", ")", "save_ard(ard, report_id, definition = \"bb\")")
  expect_identical(.code_md5(a), .code_md5(b))
  expect_false(identical(.code_md5(a), .code_md5(sub("2)", "3)", a, fixed = TRUE))))
  expect_true(is.na(.code_md5("x <- (")))
})

test_that("a report's code made from its own rows is the one a save writes, for every report", {
  skip_on_cran()
  local_home()
  s <- mf_open(suppressMessages(save_study(tflplanner::create_sample_study(run = FALSE))))
  ids <- .ard_report_ids(s$planner)
  expect_gt(length(ids), 30L)
  made <- vapply(ids, function(id) .ard_code_made(s$planner, s$path, id), "")
  on_file <- vapply(ids, function(id) .code_file_md5(file.path(s$path, "programs", "ard", .ard_prog_name(id))), "")
  expect_false(anyNA(made))
  expect_identical(made, on_file)
  # the save kept them: none is made again, in this session or the next
  testthat::local_mocked_bindings(.ard_code_made = function(...) stop("made again"))
  now <- .ard_made_now(s, ids)
  expect_identical(vapply(ids, now$program, ""), on_file)
})

test_that("the kept answer goes when anything it is made from changes, and only then", {
  skip_on_cran()
  local_home()
  s <- mf_open(suppressMessages(save_study(mf_sample())))
  n <- 0L
  m <- 0L
  real <- .ard_code_now
  real_setup <- .ard_setup_now
  testthat::local_mocked_bindings(.ard_code_now = function(...) {
    n <<- n + 1L
    real(...)
  }, .ard_setup_now = function(...) {
    m <<- m + 1L
    real_setup(...)
  })
  # (how often the program and the setup were worked out)
  asked <- function(s) {
    n <<- m <<- 0L
    now <- .ard_made_now(s, mf_id)
    now$program(mf_id)
    now$setup()
    c(n, m)
  }
  asked(s)
  expect_identical(asked(s), c(0L, 0L))
  p <- s$planner
  mine <- p$ard$analyses$output_id == mf_id
  # the report's definition; another report's is not its own
  # (a template report: its analyses change with its template arguments)
  o <- p$spec$outputs[[mf_id]]
  o$template$args$subject_where <- "AGE > 1"
  s$planner <- .spec_set_report(p, mf_id, o)
  expect_identical(asked(s), c(1L, 0L))
  s$planner <- p
  a <- ard_rows(p, "analyses", "")
  # (a report of its own analyses: a template report's are not edited here)
  tpl <- vapply(a$output_id, function(id) !is.null(.tpl_of(p, id)), NA)
  a$where[which(!mine & !tpl)[1L]] <- "AGE > 1"
  s$planner <- set_ard_rows(s$planner, "analyses", "", a)
  expect_identical(asked(s), c(0L, 0L))
  s$planner <- p
  # the code lists of what it reads
  by <- stats::na.omit(p$ard$analyses$by[mine])[1L]
  by <- regmatches(by, regexpr("[A-Z][A-Z0-9]+", by))
  testthat::with_mocked_bindings(expect_identical(asked(s), c(1L, 0L)), .study_codelists = function(...) {
    data.frame(output_id = mf_id, variable = by, value = c("Placebo", "Drug A"), label = c("P", "A"), order = 1:2)
  })
  # the study's setup code, its fields
  s$planner <- set_study_setup_text(s$planner, "acme <- 1")
  expect_identical(asked(s), c(1L, 1L))
  s$planner <- p
  s$meta$study_id <- "ANOTHER"
  expect_identical(asked(s), c(1L, 1L))
  s <- mf_open(s)
  asked(s)
  # its series' files (methods, statistics, a template, a function) and its
  # setup files
  for (f in c(mf_part(s, c("ard_methods.yml", "ard_statistics.yml", "templates/t_summary.yml", "R/sample_shift_ard.R")),
              file.path(s$path, .study_setup_files()))) {
    cat("# another line\n", file = f, append = TRUE)
    expect_identical(asked(s), c(1L, 1L), info = f)
    expect_identical(asked(s), c(0L, 0L), info = f)
  }
  # a package installed, updated or removed
  real_at <- .came_at
  testthat::with_mocked_bindings(expect_identical(asked(s), c(1L, 1L)), .came_at = function(x) real_at(x) + 1)
})

test_that("the finished sample study is current as it is made, every report of it", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study())
  for (x in list(s, mf_open(s))) {
    run <- .ard_status(x, "run")
    expect_identical(run$output_id[!run$state %in% "built"], character())
    ids <- x$planner$outputs$output_id
    expect_identical(ids[!.report_run_state(x, ids)$state %in% "ok"], character())
  }
})

# A new study with a table of ADSL (T1) and the data of two datasets
mf_new_study <- function() {
  s <- suppressMessages(create_study("MF-01", series = "tflspec_v1"))
  for (x in c("adsl", "adae")) {
    saveRDS(as.data.frame(getExportedValue("tflspec", x)), file.path(s$path, "data", "adam", paste0(x, ".rds")))
  }
  s$planner <- .spec_add_template(s$planner, tflspec::tfl_output("T1", "table", template = list(
    name = "tflspec_v1/t_summary", population = "SAF", by = list("TRT01A"), continuous = list("AGE"),
    categorical = list("SEX"))), label = "Subjects")
  s
}
mf_save <- function(s) suppressWarnings(suppressMessages(save_study(s)))

test_that("a trial's ARD is current after the first save and after another report's dataset is saved, outdated by its own", {
  skip_on_cran()
  local_home()
  s <- mf_new_study()
  suppressMessages(fetch_ard(s, "T1"))
  expect_identical(ard_preview_state(s, "T1"), "current")
  s <- mf_save(s)
  expect_identical(ard_preview_state(s, "T1"), "current")
  # another report, of a dataset the setup did not read: before the save and after it
  s$planner <- .spec_add_template(s$planner, tflspec::tfl_output("T2", "table", template = list(
    name = "tflspec_v1/t_event", by = list("TRT01A"), from = "ADAE",
    events = list(list(id = "ANYAE", label = "Any TEAE")))), label = "Adverse events")
  suppressMessages(fetch_ard(s, "T2"))
  expect_identical(vapply(c("T1", "T2"), ard_preview_state, "", study = s), c(T1 = "current", T2 = "current"))
  setup <- file.path(s$path, .study_setup_path())
  expect_false(any(grepl("adae", readLines(setup, encoding = "UTF-8"))))
  s <- mf_save(s)
  expect_true(any(grepl("adae", readLines(setup, encoding = "UTF-8"))))
  expect_identical(vapply(c("T1", "T2"), ard_preview_state, "", study = s), c(T1 = "current", T2 = "current"))
  expect_identical(vapply(c("T1", "T2"), ard_preview_state, "", study = open_study("MF-01")),
                   c(T1 = "current", T2 = "current"))
  # its analysis changed: outdated, the other report's is not
  changed <- s
  o <- changed$planner$spec$outputs$T1
  o$template$args$continuous <- list("AGE", "BMIBL")
  changed$planner <- .spec_set_output(changed$planner, "T1", o)
  expect_identical(vapply(c("T1", "T2"), ard_preview_state, "", study = changed), c(T1 = "outdated", T2 = "current"))
  # the study's rounding: every report's
  changed <- s
  changed$planner <- .spec_set_study_value(changed$planner, c("settings", "rounding"), "sas")
  expect_identical(vapply(c("T1", "T2"), ard_preview_state, "", study = changed), c(T1 = "outdated", T2 = "outdated"))
  # a line more in the study's own setup code: it may change any ARD
  user <- file.path(s$path, "programs", "study_user.R")
  suppressMessages(fetch_ard(s, "T1"))
  cat("\nx <- 1\n", file = user, append = TRUE)
  expect_identical(ard_preview_state(s, "T1"), "outdated")
})

test_that("the setup's code as a report uses it: its datasets, those they are made from, their code lists", {
  f <- withr::local_tempfile(fileext = ".R")
  setup <- function(adsl = "read('adsl')", adae = "merge(read('adae'), study$adam$adsl)", more = NULL, rows = NULL, codes = NULL) {
    writeLines(c("# ==== common:", "study_id <- 'A'", more,
                 "study$adam_meta <- list(variables = tibble::tribble(~dataset, ~variable, ~codelist,",
                 paste(c('"ADSL", "SEX", "CL.SEX"', rows), collapse = ", "), "),",
                 "codelists = tibble::tribble(~codelist, ~value,", paste(c('"CL.SEX", "F"', codes), collapse = ", "), "))",
                 sprintf('delayedAssign("adsl", %s, assign.env = study$adam)', adsl),
                 sprintf('delayedAssign("adae", %s, assign.env = study$adam)', adae), "# ==== page:", "page <- 1"), f)
    told <- .setup_told(c(setup = f))
    list(adsl = .setup_code_for(told, "ADSL"), adae = .setup_code_for(told, "ADAE"))
  }
  was <- setup()
  expect_false(any(grepl("adae", was$adsl, fixed = TRUE)))
  same <- function(x) c(adsl = identical(x$adsl, was$adsl), adae = identical(x$adae, was$adae))
  expect_identical(same(setup(adae = "read('adae')")), c(adsl = TRUE, adae = FALSE))
  # ADAE is made with ADSL
  expect_identical(same(setup(adsl = "read('adsl2')")), c(adsl = FALSE, adae = FALSE))
  expect_identical(same(setup(more = "x <- 1")), c(adsl = FALSE, adae = FALSE))
  # a variable and its codes of ADAE; a code of ADSL's
  expect_identical(same(setup(rows = '"ADAE", "AESEV", "CL.SEV"', codes = '"CL.SEV", "MILD"')), c(adsl = TRUE, adae = FALSE))
  expect_identical(same(setup(codes = '"CL.SEX", "M"')), c(adsl = FALSE, adae = FALSE))
  # the study's own code names it: every report may read it
  named <- setup(more = "both <- study$adam$adae")
  expect_true(any(grepl("read(\"adae\")", named$adsl, fixed = TRUE)))
  # a dataset a function of the series takes by name
  expect_true(any(grepl("read(\"adae\")", .setup_code_for(.setup_told(c(setup = f)), "ADSL", "adae"), fixed = TRUE)))
})
