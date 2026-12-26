# The view of a study read from its files, put together from each report's rows
# (R/spec_view.R): the same as made of all of them at once, a report's rows
# made again only when something they are made from differs, and a copy of the
# AI's drafts that reads and checks the reports copied, no other (6-5-1).
skip_on_cran()

fresh_view <- function(env = parent.frame()) {
  old <- .view_kept$rows
  .view_kept$rows <- new.env(parent = emptyenv())
  back <- function() .view_kept$rows <- old
  do.call(on.exit, list(substitute(back()), add = TRUE), envir = env)
}

# the fixture study's folder, in a home of its own
view_study <- function(env = parent.frame(), make = create_sample_study) {
  local_home(env)
  suppressMessages(make(run = FALSE))$path
}

# the ids of the reports whose rows `expr` makes ("" the study's own)
made_by <- function(expr) {
  ids <- character()
  real <- .planner_from_spec
  local_mocked_bindings(.planner_from_spec = function(study, outputs) {
    ids <<- c(ids, if (length(outputs)) names(outputs) else "")
    real(study, outputs)
  })
  force(expr)
  ids
}

test_that("the reports' rows put together are the view made of all of them at once", {
  skip_if_quick()
  for (make in list(create_sample_study, tflplanner::create_sample_study)) {
    fresh_view()
    st <- view_study(make = make)
    sp <- .spec_load(st)
    whole <- .planner_from_spec(sp$study, sp$outputs)
    expect_identical(.planner_of_reports(sp$study, sp$outputs, st), whole)
    # (from the rows kept)
    expect_identical(made_by(again <- .planner_of_reports(sp$study, sp$outputs, st)), character())
    expect_identical(again, whole)
  }
})

test_that("tables of their own code keep their place: with a note, without, several", {
  fresh_view()
  st <- view_study()
  sp <- .spec_load(st)
  tabs <- names(sp$outputs)[vapply(sp$outputs, function(o) identical(o$kind, "table"), NA)]
  code <- function(o, note) {
    o$template <- NULL
    o$content <- tflspec::tfl_r("content <- normalize_ard(ard)")
    o$note <- note
    o
  }
  same <- function(outs) expect_identical(.planner_of_reports(sp$study, outs, st),
                                          .planner_from_spec(sp$study, outs))
  one <- sp$outputs
  one[[tabs[1L]]] <- code(one[[tabs[1L]]], "seen by the statistician")
  same(one)
  # (each table's row is there, the code's after the others')
  ids <- .planner_of_reports(sp$study, one, st)$sheets$tables$output_id
  expect_identical(ids[length(ids)], tabs[1L])
  one[[tabs[3L]]] <- code(one[[tabs[3L]]], "a second note")
  one[[tabs[2L]]] <- code(one[[tabs[2L]]], NULL)
  same(one)
})

test_that("a report's rows are made again when its file, its list row or the study's files differ", {
  fresh_view()
  st <- view_study()
  view <- function() .planner_from_yaml(st)
  n <- length(.spec_load(st)$outputs)
  expect_length(made_by(view()), n + 1L)
  expect_identical(made_by(view()), character())
  edit <- function(rel, from, to) {
    f <- file.path(st, rel)
    x <- readLines(f, encoding = "UTF-8")
    k <- grep(from, x)[1L]
    expect_false(is.na(k))
    x[k] <- sub(from, to, x[k])
    writeLines(x, f, useBytes = TRUE)
  }
  # its file
  edit("spec/outputs/T-14-1-1.yml", "^label: .*$", "label: Another title")
  expect_identical(made_by(p <- view()), "T-14-1-1")
  expect_identical(.planner_body(p), .planner_body(.planner_from_spec(p$spec$study, p$spec$outputs)))
  # its row of the list of reports
  toc <- .spec_load(st)$study$toc$outputs
  id <- toc[[2L]]$id
  f <- file.path(st, "spec", "toc.yml")
  y <- yaml::read_yaml(f)
  y$outputs[[2L]]$section <- "Another section"
  yaml::write_yaml(y, f)
  expect_identical(made_by(p <- view()), id)
  expect_identical(p$outputs$section[p$outputs$output_id == id], "Another section")
  # what every report is made with: the study's data, a file of its series, an option
  edit("spec/data.yml", "level: ADaM", "level: SDTM")
  expect_length(made_by(view()), n + 1L)
  s <- list.files(file.path(st, "spec", "series"), "[.]yml$", recursive = TRUE, full.names = TRUE)[1L]
  cat("\n# a word\n", file = s, append = TRUE)
  expect_length(made_by(view()), n + 1L)
  old <- options(tflspec.view_test = 1)
  on.exit(options(old), add = TRUE)
  expect_length(made_by(view()), n + 1L)
})

test_that("a warning of a part is said once, by every read, as of the whole", {
  fresh_view()
  st <- view_study()
  sp <- .spec_load(st)
  real <- .planner_from_spec
  local_mocked_bindings(.planner_from_spec = function(study, outputs) {
    if ("T-14-1-1" %in% names(outputs)) warning("a word on T-14-1-1")
    real(study, outputs)
  })
  for (k in 1:2) {
    w <- capture_warnings(p <- .planner_of_reports(sp$study, sp$outputs, st))
    expect_identical(w, "a word on T-14-1-1")
    expect_identical(p, real(sp$study, sp$outputs))
  }
  # an error of two reports: the one the whole read says
  local_mocked_bindings(.planner_from_spec = function(study, outputs) {
    bad <- intersect(c("T-14-3-1", "T-14-1-1"), names(outputs))
    if (length(bad)) stop("no ", bad[1L])
    real(study, outputs)
  })
  expect_error(.planner_of_reports(sp$study, sp$outputs, st), "no T-14-3-1")
})

# -- the copy ----------------------------------------------------------------------

# the fixture study saved in a home, the reports `ids` as drafts and not in it
copy_study <- function(ids, env = parent.frame()) {
  local_home(env)
  s <- suppressMessages(create_sample_study(run = FALSE))
  st <- s$path
  drafts <- file.path(st, "ai", "spec", "outputs")
  dir.create(drafts, recursive = TRUE)
  suppressMessages(save_study(s))
  f <- file.path(st, "spec", "outputs", paste0(ids, ".yml"))
  file.copy(f, drafts)
  unlink(f)
  s <- suppressMessages(reload_from_spec(s$meta$study_id))
  suppressMessages(save_study(s))
  st
}
copy_in <- function(st, ids) {
  before <- .shared_md5(st)
  r <- suppressMessages(tfl_ai_adopt(st, ids))
  expect_identical(r$status, rep("adopted", length(ids)))
  .shared_changed(before, .shared_md5(st))
}

test_that("a copy writes byte for byte the files the read of every report writes", {
  skip_if_quick()
  ids <- c("T-14-1-1", "L-16-2-7", "F-14-2-3")
  files <- function(whole) {
    fresh_view()
    st <- copy_study(ids)
    if (whole) local_mocked_bindings(
      .planner_of_reports = function(study, outputs, root) .planner_from_spec(study, outputs),
      .outputs_to_check = function(diff, outputs, n, r, shared) outputs)
    for (k in list(ids[1:2], ids[3L])) {
      expect_identical(copy_in(st, k), character())
      s <- .ai_reload_study("SAMPLE-01", unsaved = FALSE, shared = character())
      s$planner <- .study_spec_keys(s$planner)
      suppressMessages(save_study(s, base = s, fill_widths = TRUE))
    }
    # (the copy's own record and study.yml's `updated` have the time; the
    # definitions' md5s, the folder)
    f <- setdiff(list.files(st, recursive = TRUE, all.files = TRUE),
                 c("ai/adopted.csv", "programs/tfl/.definitions.csv"))
    f <- f[!startsWith(f, "logs/")]
    y <- file.path(st, "study.yml")
    writeLines(grep("^updated: ", readLines(y), value = TRUE, invert = TRUE), y)
    list(md5 = stats::setNames(unname(tools::md5sum(file.path(st, f))), f),
         view = .planner_body(open_study("SAMPLE-01")$planner))
  }
  a <- files(TRUE)
  b <- files(FALSE)
  expect_true(all(c("programs/tfl/T-14-1-1.R", "spec/outputs/F-14-2-3.yml") %in% names(b$md5)))
  expect_identical(b, a)
})

test_that("a copy reads and checks the reports copied, no other", {
  fresh_view()
  st <- copy_study("T-14-1-1")
  invisible(.planner_from_yaml(st))
  .yaml_normal(open_study("SAMPLE-01"))
  copy_in(st, "T-14-1-1")
  checked <- NULL
  real <- .check_programs
  local_mocked_bindings(.check_programs = function(p, outputs, ...) {
    checked <<- outputs
    real(p, outputs, ...)
  })
  expect_identical(made_by(s <- .ai_reload_study("SAMPLE-01", unsaved = FALSE, shared = character())), "T-14-1-1")
  expect_identical(s$spec$status, "adopted")
  # (and a figure that prints its numbers, if one does)
  expect_identical(checked, "T-14-1-1")
})

test_that("a second copy after a save makes the new report's rows only, the study as saved too", {
  fresh_view()
  ids <- c("T-14-1-1", "F-14-2-3")
  st <- copy_study(ids)
  copy_in(st, ids[1L])
  s <- .ai_reload_study("SAMPLE-01", unsaved = FALSE, shared = character())
  s$planner <- .study_spec_keys(s$planner)
  suppressMessages(save_study(s, base = s, fill_widths = TRUE))
  copy_in(st, ids[2L])
  expect_identical(made_by(.ai_reload_study("SAMPLE-01", unsaved = FALSE, shared = character())), ids[2L])
})

test_that("a report nobody touched does not refuse a copy; one a shared change breaks does, both named", {
  fresh_view()
  st <- copy_study("T-14-1-1")
  copy_in(st, "T-14-1-1")
  real <- program_code
  local_mocked_bindings(program_code = function(x, output_id, ...) {
    if (identical(output_id, "T-14-3-1")) stop("no data row SAF")
    real(x, output_id, ...)
  })
  state <- .read_state("SAMPLE-01", tflplanner_home())
  s <- .ai_reload_study("SAMPLE-01", unsaved = FALSE, shared = character())
  expect_identical(s$spec$status, "adopted")
  # the same copy, had it changed the study's data too
  .write_state(.study_from_state(state), tflplanner_home())
  e <- tryCatch(.ai_reload_study("SAMPLE-01", unsaved = FALSE, shared = "spec/data.yml"),
                tflplanner_spec_invalid = function(e) e)
  expect_s3_class(e, "tflplanner_spec_invalid")
  m <- e$problems$message[grepl("T-14-3-1", e$problems$message)]
  expect_match(m, "no data row SAF")
  expect_match(m, "the copy changed spec/data.yml", fixed = TRUE)
})

test_that("what every report is made with changed by hand before a copy: the check is as without one", {
  fresh_view()
  st <- copy_study("T-14-1-1")
  shared <- copy_in(st, "T-14-1-1")
  state <- .read_state("SAMPLE-01", tflplanner_home())
  expect_true(nzchar(state$made_with))
  got <- list()
  real <- .outputs_to_check
  local_mocked_bindings(.outputs_to_check = function(diff, outputs, n, r, shared = NULL) {
    x <- real(diff, outputs, n, r, shared)
    got[[length(got) + 1L]] <<- list(all = outputs, checked = x, null = is.null(shared))
    x
  })
  back <- function() .write_state(.study_from_state(state), tflplanner_home())
  # nothing by hand: the report copied
  .ai_reload_study("SAMPLE-01", unsaved = FALSE, shared = shared)
  expect_identical(got[[1L]]$checked, "T-14-1-1")
  # a reload that is no copy
  back()
  .ai_reload_study("SAMPLE-01", unsaved = FALSE)
  expect_true(got[[2L]]$null)
  expect_identical(got[[2L]]$checked, got[[2L]]$all)
  # a function of the study, a file of its series, an option
  back()
  f <- file.path(st, "programs", "ard", "functions", "mine.R")
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  writeLines("mine <- function(x) x", f)
  .ai_reload_study("SAMPLE-01", unsaved = FALSE, shared = shared)
  expect_true(got[[3L]]$null)
  unlink(f)
  back()
  old <- options(tflspec.view_test = 1)
  on.exit(options(old), add = TRUE)
  .ai_reload_study("SAMPLE-01", unsaved = FALSE, shared = shared)
  expect_true(got[[4L]]$null)
})

test_that("the shared file is named on another report's row only", {
  p <- .spec_problems("spec", c("T-14-3-1: no data row", "T-14-1-1: bad", "R cannot read it: x", "a word"))
  m <- .name_shared(p, "spec/data.yml", c("T-14-3-1", "T-14-3-2"))$message
  expect_identical(grepl("the copy changed spec/data.yml", m, fixed = TRUE), c(TRUE, FALSE, FALSE, FALSE))
})

test_that("a list of reports with a number as an id, or a bare word, reads as with all at once", {
  fresh_view()
  st <- view_study()
  sp <- .spec_load(st)
  for (e in list(list(id = 14, section = "x"), "T-9")) {
    s <- sp$study
    s$toc$outputs <- c(s$toc$outputs, list(e))
    a <- tryCatch(.planner_from_spec(s, sp$outputs), error = conditionMessage)
    b <- tryCatch(.planner_of_reports(s, sp$outputs, st), error = conditionMessage)
    expect_identical(b, a)
  }
})

test_that("what a copy changed of the shared files is told by their contents", {
  st <- view_study()
  a <- .shared_md5(st)
  expect_true(all(c("study.yml", "spec/data.yml") %in% names(a)))
  expect_false(any(grepl("^spec/(outputs|toc)", names(a))))
  expect_identical(.shared_changed(a, .shared_md5(st)), character())
  cat("\n", file = file.path(st, "spec", "data.yml"), append = TRUE)
  writeLines("x: 1", file.path(st, "spec", "new.yml"))
  expect_setequal(.shared_changed(a, .shared_md5(st)), c("spec/data.yml", "spec/new.yml"))
})
