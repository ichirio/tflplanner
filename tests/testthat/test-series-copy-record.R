# The study's copy of its series (spec/series/) is part of what a study is
# read from: a file of it changed outside the app was not seen at the next
# opening, and the ARD programs were then written with the old default and the
# reports' programs with the new one.

scr_id <- "14.2.4"
scr_copy <- function(s, f) file.path(.series_copy_root(s$path), "tflspec_v1", f)
scr_sub <- function(f, from, to) {
  x <- readLines(f, encoding = "UTF-8", warn = FALSE)
  k <- which(grepl(from, x, fixed = TRUE))[1L]
  stopifnot(!is.na(k))
  x[k] <- sub(from, to, x[k], fixed = TRUE)
  writeLines(x, f, useBytes = TRUE)
}
scr_open <- function(s) suppressMessages(open_study(s$path))
scr_rows <- function(s, id = scr_id) {
  a <- s$planner$ard$analyses
  a[a$output_id %in% id, ]
}
scr_marks <- function(s, id = scr_id) {
  c(run = .ard_status(s, "run", only = id)$state, report = .report_run_state(s, id)$state,
    working = .ard_status(s, only = id)$state, preview = ard_preview_state(s, id))
}
# the user's sample with one report
scr_study <- function(id = scr_id) {
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  for (o in setdiff(s$planner$outputs$output_id, id)) s$planner <- remove_output(s$planner, o)
  suppressMessages(save_study(s))
}
# its state as one of before: none of the copy's files in its record
scr_old_state <- function(s) {
  f <- .state_file(s$meta$study_id, tflplanner_home())
  st <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  st$files <- st$files[!.is_series_file(names(st$files))]
  .write_lines_atomic(enc2utf8(.json(st)), f)
}

test_that("a template of the copy changed: after a plain opening every mark is outdated, and a run gives its number in the ARD and the report", {
  skip_on_cran()
  local_home()
  s <- scr_study()
  expect_true(all(suppressMessages(run_batch(s, only = scr_id))$status %in% "OK"))
  s <- scr_open(s)
  expect_true(suppressMessages(update_study_ard(s, scr_id))$ok)
  suppressMessages(fetch_ard(s, scr_id))
  expect_identical(unname(scr_marks(s)), c("built", "ok", "built", "current"))
  levels <- function(s) {
    root <- .ard_run_current(s, scr_id) %||% s$path
    d <- as.data.frame(readRDS(list.files(root, paste0("^", scr_id, "[.]rds$"), recursive = TRUE, full.names = TRUE)[1L]))
    unique(unlist(d$stat[d$stat_name %in% "conf.level"]))
  }
  expect_identical(levels(s), 0.95)
  scr_sub(scr_copy(s, "templates/t_response.yml"), "default: !series conf_level", "default: 0.9")
  b <- scr_open(s)
  expect_identical(b$spec$status, "adopted")
  expect_identical(b$spec$files$file, "spec/series/tflspec_v1/templates/t_response.yml")
  expect_identical(b$spec$outputs, scr_id)
  expect_identical(unname(scr_marks(b)), rep("outdated", 4L))
  expect_identical(scr_rows(b), scr_rows(suppressMessages(reload_from_spec(s$meta$study_id))))
  b <- suppressMessages(save_study(b))
  code <- function(d) paste(readLines(file.path(b$path, "programs", d, paste0(scr_id, ".R")), encoding = "UTF-8"), collapse = "\n")
  expect_match(code("ard"), "conf.level = 0.9)", fixed = TRUE)
  expect_match(code("tfl"), "90% CI", fixed = TRUE)
  # (its footnote is a text typed in the report)
  expect_no_match(paste(code("ard"), code("tfl")), "0[.]95|95% CI(\"|[)])")
  expect_true(all(suppressMessages(run_batch(b, only = scr_id))$status %in% "OK"))
  b <- scr_open(b)
  expect_identical(scr_marks(b)[c("run", "report")], c(run = "built", report = "ok"))
  expect_identical(levels(b), 0.9)
})

test_that("every file of the copy is looked at, added and taken away too; the others are not read", {
  local_home()
  s <- scr_study()
  expect_true(all(.series_copy_files(s$path) %in% spec_status(s)$file))
  changed <- function(s) {
    d <- spec_status(s)
    stats::setNames(d$status, d$file)[d$status != "same"]
  }
  expect_length(changed(s), 0L)
  for (f in c("series.yml", "ard_methods.yml", "ard_statistics.yml", "setup_code.yml", "options.yml",
              "code_templates.yml", "templates/style_table.yml", "R/sample_dm_table.R")) {
    x <- readLines(scr_copy(s, f), encoding = "UTF-8", warn = FALSE)
    writeLines(c(x, "# a note"), scr_copy(s, f), useBytes = TRUE)
    rel <- paste0("spec/series/tflspec_v1/", f)
    expect_identical(changed(s), stats::setNames("changed", rel), info = f)
    # (a note changes no report: taken in, no part changed, once)
    b <- scr_open(s)
    expect_identical(b$spec$status, "touched", info = f)
    expect_length(changed(b), 0L)
  }
  writeLines("# mine", scr_copy(s, "R/mine.R"))
  unlink(scr_copy(s, "templates/page_small.yml"))
  expect_identical(changed(s)[order(names(changed(s)))],
                   c("spec/series/tflspec_v1/R/mine.R" = "added", "spec/series/tflspec_v1/templates/page_small.yml" = "removed"))
  scr_open(s)
  expect_length(changed(s), 0L)
  # the size and the time are looked at first: only another time is read, and
  # the same content is no change
  read <- character()
  real <- .md5_text
  local_mocked_bindings(.md5_text = function(f) {
    read <<- c(read, f)
    real(f)
  })
  scr_open(s)
  expect_false(any(grepl("/series/", read, fixed = TRUE)))
  Sys.setFileTime(scr_copy(s, "series.yml"), Sys.time() - 100)
  expect_length(changed(s), 0L)
  expect_identical(basename(read[grepl("/series/", read, fixed = TRUE)]), "series.yml")
})

test_that("a study saved before the copy was recorded is read whole once: silent, or what differs taken in", {
  local_home()
  s <- scr_study()
  scr_old_state(s)
  # no save or run is stopped for files no record names
  expect_true(all(spec_status(s)$status == "same"))
  whole <- 0L
  real <- .read_spec
  local_mocked_bindings(.read_spec = function(...) {
    whole <<- whole + 1L
    real(...)
  })
  expect_no_message(b <- open_study(s$path), message = "changed outside")
  expect_identical(b$spec$status, "same")
  expect_identical(whole, 1L)
  expect_true(all(.series_copy_files(s$path) %in% spec_status(s)$file))
  expect_identical(scr_open(s)$spec$status, "same")
  expect_identical(whole, 1L)
  # changed while nothing recorded it
  scr_old_state(s)
  scr_sub(scr_copy(s, "series.yml"), "conf_level: 0.95", "conf_level: 0.9")
  expect_message(b <- open_study(s$path), "changes were loaded: spec/series.", fixed = TRUE)
  expect_identical(b$spec$outputs, scr_id)
  expect_true(any(grepl("conf.level = 0.9)", scr_rows(b)$code, fixed = TRUE)))
  expect_identical(scr_open(s)$spec$status, "same")
})

test_that("the copy changed while the study is open: a save stops; written back, the programs are the copy's of now", {
  local_home()
  s <- scr_study()
  scr_sub(scr_copy(s, "series.yml"), "conf_level: 0.95", "conf_level: 0.9")
  writeLines("# mine", scr_copy(s, "R/mine.R"))
  e <- tryCatch(save_study(s), tflplanner_spec_changed = identity)
  expect_s3_class(e, "tflplanner_spec_changed")
  expect_setequal(e$files$file[e$files$status != "same"],
                  paste0("spec/series/tflspec_v1/", c("series.yml", "R/mine.R")))
  b <- suppressMessages(write_spec(s))
  expect_true(file.exists(scr_copy(s, "R/mine.R")))
  expect_true(any(grepl("conf_level: 0.9$", readLines(scr_copy(s, "series.yml"), warn = FALSE))))
  code <- paste(readLines(file.path(b$path, "programs", "ard", paste0(scr_id, ".R"))), collapse = "\n")
  expect_match(code, "conf.level = 0.9)", fixed = TRUE)
  expect_true(all(spec_status(b)$status == "same"))
})

test_that("a value of the series changed in the app: the save writes the ARD program and the report's with it", {
  local_home()
  s <- scr_study()
  s$planner$series_edits <- list(tflspec_v1 = list(conf_level = "0.9"))
  b <- suppressMessages(save_study(s))
  expect_true(any(grepl("conf.level = 0.9)", scr_rows(b)$code, fixed = TRUE)))
  for (d in c("ard", "tfl")) {
    code <- paste(readLines(file.path(b$path, "programs", d, paste0(scr_id, ".R"))), collapse = "\n")
    expect_no_match(code, "0[.]95|95% CI(\"|[)])", info = d)
  }
  o <- scr_open(b)
  expect_identical(o$spec$status, "same")
  expect_identical(scr_rows(o), scr_rows(b))
})

test_that("a file of the copy copied again in the app is taken in, unsaved changes kept, and the next save goes through", {
  local_home()
  s <- scr_study()
  scr_sub(scr_copy(s, "templates/t_response.yml"), "default: !series conf_level", "default: 0.9")
  s <- suppressMessages(save_study(scr_open(s)))
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    session$flushReact()
    expect_true(any(grepl("conf.level = 0.9)", scr_rows(list(planner = rv$p))$code, fixed = TRUE)))
    p <- rv$p
    for (i in output_ids(p)) p <- .set_report_label(p, i, "Another title")
    rv$p <- p
    session$flushReact()
    session$setInputs(series_recopy = list(key = "tflspec_v1/t_response"))
    session$setInputs(series_recopy_ok = 1)
    session$flushReact()
    expect_true(any(grepl("conf.level = 0.95)", scr_rows(list(planner = rv$p))$code, fixed = TRUE)))
    expect_identical(rv$p$outputs$description, "Another title")
    session$setInputs(save = 1)
    session$flushReact()
    expect_true(all(spec_status(s$meta$study_id)$status == "same"))
    expect_identical(rv$saved$outputs$description, "Another title")
  })
})

test_that("what the app itself writes into the copy is no change made outside: the next save goes through", {
  local_home()
  s <- scr_study()
  ok <- function(s) expect_identical(unique(spec_status(s)$status), "same")
  # a style's page, at a save
  was <- readLines(scr_copy(s, "templates/page_standard.yml"), warn = FALSE)
  s$planner$style_edits <- list("tflspec_v1/page_standard" = list(rtf_page = list(orientation = "portrait")))
  s <- suppressMessages(save_study(s))
  expect_false(identical(readLines(scr_copy(s, "templates/page_standard.yml"), warn = FALSE), was))
  ok(s)
  ok(suppressMessages(save_study(s)))
  # the series copied for a page: the files the copy lacks
  unlink(scr_copy(s, "templates/page_small.yml"))
  s <- scr_open(s)
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", target = scr_id, step = "page")
    p <- rv$p
    for (i in output_ids(p)) p <- .set_report_label(p, i, "Another title")
    rv$p <- p
    session$flushReact()
    session$setInputs(pg_copy_series = 1)
    expect_true(file.exists(scr_copy(s, "templates/page_small.yml")))
    ok(s)
    expect_identical(rv$p$outputs$description, "Another title")
    session$setInputs(save = 1)
    expect_identical(rv$saved$outputs$description, "Another title")
  })
})

scr_out <- function(s, id = scr_id) file.path(s$path, s$planner$spec$where[[id]])
scr_code <- function(s, d, id = scr_id) {
  paste(readLines(file.path(s$path, "programs", d, paste0(id, ".R")), encoding = "UTF-8"), collapse = "\n")
}

test_that("one report's file and a file of the copy changed together: both are taken in, the report's change alone can be left out", {
  local_home()
  dm <- "14.1.2"
  s <- scr_study(c(scr_id, dm))
  writeLines(c(readLines(scr_out(s, dm), encoding = "UTF-8"), "note: By hand"), scr_out(s, dm), useBytes = TRUE)
  scr_sub(scr_copy(s, "series.yml"), "conf_level: 0.95", "conf_level: 0.9")
  b <- scr_open(s)
  expect_identical(b$spec$status, "adopted")
  expect_setequal(b$spec$files$file, c("spec/series/tflspec_v1/series.yml", s$planner$spec$where[[dm]]))
  expect_identical(b$spec$parts, paste0("report:", dm))
  expect_setequal(b$spec$outputs, c(scr_id, dm))
  expect_identical(b$planner$spec$outputs[[dm]]$note, "By hand")
  expect_true(any(grepl("conf.level = 0.9)", scr_rows(b)$code, fixed = TRUE)))
  out <- suppressMessages(.apply_adoption(b, character()))
  expect_null(out$planner$spec$outputs[[dm]]$note)
  for (d in c("ard", "tfl")) expect_no_match(scr_code(out, d), "0[.]95|95% CI(\"|[)])", info = d)
  expect_match(scr_code(out, "ard"), "conf.level = 0.9)", fixed = TRUE)
  expect_identical(scr_open(out)$spec$status, "same")
})

test_that("the copy alone changed: nothing to choose, and why is said", {
  local_home()
  s <- scr_study()
  scr_sub(scr_copy(s, "series.yml"), "conf_level: 0.95", "conf_level: 0.9")
  b <- scr_open(s)
  expect_identical(b$spec$status, "adopted")
  expect_length(b$spec$parts, 0L)
  expect_null(b$spec$was)
  expect_identical(b$spec$no_was, .copy_read_msg)
  expect_identical(.apply_adoption(b, character()), b)
})

test_that("a study open while another session saved a value of the copy: its save writes the programs with that value", {
  local_home()
  s <- scr_study()
  a <- s
  a$planner$series_edits <- list(tflspec_v1 = list(conf_level = "0.9"))
  suppressMessages(save_study(a))
  mine <- s
  for (i in output_ids(mine$planner)) mine$planner <- .set_report_label(mine$planner, i, "Another title")
  b <- suppressMessages(save_study(mine, base = s))
  expect_identical(b$planner$outputs$description, "Another title")
  expect_match(scr_code(b, "ard"), "conf.level = 0.9)", fixed = TRUE)
  expect_true(any(grepl("conf.level = 0.9)", scr_rows(b)$code, fixed = TRUE)))
})

test_that("a file of the copy changed outside that an unsaved edit is of too: asked, neither is lost", {
  local_home()
  s <- scr_study()
  f <- "spec/series/tflspec_v1/series.yml"
  mine <- s
  mine$planner$series_edits <- list(tflspec_v1 = list(conf_level = "0.9"))
  mine$planner$style_edits <- list("tflspec_v1/page_standard" = list(rtf_page = list(orientation = "portrait")))
  scr_sub(scr_copy(s, "series.yml"), "conf_level: 0.95", "conf_level: 0.8")
  now <- scr_open(s)
  m <- .merge_studies(s, mine, now, now$spec$files)
  expect_identical(m$conflicts, paste0("file:", f))
  expect_identical(.part_labels(m$conflicts), f)
  expect_null(m$study$planner$series_edits)
  expect_identical(m$study$planner$style_edits, mine$planner$style_edits)
  expect_identical(.other_edits(m$mine$planner), .other_edits(mine$planner))
  # a file no edit goes into: nothing to ask
  m <- .merge_studies(s, mine, now, data.frame(file = "spec/series/tflspec_v1/options.yml", status = "changed"))
  expect_length(m$conflicts, 0L)
  expect_identical(.other_edits(m$study$planner), .other_edits(mine$planner))
})
