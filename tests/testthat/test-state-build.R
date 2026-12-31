# A study's kept state (state.json) names the packages that made it: made by
# other builds, the study's files are read again when it is opened, and
# unsaved changes stay

skip_on_cran()
skip_if_quick()  # slow: it writes and opens the sample study (helper.R)

# the sample study, its state then as an older tflspec left it: a template
# report's analyses never read (`gone`), made by the builds `made_by`
.sb_study <- function(env = parent.frame()) {
  home <- local_home(env)
  suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  suppressMessages(save_study(s, home = home))
  list(home = home, path = s$path, id = "F-14-2-3")
}
.sb_older <- function(f, gone, made_by = NULL) {
  st <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  cut <- function(p) {
    a <- p$ard$analyses
    keep <- !vapply(a$output_id, identical, NA, gone)
    p$ard$analyses <- lapply(a, `[`, keep)
    p
  }
  st$planner <- cut(st$planner)
  if (!is.null(st[["spec"]]$base)) st[["spec"]]$base <- cut(st[["spec"]]$base)
  st$made_by <- made_by
  writeLines(enc2utf8(.json(st)), f, useBytes = TRUE)
}
.sb_n <- function(s, id) sum(s$planner$ard$analyses$output_id %in% id)
.sb_open <- function(x) suppressMessages(open_study("SAMPLE-01", home = x$home))

test_that("8-4-8: a state made by another build is read anew from the files, once; the same build's is not", {
  x <- .sb_study()
  f <- .state_file("SAMPLE-01", x$home)
  n <- .sb_n(.sb_open(x), x$id)
  expect_gt(n, 0L)
  now <- .made_by()
  expect_named(now, c("tflplanner", "tflspec", "rtfreporter"))
  expect_identical(.read_state("SAMPLE-01", x$home)$made_by, now)
  # the same builds: opened from the state, no file read
  .sb_older(f, x$id, now)
  expect_identical(.sb_n(.sb_open(x), x$id), 0L)
  # each of the packages another one, newer or older (the same version, built
  # another time, too); a state of before says none
  other <- c(lapply(names(now), function(p) utils::modifyList(now, stats::setNames(list(paste(now[[p]], "x")), p))),
             list(utils::modifyList(now, list(tflspec = "0.0.1")), NULL))
  for (m in other) {
    .sb_older(f, x$id, m)
    expect_no_message(s <- open_study("SAMPLE-01", home = x$home))
    expect_identical(s$spec$status, "same")
    expect_identical(.sb_n(s, x$id), n)
    expect_identical(.read_state("SAMPLE-01", x$home)$made_by, now)
  }
  local_mocked_bindings(.planner_from_yaml = function(...) stop("read"))
  expect_identical(.sb_n(.sb_open(x), x$id), n)
})

test_that("8-4-8: a state whose sheets are the same takes the builds' names too", {
  x <- .sb_study()
  f <- .state_file("SAMPLE-01", x$home)
  st <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  st$made_by <- list(tflspec = "0.0.1")
  writeLines(enc2utf8(.json(st)), f, useBytes = TRUE)
  expect_identical(.sb_open(x)$spec$status, "same")
  expect_identical(.read_state("SAMPLE-01", x$home)$made_by, .made_by())
})

# unsaved changes `edit` made with the older build, its state and draft
.sb_draft <- function(x, edit) {
  s <- .sb_open(x)
  s$planner <- edit(s$planner)
  .write_draft(s, x$home)
  for (f in c(.state_file("SAMPLE-01", x$home), .draft_file("SAMPLE-01", x$home))) {
    .sb_older(f, x$id, list(tflspec = "0.0.1"))
  }
}
.sb_label <- function(p, id) .tpl_of(p, id)$args$x_label
.sb_arg <- function(p, id) {
  args <- .tpl_of(p, id)$args
  args$x_label <- "Left unsaved"
  .write_report_population(p, id, NULL, output = .tpl_output(p, id, args))
}

test_that("8-4-8, 8-4-3: unsaved changes made with another build are kept, on the files as read now", {
  x <- .sb_study()
  n <- .sb_n(.sb_open(x), x$id)
  # the view's alone (the draft has no spec), a template's argument, and both
  text <- function(p) {
    p <- .set_report_label(p, "T-14-1-2", "Left unsaved")
    p
  }
  for (e in list(list(text = TRUE, arg = FALSE), list(text = FALSE, arg = TRUE), list(text = TRUE, arg = TRUE))) {
    .drop_draft("SAMPLE-01", x$home)
    .sb_draft(x, function(p) {
      if (e$arg) p <- .sb_arg(p, x$id)
      if (e$text) p <- text(p)
      p
    })
    # (opened twice: the app closed before the question is answered)
    for (i in 1:2) {
      s <- .sb_open(x)
      expect_identical(.sb_n(s, x$id), n)
      m <- .draft_on(.read_draft("SAMPLE-01", x$home), s, x$home)
      expect_identical(m$conflicts, character())
      p <- m$study$planner
      expect_identical(.sb_n(m$study, x$id), n)
      expect_identical(p$ard$analyses$output_id, s$planner$ard$analyses$output_id)
      expect_identical("Left unsaved" %in% p$outputs$description, e$text)
      expect_identical(identical(.sb_label(p, x$id), "Left unsaved"), e$arg)
    }
  }
})

test_that("8-4-8, 8-4-3: in the app: the draft of another build is offered, taken back and saved whole", {
  x <- .sb_study()
  n <- .sb_n(.sb_open(x), x$id)
  .sb_draft(x, function(p) .sb_arg(p, x$id))
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    expect_false(isTRUE(rv$adopting))
    expect_false(is.null(rv$draft))
    session$setInputs(draft_restore = 1)
    session$setInputs(save = 1)
  })
  s <- .sb_open(x)
  expect_identical(.sb_label(s$planner, x$id), "Left unsaved")
  expect_identical(.sb_n(s, x$id), n)
  expect_false(file.exists(.draft_file("SAMPLE-01", x$home)))
  expect_false(file.exists(.draft_base_file("SAMPLE-01", x$home)))
})

test_that("8-4-8-1: files the packages installed now cannot read: open as last saved, nothing written over, the draft kept", {
  x <- .sb_study()
  .sb_draft(x, function(p) .sb_arg(p, x$id))
  before <- lapply(c(.state_file("SAMPLE-01", x$home), .draft_file("SAMPLE-01", x$home)), readLines)
  local_mocked_bindings(.planner_from_yaml = function(...) stop("a key of a newer tflspec"))
  # (no package is older: updating is not the advice; the reason says where and what to write)
  expect_message(s <- open_study("SAMPLE-01", home = x$home), "hold something this version does not read")
  expect_identical(s$spec$status, "invalid")
  expect_true(s$spec$not_changed)
  expect_identical(lapply(c(.state_file("SAMPLE-01", x$home), .draft_file("SAMPLE-01", x$home)), readLines), before)
})

test_that("8-4-3: a draft stays while the app asks 'the files' version or mine?'; answered, it goes", {
  # (it was deleted two seconds after a part of the files' changes was left
  # out, the question still there: an app closed then had lost the changes)
  x <- .sb_study()
  s <- .sb_open(x)
  s$planner <- .set_report_label(s$planner, "T-14-1-2", "Left unsaved")
  .write_draft(s, x$home)
  # the same report's label changed by hand in the report list's file
  f <- file.path(x$path, "spec", "toc.yml")
  y <- readLines(f, encoding = "UTF-8")
  expect_true(any(grepl("label: Subject disposition", y, fixed = TRUE)))
  writeLines(sub("label: Subject disposition", "label: By hand", y, fixed = TRUE), f, useBytes = TRUE)
  # ... and a note of another report, the part the user leaves out
  f <- file.path(x$path, "spec", "outputs", "T-14-1-3.yml")
  y <- readLines(f, encoding = "UTF-8")
  writeLines(c(y[!startsWith(y, "note:")], "note: by hand"), f, useBytes = TRUE)
  there <- function() file.exists(.draft_file("SAMPLE-01", x$home))
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    expect_setequal(rv$study$spec$parts, c("entry:T-14-1-2", "report:T-14-1-3"))
    session$setInputs(adopt_parts = "entry:T-14-1-2", adopt_ok = 1)
    expect_false(is.null(rv$spec_merge))
    # the question open, time passes (the draft's own pause is 2 s)
    session$elapse(10000)
    expect_true(there())
    session$setInputs(merge_files = 1)
    session$elapse(10000)
    expect_false(there())
  })
})

test_that("8-4-8-1: a report whose template the packages installed now cannot read: its file and the reason said, nothing changed", {
  x <- .sb_study()
  n <- .sb_n(.sb_open(x), x$id)
  # (the state is a newer build's, whole; this tflspec does not know the template)
  f <- .state_file("SAMPLE-01", x$home)
  st <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  st$made_by$tflspec <- "9.9.9"
  writeLines(enc2utf8(.json(st)), f, useBytes = TRUE)
  files <- c(f, file.path(x$path, .spec_files_yaml(x$path)))
  md5 <- tools::md5sum(files)
  real <- tflspec::tfl_template_to_spec
  local_mocked_bindings(tfl_template_to_spec = function(output, ...) {
    if (identical(output$id, x$id)) stop("template f_km: no argument `compare`")
    real(output, ...)
  }, .package = "tflspec")
  expect_message(s <- open_study("SAMPLE-01", home = x$home),
                 paste0("spec/outputs/", x$id, ".yml: template f_km: no argument `compare`"), fixed = TRUE)
  expect_identical(s$spec$status, "invalid")
  expect_identical(s$spec$problems$file, paste0("spec/outputs/", x$id, ".yml"))
  expect_identical(.sb_n(s, x$id), n)
  expect_identical(tools::md5sum(files), md5)
  # the same shown in the app: the file, the reason, no button that overwrites
  suppressWarnings(shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    h <- as.character(output$spec_card$html)
    expect_match(h, paste0(x$id, ".yml"), fixed = TRUE)
    expect_match(h, "no argument `compare`", fixed = TRUE)
    # ... and which package it is
    expect_match(h, "tflspec: last opened with 9.9.9, now ", fixed = TRUE)
    # (no package is older here: the reason says what is wrong, updating is not the advice)
    expect_match(h, "hold something this version does not read", fixed = TRUE)
    expect_no_match(h, "Update the packages", fixed = TRUE)
    expect_no_match(h, "spec_writeback", fixed = TRUE)
  }))
})

# the kept state as another build or an earlier form left it, `file` (its path
# in the study) as it is now taken for what the app wrote
.sb_other <- function(x, file = NULL, format = NULL) {
  f <- .state_file("SAMPLE-01", x$home)
  st <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  st$made_by$tflspec <- "0.0.1"
  if (!is.null(format)) st$format <- format
  if (!is.null(file)) st$files[[file]] <- as.list(.spec_fingerprints(x$path)[[file]])
  writeLines(enc2utf8(.json(st)), f, useBytes = TRUE)
}

test_that("8-4-8-1: a template report with a required value not given yet is unfinished, not unread", {
  x <- .sb_study()
  s <- .sb_open(x)
  unfinished <- function(p, id, args) .spec_add_output(p, tflspec::tfl_output(id, "figure",
    template = .tpl_write_args(list(name = "tflspec_v1/f_rate_plot"), args)))
  # (one by its template's rule, row_var or events; one by a required argument)
  s$planner <- unfinished(s$planner, "F-RULE", list(from = "ADAE", population = "SAF", by = "TRT01A", ref_group = "Control"))
  s$planner <- unfinished(s$planner, "F-NONE", list(from = "ADAE"))
  suppressMessages(save_study(s, home = x$home))
  files <- file.path(x$path, .spec_files_yaml(x$path))
  md5 <- tools::md5sum(files)
  for (format in list(NULL, 2L)) {
    .sb_other(x, format = format)
    expect_no_message(s <- open_study("SAMPLE-01", home = x$home))
    expect_identical(s$spec$status, "same")
    # said where it is worked on: the card's and the preview's list of what is empty
    expect_setequal(.tpl_missing_report(s$planner, "F-RULE"), c("row_var", "events"))
    expect_true(length(.tpl_missing_report(s$planner, "F-NONE")) > 0L)
    # ... and Check's errors (R/check_bg.R)
    sp <- s$planner$spec
    said <- tflspec::tfl_check_findings(sp$study, output_id = c("F-RULE", "F-NONE"), reports = sp$outputs)
    expect_setequal(said$output_id[said$level %in% "error"], c("F-RULE", "F-NONE"))
    suppressMessages(save_study(s, home = x$home, base = s))
    expect_identical(tools::md5sum(files), md5)
  }
  # an argument the template does not take, in the same report: unread
  r <- "spec/outputs/F-RULE.yml"
  y <- readLines(file.path(x$path, r), encoding = "UTF-8")
  writeLines(append(y, "  gone_arg: yes", grep("name: tflspec_v1/f_rate_plot", y)), file.path(x$path, r), useBytes = TRUE)
  .sb_other(x, r)
  s <- .sb_open(x)
  expect_identical(s$spec$status, "invalid")
  expect_identical(s$spec$problems$file, r)
  expect_match(s$spec$problems$message, "gone_arg", fixed = TRUE)
})

test_that("8-4-8-1: a study open as last saved, its files not read, is not saved over them", {
  x <- .sb_study()
  r <- paste0("spec/outputs/", x$id, ".yml")
  y <- readLines(file.path(x$path, r), encoding = "UTF-8")
  writeLines(append(y, "  gone_arg: yes", grep("^  name: ", y)[1L]), file.path(x$path, r), useBytes = TRUE)
  .sb_other(x, r)
  now <- function() .save_snapshot(x$path)
  before <- now()
  s <- .sb_open(x)
  expect_identical(s$spec$status, "invalid")
  mine <- s
  mine$planner <- .set_report_label(mine$planner, mine$planner$outputs$output_id[1L], "Edited")
  e <- tryCatch(suppressMessages(save_study(mine, home = x$home, base = s)), error = identity)
  expect_s3_class(e, "tflplanner_spec_invalid")
  expect_match(conditionMessage(e), "gone_arg", fixed = TRUE)
  expect_identical(now(), before)
  # in the app: the lines to change are shown, the edit stays
  shown <- character()
  local_mocked_bindings(showModal = function(ui, ...) shown <<- c(shown, as.character(ui)), .package = "shiny")
  suppressWarnings(shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    p <- rv$p
    p <- .set_report_label(p, p$outputs$output_id[1L], "Edited")
    rv$p <- p
    session$flushReact()
    shown <<- character()
    session$setInputs(save = 1)
    expect_match(paste(shown, collapse = ""), "gone_arg", fixed = TRUE)
    expect_identical(rv$p$outputs$description[1L], "Edited")
  }))
  expect_identical(now(), before)
  # the file put right and read again: saved
  writeLines(y, file.path(x$path, r), useBytes = TRUE)
  s <- suppressMessages(reload_from_spec("SAMPLE-01", home = x$home))
  s$planner <- .set_report_label(s$planner, s$planner$outputs$output_id[1L], "Edited")
  s <- suppressMessages(save_study(s, home = x$home))
  expect_identical(.sb_open(x)$planner$outputs$description[1L], "Edited")
})

test_that("8-4-8-1: files nobody changed, a package OLDER than the study was last opened with: updating is the advice", {
  x <- .sb_study()
  .sb_open(x)
  f <- .state_file("SAMPLE-01", x$home)
  st <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  st$made_by$tflspec <- "9.9.9 R 4.6.1; ; 2099-01-01 00:00:00 UTC; unix"
  writeLines(enc2utf8(.json(st)), f, useBytes = TRUE)
  local_mocked_bindings(.planner_from_yaml = function(...) stop("a key of a newer tflspec"))
  expect_message(s <- open_study("SAMPLE-01", home = x$home), "Update the packages")
  expect_identical(s$spec$status, "invalid")
  expect_true(any(s$spec$packages$older))
  suppressWarnings(shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    h <- as.character(output$spec_card$html)
    expect_match(h, "Update the packages", fixed = TRUE)
    expect_no_match(h, "hold something this version does not read", fixed = TRUE)
  }))
})

test_that("8-4-8-1: the packages that differ, for people: version, build time, whether now older", {
  b <- "0.0.1 R 4.6.1; ; 2026-12-24 02:43:10 UTC; unix"
  local_mocked_bindings(.made_by = function() list(tflplanner = b, tflspec = sub("24 02:43", "23 09:00", b), rtfreporter = "0.9"))
  d <- .package_changes(list(made_by = list(tflplanner = b, tflspec = b, rtfreporter = "0.8")))
  expect_identical(d$package, c("tflspec", "rtfreporter"))
  expect_identical(d$was, c("0.0.1 (2026-12-24 02:43)", "0.8"))
  expect_identical(d$now, c("0.0.1 (2026-12-23 09:00)", "0.9"))
  expect_identical(d$older, c(TRUE, FALSE))
  expect_identical(nrow(.package_changes(list())), 0L)
})

test_that("8-4-3: files that do not read: the unsaved changes wait, and are offered once they read or are written back", {
  shown <- character()
  local_mocked_bindings(showModal = function(ui, ...) shown <<- c(shown, as.character(ui)), .package = "shiny")
  for (way in c("spec_reload", "spec_writeback")) for (answer in c("draft_restore", "draft_discard")) {
    x <- .sb_study()
    s <- .sb_open(x)
    s$planner <- .sb_arg(s$planner, x$id)
    .write_draft(s, x$home)
    f <- file.path(x$path, "spec", "outputs", "T-14-1-3.yml")
    y <- readLines(f, encoding = "UTF-8")
    writeLines(c(y, "note: [broken"), f, useBytes = TRUE)
    there <- function() file.exists(.draft_file("SAMPLE-01", x$home))
    shown <- character()
    suppressWarnings(shiny::testServer(server_for("SAMPLE-01"), {
      session$flushReact()
      rv <- session$userData$rv
      expect_identical(rv$study$spec$status, "invalid")
      expect_length(shown, 1L)
      expect_match(shown, "The app asks about them once the files can be read", fixed = TRUE)
      # time passes; read again as they are: still kept
      session$elapse(10000)
      expect_true(there())
      session$setInputs(spec_reload = 1)
      session$elapse(10000)
      expect_true(there())
      # the file put right and read again, or written over with the last save
      if (way == "spec_reload") writeLines(y, f, useBytes = TRUE)
      do.call(session$setInputs, stats::setNames(list(2), way))
      expect_false(identical(rv$spec$status, "invalid"))
      expect_match(shown[length(shown)], "some changes were not saved", fixed = TRUE)
      session$elapse(10000)
      expect_true(there())
      do.call(session$setInputs, stats::setNames(list(1), answer))
      session$setInputs(save = 1)
      session$elapse(10000)
      expect_false(there())
    }))
    expect_identical(identical(.sb_label(.sb_open(x)$planner, x$id), "Left unsaved"), answer == "draft_restore")
  }
})

test_that("8-4-3: an edit made while the files do not read: the changes of before are put aside, and said", {
  x <- .sb_study()
  s <- .sb_open(x)
  s$planner <- .sb_arg(s$planner, x$id)
  .write_draft(s, x$home)
  was <- readLines(.draft_file("SAMPLE-01", x$home))
  write("note: [broken", file.path(x$path, "spec", "outputs", "T-14-1-3.yml"), append = TRUE)
  said <- character()
  local_mocked_bindings(showNotification = function(ui, ...) said <<- c(said, as.character(ui)), .package = "shiny")
  suppressWarnings(shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    p <- rv$p
    p <- .set_report_label(p, p$outputs$output_id[1L], "Edited meanwhile")
    rv$p <- p
    session$elapse(5000)
  }))
  aside <- list.files(dirname(.draft_file("SAMPLE-01", x$home)), "^draft-unread-", full.names = TRUE)
  expect_length(aside, 1L)
  expect_identical(readLines(aside), was)
  expect_match(paste(said, collapse = "\n"), basename(aside), fixed = TRUE)
  expect_match(paste(readLines(.draft_file("SAMPLE-01", x$home)), collapse = ""), "Edited meanwhile", fixed = TRUE)
})

test_that("8-4-3: an edit made while the files do not read is merged once they are mended, and saved", {
  for (way in c("changed by hand", "not read by this build", "no copy kept")) {
    x <- .sb_study()
    f <- file.path(x$path, "spec", "outputs", paste0(x$id, ".yml"))
    y <- readLines(f, encoding = "UTF-8")
    bad <- if (way == "changed by hand") c(y, "note: [broken") else append(y, "  gone_arg: yes", grep("^  name: ", y)[1L])
    writeLines(bad, f, useBytes = TRUE)
    if (way != "changed by hand") {
      # (saved so, by an older tflspec that read it)
      st <- jsonlite::fromJSON(.state_file("SAMPLE-01", x$home), simplifyVector = FALSE)
      rel <- paste0("spec/outputs/", x$id, ".yml")
      st$made_by <- list(tflspec = "0.0.1")
      st$files[[rel]] <- as.list(.spec_fingerprints(x$path)[[rel]])
      st$text[[rel]] <- as.list(bad)
      if (way == "no copy kept") st$text <- NULL
      writeLines(enc2utf8(.json(st)), .state_file("SAMPLE-01", x$home), useBytes = TRUE)
    }
    said <- character()
    local_mocked_bindings(showNotification = function(ui, ...) said <<- c(said, as.character(ui)), .package = "shiny")
    suppressWarnings(shiny::testServer(server_for("SAMPLE-01"), {
      session$flushReact()
      rv <- session$userData$rv
      expect_identical(rv$spec$status, "invalid", info = way)
      edited <- way != "no copy kept"
      # (with no copy of its SPEC nothing can be edited: refused before anything is typed away)
      if (edited) rv$p <- .set_report_label(rv$p, "T-14-1-3", "Edited meanwhile") else
        expect_error(.set_report_label(rv$p, "T-14-1-3", "Edited meanwhile"), "the report has no SPEC")
      session$flushReact()
      writeLines(c("# mended", y), f, useBytes = TRUE)
      session$setInputs(spec_reload = 1)
      expect_identical(rv$p$outputs$description[rv$p$outputs$output_id == "T-14-1-3"] == "Edited meanwhile", edited, info = way)
      expect_false(identical(rv$spec$status, "invalid"), info = way)
      if (edited) {
        session$setInputs(save = 1)
        expect_false(session$userData$dirty(), info = way)
      }
    }))
    expect_identical(readLines(f, encoding = "UTF-8"), c("# mended", y), info = way)
    if (way != "no copy kept") {
      o <- .sb_open(x)$planner$outputs
      expect_identical(o$description[o$output_id == "T-14-1-3"], "Edited meanwhile", info = way)
    }
  }
})

test_that("8-4-3: a draft is written whole or not at all; one cut off is said and kept", {
  x <- .sb_study()
  s <- .sb_open(x)
  s$planner <- .sb_arg(s$planner, x$id)
  .write_draft(s, x$home)
  f <- .draft_file("SAMPLE-01", x$home)
  was <- readLines(f)
  # R ended in the middle of the next one
  local({
    local_mocked_bindings(.save_step = function(name) stop("cut"))
    expect_error(.write_draft(s, x$home), "cut")
  })
  expect_identical(readLines(f), was)
  expect_identical(list.files(dirname(f), "[.]tmp-"), character())
  # a draft of an older build, cut in half
  half <- substr(paste(was, collapse = "\n"), 1L, 2000L)
  writeLines(half, f)
  said <- character()
  local_mocked_bindings(showNotification = function(ui, ...) said <<- c(said, as.character(ui)), .package = "shiny")
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    session$elapse(10000)
  })
  expect_match(paste(said, collapse = "\n"), "could not be read back", fixed = TRUE)
  aside <- list.files(dirname(f), "^draft-unread-", full.names = TRUE)
  expect_length(aside, 1L)
  expect_identical(paste(readLines(aside), collapse = "\n"), half)
})
