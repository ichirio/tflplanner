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
    p$outputs$description[p$outputs$output_id == "T-14-1-2"] <- "Left unsaved"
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
  expect_message(s <- open_study("SAMPLE-01", home = x$home), "cannot be read with the packages installed now")
  expect_identical(s$spec$status, "invalid")
  expect_true(s$spec$not_changed)
  expect_identical(lapply(c(.state_file("SAMPLE-01", x$home), .draft_file("SAMPLE-01", x$home)), readLines), before)
})

test_that("8-4-3: a draft stays while the app asks 'the files' version or mine?'; answered, it goes", {
  # (it was deleted two seconds after a part of the files' changes was left
  # out, the question still there: an app closed then had lost the changes)
  x <- .sb_study()
  s <- .sb_open(x)
  s$planner$outputs$description[s$planner$outputs$output_id == "T-14-1-2"] <- "Left unsaved"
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
    expect_setequal(rv$study$spec$parts, c("report list", "sheet:tables"))
    session$setInputs(adopt_parts = "report list", adopt_ok = 1)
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
    expect_no_match(h, "spec_writeback", fixed = TRUE)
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
