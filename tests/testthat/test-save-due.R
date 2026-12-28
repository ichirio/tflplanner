# A save looks at, bridges and writes what changed, and at every report a shared
# thing changed for (tflplanner#1513, step 7)

skip_on_cran()
skip_if_quick()  # slow: it writes and opens the sample study (helper.R)

.sd_study <- function(env = parent.frame()) {
  home <- local_home(env)
  suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  suppressMessages(save_study(s, home = home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  .use_study(s$path)
  s
}
.sd_series_files <- function(root) file.path("spec", "series", list.files(file.path(root, "spec", "series"), recursive = TRUE))
dm <- "T-14-1-3"

test_that("a shared thing changed: the check before a save looks at every report that uses it", {
  s <- .sd_study()
  p <- s$planner
  ids <- p$outputs$output_id
  code <- function(p) lapply(stats::setNames(nm = ids), function(id) {
    x <- program_code(p, id)
    x[!grepl(.gen_line, x)]
  })
  was <- code(p)
  # (every program that would be made is refused: whom the check looks at)
  looked <- function(p) {
    local_mocked_bindings(.program_code_last = function(p, id) stop("made"))
    names(.programs_refused(p, s$path))
  }
  expect_length(looked(p), 0L)
  uses <- function(p) {
    now <- code(p)
    ids[!vapply(ids, function(id) identical(now[[id]], was[[id]]), NA)]
  }
  study <- function(f) .spec_study_edit(p, f)
  changed <- list(
    set = study(function(st) {
      ps <- vapply(st$data$populations, function(x) x$id, "")
      i <- match("SAF", ps)
      st$data$populations[[i]]$label <- "Another set"
      st$data$populations[[i]]$where <- list(TRTFL = "Y")
      st
    }),
    dataset = study(function(st) {
      for (i in seq_along(st$data$datasets)) st$data$datasets[[i]]$path <- paste0("other/", basename(st$data$datasets[[i]]$path))
      st
    }),
    codelist = set_study_codelist(p, "SEX", data.frame(value = c("M", "F"), label = c("Men", "Women"))),
    setting = .spec_set_study_value(p, c("settings", "treatment"), "TRT01A"))
  for (k in names(changed)) {
    seen <- looked(changed[[k]])
    expect_identical(setdiff(uses(changed[[k]]), seen), character(), info = k)
    # (which of them a study's thing reaches is not guessed: all)
    expect_setequal(seen, ids)
  }
  expect_gt(length(uses(changed$set)), 1L)
  # the study's copy of a template
  f <- .sd_series_files(s$path)
  f <- file.path(s$path, f[grepl("[.]yml$", f)][1L])
  writeLines(c(readLines(f, encoding = "UTF-8"), "# another line"), f, useBytes = TRUE)
  expect_setequal(looked(p), ids)
})

test_that("a report refused for a shared thing alone stops the save, nothing written", {
  s <- .sd_study()
  b <- "T-14-1-1"
  mine <- s
  o <- mine$planner$spec$outputs[[dm]]
  o$note <- "mine"
  mine$planner <- .spec_set_output(mine$planner, dm, o)
  mine$planner <- .spec_set_study_value(mine$planner, c("settings", "treatment"), "TRT01A")
  real <- .program_code_last
  local_mocked_bindings(.program_code_last = function(p, id) if (identical(id, b)) stop("no program of ", id) else real(p, id))
  armed <- FALSE
  local_mocked_bindings(.save_step = function(name) armed <<- TRUE)
  before <- .save_snapshot(s$path)
  expect_error(suppressMessages(.save_study(mine, tflplanner_home(), s, hold = TRUE)), paste("no program of", b))
  expect_false(armed)
  expect_identical(.save_snapshot(s$path), before)
})

test_that("an edit of one report's rows is taken in once, that report alone bridged, the study's dates kept", {
  s <- .sd_study()
  f <- file.path(s$path, "study.yml")
  y <- readLines(f, encoding = "UTF-8")
  writeLines(sub("^created:.*$", "created: '2020-02-03'", y), f, useBytes = TRUE)
  s <- suppressMessages(open_study("SAMPLE-01"))
  # (read from its files, changed by hand: in step with the study's fields too)
  expect_identical(s$planner$spec$meta, .spec_meta(s$meta))
  mine <- s
  mine$planner <- .set_report_info(s$planner, dm, "OUTPUT_LABEL", "Another label")
  whole <- 0L
  alone <- character()
  run <- .spec_bridge_run
  local({
    local_mocked_bindings(.spec_bridge_run = function(body, meta, style, codelists, company, seed, only) {
      if (is.null(only)) whole <<- whole + 1L else alone <<- c(alone, only)
      run(body, meta, style, codelists, company, seed, only)
    })
    out <- suppressMessages(.save_study(mine, tflplanner_home(), s, hold = TRUE))
  })
  expect_identical(whole, 0L)
  # (the view's and the base's)
  expect_identical(alone, c(dm, dm))
  # the study's title: the day it was made stays
  mine <- suppressMessages(open_study("SAMPLE-01"))
  expect_match(paste(mine$planner$spec$text[[mine$planner$spec$where[[dm]]]], collapse = "\n"), "Another label")
  base <- mine
  mine$meta$title <- "Another title"
  suppressMessages(.save_study(mine, tflplanner_home(), base, hold = TRUE))
  y <- yaml::read_yaml(f)
  expect_identical(y$title, "Another title")
  expect_identical(y$created, "2020-02-03")
  # ... also in a view taken into its spec before the save (the study's own rows edited)
  p <- suppressMessages(open_study("SAMPLE-01"))$planner
  p$sheets$tokens <- rbind(p$sheets$tokens, .normalize_sheet(data.frame(name = "MYWORD", value = "Another"), "tokens"))
  p <- .spec_in_step(p)
  expect_identical(p$spec$study$study$tokens$MYWORD, "Another")
  expect_identical(p$spec$study$study$created, "2020-02-03")
})

test_that("a save that writes the study's copy of its series records its programs with the copy as written", {
  s <- .sd_study()
  mine <- s
  f <- .sd_series_files(s$path)
  f <- f[grepl("[.]yml$", f)][1L]
  mine$planner$spec$text[[f]] <- c(readLines(file.path(s$path, f), encoding = "UTF-8"), "# another line")
  out <- suppressMessages(.save_study(mine, tflplanner_home(), s, hold = TRUE))
  expect_true("# another line" %in% readLines(file.path(s$path, f)))
  d <- .program_defs(file.path(s$path, study_layout()[["programs_tfl"]]))
  for (id in out$planner$outputs$output_id) {
    expect_identical(d$definition[d$program == report_info(out$planner, id)$program], .program_def_md5(out$planner, id))
  }
})

test_that("the ARD definition kept for the next save is that of its rows, and says its warnings again", {
  s <- .sd_study()
  a <- s$planner$ard
  n <- 0L
  real <- .ard_spec
  local_mocked_bindings(.ard_spec = function(x) {
    n <<- n + 1L
    warning("an argument it does not have")
    real(x)
  })
  a$analyses$label <- "first"
  expect_warning(one <- .ard_spec_last(a, say = TRUE), "does not have")
  expect_warning(two <- .ard_spec_last(a, say = TRUE), "does not have")
  expect_no_warning(.ard_spec_last(a))
  expect_identical(n, 1L)
  expect_identical(one, two)
  # (other rows: read again)
  a$analyses$label <- "second"
  expect_warning(three <- .ard_spec_last(a, say = TRUE), "does not have")
  expect_identical(n, 2L)
  expect_identical(unique(three$analyses$label), "second")
})
