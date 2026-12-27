# The programs written from the YAML spec's items (#411, step B2)

yaml_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))
}

test_that("the programs from the spec's items are the bridged view's programs", {
  skip_on_cran()
  s <- yaml_sample()
  p <- s$planner
  expect_false(is.null(.code_spec(p)))
  expect_null(attr(.code_spec(p), "bridged"))
  # one report, one program by either path (option B): the same view taken
  # as ahead of its spec is bridged into a temporary study with the study's
  # copy of its series.  (A planner with no spec writes from the sheets,
  # which hold the reports' rows only -- no study look, tflspec#1078 -- so
  # its programs are no longer the spec's: not compared.)
  ahead <- p
  ahead$spec$base <- NULL
  expect_false(is.null(attr(.code_spec(ahead), "bridged")))
  d <- as.Date("2026-01-01")
  ids <- c("T-14-1-1", "T-14-2-1", "T-14-2-2", "L-16-2-7", "F-14-2-1")
  # (each planner's programs together: the bridge is kept for its planner)
  spec_code <- lapply(ids, function(id) program_code(p, id, date = d))
  view_code <- lapply(ids, function(id) program_code(ahead, id, date = d))
  for (k in seq_along(ids)) expect_identical(spec_code[[k]], view_code[[k]], info = ids[k])
  # (the study's setup's page section: the study's header, its copy of its
  # series' standard page, and the study's fields, their STUDY_* tokens
  # study.yml's)
  sheets <- .planner_body(p)
  ss <- function(x) {
    i <- .study_setup_inputs(x)
    code <- study_setup_code(list(study_id = "X"), date = d, study = i$study, ard = i$ard,
                             setup = i$setup)
    code[seq(grep("^# ==== page:", code), length(code))]
  }
  sp <- ss(p)
  fld <- grep("^    STUDY_[A-Z_]+ = ", sp)
  # (the fields the sample gives: not every field has a value)
  expect_true(length(fld) > 0L)
  expect_true(all(sub("^    (STUDY_[A-Z_]+) = .*$", "\\1", sp[fld]) %in% .study_field_tokens()))
  # (an options() call holds them; the page style's font is its own call)
  o <- grep("^options\\($", sp)
  expect_true(length(o) >= 1L)
  expect_true(any(grepl('rtfreporter.font = "Courier New"', sp, fixed = TRUE)))
  expect_true(any(startsWith(sp, "header_page_standard <- rtf_header(")))
  # (a planner of the sheets alone: none of the fields)
  expect_false(any(grepl("^    STUDY_[A-Z_]+ = ", ss(sheets))))
})

test_that("a table's program writes what only its file holds", {
  skip_on_cran()
  s <- yaml_sample()
  id <- "T-14-1-1"
  o <- s$planner$spec$outputs[[id]]
  k <- which(vapply(o$content, function(it) identical(it$fn, "table_plan"), NA))
  o$content[[k]]$args$kept_arg <- "kept"
  p <- .spec_set_output(s$planner, id, o)
  code <- program_code(p, id)
  expect_true(any(grepl("kept_arg = \"kept\"", code, fixed = TRUE)))
  expect_false(any(grepl("(study default)", code, fixed = TRUE)))
  # the sheets keep it whole too (an item they cannot say, tflspec #692), and
  # it still reaches the program
  expect_true(any(grepl("kept_arg = \"kept\"", program_code(.planner_body(p), id),
                        fixed = TRUE)))
})

test_that("a report's analysis set is its token when its tokens: say none", {
  skip_on_cran()
  s <- yaml_sample()
  id <- "T-14-1-1"
  o <- s$planner$spec$outputs[[id]]
  o$tokens$OUTPUT_POPULATION <- NULL
  p <- .spec_set_output(s$planner, id, o)
  code <- program_code(p, id)
  expect_true(any(grepl("OUTPUT_POPULATION = \"Safety Analysis Set\"", code, fixed = TRUE)))
  # (not written into the report)
  expect_null(p$spec$outputs[[id]]$tokens$OUTPUT_POPULATION)
})

test_that("a study layer that gives the analysis set's token: the planner adds none", {
  skip_on_cran()
  s <- yaml_sample()
  id <- "T-14-1-1"
  o <- s$planner$spec$outputs[[id]]
  o$tokens$OUTPUT_POPULATION <- NULL
  p <- .spec_set_output(s$planner, id, o)
  st <- .code_spec(p)$study
  # (each layer read off the study spec, as tflspec merges them)
  for (layer in c("study", "options", "series")) {
    st2 <- st
    tk <- list(OUTPUT_POPULATION = "From the study")
    if (layer == "series") st2$series_tokens <- tk else st2[[layer]]$tokens <- tk
    expect_true("OUTPUT_POPULATION" %in% .tokens_said(o, st2), info = layer)
  }
  expect_false("OUTPUT_POPULATION" %in% .tokens_said(o, st))
  # (the report's own `tokens:` too)
  expect_true("OUTPUT_SECTION" %in% .tokens_said(list(tokens = list(OUTPUT_SECTION = "14")), list()))
})

test_that("a view with edits not yet in the spec is written from the spec the bridge writes of it", {
  skip_on_cran()
  s <- yaml_sample()
  id <- "T-14-1-1"
  p <- set_sheet_rows(s$planner, "footnotes", id,
                      data.frame(line = "1", left = "An edited footnote."))
  # (bridged -- that report alone, #1203 G1 -- not the planner's own spec: PR-3b)
  sp <- .code_spec(p)
  expect_false(is.null(sp))
  expect_false(identical(sp, p$spec))
  expect_true(any(grepl("An edited footnote.", unlist(sp$text), fixed = TRUE)))
  code <- program_code(p, id)
  expect_true(any(grepl("An edited footnote.", code, fixed = TRUE)))
  # (the same program once the spec takes the edit in, as a save does: one
  # report, one program by either path)
  q <- .spec_sync(p, p$spec$meta)
  expect_identical(code, program_code(q, id))
})

test_that("a report's token given as '' keeps its program when another report's edit bridges the study (Codex H1, spec-v3 review)", {
  skip_on_cran()
  s <- yaml_sample()
  # T-14-2-1 gives CUTOFF as '' and prints it in its footer
  f <- file.path(s$path, "spec", "outputs", "T-14-2-1.yml")
  o <- tflspec::tfl_read_output(f)
  o$tokens <- list(CUTOFF = "")
  o$page$footer <- list(`1` = list(left = "Cut-off {CUTOFF}"))
  tflspec::tfl_write_output(o, f)
  p <- open_study(basename(s$path))$planner
  expect_false(any(grepl("has no value", program_code(p, "T-14-2-1"), fixed = TRUE)))
  # an unsaved edit on T-14-1-1: bridged through the sheets (that report
  # alone, #1203 G1), the other reports as their files say them
  p <- set_sheet_rows(p, "footnotes", "T-14-1-1", data.frame(line = "1", left = "An edited footnote."))
  expect_false(identical(.code_spec(p), p$spec))
  code <- program_code(p, "T-14-2-1")
  expect_false(any(grepl("has no value", code, fixed = TRUE)))
  expect_false(any(grepl("does not hold", code, fixed = TRUE)))
})
