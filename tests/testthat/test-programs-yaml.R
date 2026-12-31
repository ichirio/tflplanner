# The programs written from the YAML spec's items (#411, step B2)

yaml_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))
}

test_that("the study's setup says the study's page and fields", {
  skip_on_cran()
  s <- yaml_sample()
  p <- s$planner
  expect_false(is.null(.code_spec(p)))
  d <- as.Date("2026-01-01")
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
