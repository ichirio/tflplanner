# A save of the study writes back every block of spec/defaults.yml it read:
# the blocks it does not edit as they were, in their order (#794).  Since
# PR-3b the file takes the whole study's codelists, adam_meta, figure_style
# and ard_statistics only (a key it does not take stops the study's read),
# and tflspec writes none of it: the study's page and content defaults are
# its copy of its series.

skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

# The sample study, its spec/defaults.yml given a style block (figure_style:)
# beside its codelists: and adam_meta: blocks.  Returns the study, its home
# and the defaults.yml path.
keep_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  f <- file.path(s$path, "spec", "defaults.yml")
  lines <- readLines(f, encoding = "UTF-8", warn = FALSE)
  extra <- c("figure_style:", "  base_size: 10", "  palette: [grey20, grey60]")
  cl <- grep("^codelists:", lines)[1L]
  # (the comment lines above codelists: stay with it)
  while (cl > 1L && grepl("^#", lines[cl - 1L])) cl <- cl - 1L
  writeLines(append(lines, extra, after = cl - 1L), f, useBytes = TRUE)
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  list(study = s, home = home, file = f)
}

top_keys <- function(f) {
  l <- readLines(f, encoding = "UTF-8", warn = FALSE)
  sub(":.*$", "", grep("^[A-Za-z_][A-Za-z0-9_]*:", l, value = TRUE))
}

test_that("a save of one edited field of the study defaults keeps every other block (#794)", {
  skip_on_cran()
  k <- keep_sample()
  before <- yaml::read_yaml(k$file)
  keys_before <- top_keys(k$file)
  expect_true(all(c("codelists", "adam_meta", "figure_style") %in% names(before)))
  # (the study's rounding is spec/options.yml's, not a block of this file)
  expect_false("force" %in% names(before))
  # (the study read: its figure style as the file says it)
  expect_equal(k$study$planner$spec$study$figure_style$base_size, 10)
  # one field edited: the study's rounding (spec/options.yml `rounding:`, canon 12-01)
  s <- k$study
  opt <- file.path(s$path, "spec", "options.yml")
  opt_before <- yaml::read_yaml(opt)
  s$planner <- .spec_set_rounding(s$planner, "r")
  s <- suppressMessages(save_study(s, home = k$home))
  after <- yaml::read_yaml(k$file)
  # every block, in its order
  expect_identical(top_keys(k$file), keys_before)
  # every block of defaults.yml: as it was (the rounding is not its)
  expect_identical(names(after), names(before))
  for (b in names(before)) {
    expect_identical(after[[b]], before[[b]], label = b)
  }
  # the edited file: options.yml, only the rounding changed
  expect_identical(opt_before$rounding, "sas")
  opt_after <- yaml::read_yaml(opt)
  expect_identical(opt_after$rounding, "r")
  expect_identical(opt_after[names(opt_after) != "rounding"], opt_before[names(opt_before) != "rounding"])
})

test_that("the study's defaults.yml is no file a writer makes again: an edit's sync keeps its text (#794)", {
  skip_on_cran()
  k <- keep_sample()
  p <- .spec_ensure(k$study$planner)
  rel <- file.path("spec", "defaults.yml")
  # (tflspec writes no defaults.yml since PR-3b)
  expect_error(.study_part_lines(p$spec$study, "defaults"), "defaults.yml")
  # an edit of a report taken into the spec: the file's text as it was
  d <- sheet_rows(p, "tables", "T-14-1-1")
  d$output_id <- NULL
  d$note <- "an edit"
  q <- .spec_sync(set_sheet_rows(p, "tables", "T-14-1-1", d), p$spec$meta)
  expect_identical(attr(q, "changed"), "spec/outputs/T-14-1-1.yml")
  expect_identical(q$spec$text[[rel]], readLines(k$file, encoding = "UTF-8", warn = FALSE))
})

test_that("options.yml: the rounding is the sheets'; the tokens and `options:` are the spec's (PR-3a)", {
  spec <- list(rounding = "sas", tokens = list(SPONSOR = "Example Pharma"),
               options = list(tflspec.example_option = TRUE))
  x <- .options_kept(list(rounding = "r"), spec)
  expect_identical(x$rounding, "r")
  expect_identical(x$tokens, spec$tokens)
  expect_identical(x$options, spec$options)
  # (the sheets give no rounding: the spec's other keys still)
  y <- .options_kept(list(rounding = NULL), spec)
  expect_identical(names(y), c("tokens", "options"))
  expect_null(.options_kept(list(rounding = NULL), list()))
  expect_null(.options_kept(NULL, NULL))
})
