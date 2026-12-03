# A save of the study defaults writes back every block of spec/defaults.yml it
# read: the blocks the screen does not edit as they were, in their order; only
# the edited block changes; a key nobody knows is kept (#794)

skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

# The sample study, its spec/defaults.yml given a style block (figure_style:),
# an options: block and a block nobody knows, beside its codelists:,
# adam_meta: and styles: blocks.  Returns the study, its home and the
# defaults.yml path.
keep_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  f <- file.path(s$path, "spec", "defaults.yml")
  lines <- readLines(f, encoding = "UTF-8", warn = FALSE)
  extra <- c("figure_style:", "  base_size: 10", "  palette: [grey20, grey60]",
             "options:", "  digits: 2",
             "fictional_unknown_block:", "  note: kept as it is",
             "  items: [1, 2, 3]")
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
  expect_true(all(c("content", "page", "codelists", "adam_meta", "styles", "figure_style",
                    "options", "fictional_unknown_block") %in% names(before)))
  # (the study's rounding is spec/options.yml's, not a block of this file)
  expect_false("force" %in% names(before))
  # (the study's page, `page: defaults:`, and a key the read stops on)
  expect_true("fictional_unknown_block" %in% attr(k$study$planner$spec$study, "defaults_stopped"))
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

test_that("a write of the study defaults with nothing edited gives the same blocks back (#794)", {
  skip_on_cran()
  k <- keep_sample()
  before <- yaml::read_yaml(k$file)
  p <- .spec_ensure(k$study$planner)
  rel <- file.path("spec", "defaults.yml")
  q <- .spec_set_study_part(p, "defaults")
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  writeLines(q$spec$text[[rel]], f, useBytes = TRUE)
  expect_identical(yaml::read_yaml(f), before)
  expect_identical(top_keys(f), top_keys(k$file))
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
