# A study-wide page edit writes the `page:` block of a style definition in
# the study's copy of a series (PR-3b: no study page layer), R/style_page.R:
# .style_page_set(), .style_page_get(), and the planner's `style_edits`
# written by the study's save (.style_save_edits()).  Fictional names only.

# a study folder with tflspec_v1's summary template copied: its chain
# (page_standard, style_table) comes with it
sp_study <- function(root) {
  st <- file.path(root, "STUDY-P")
  dir.create(st)
  writeLines(c("spec_version: 3", "study_id: STUDY-P"), file.path(st, "study.yml"))
  invisible(tfl_copy_templates(st, "tflspec_v1/t_summary"))
  st
}
sp_file <- function(st, style) {
  file.path(st, "spec", "series", "tflspec_v1", "templates", paste0(style, ".yml"))
}
sp_skip <- function(st) {
  testthat::skip_if(!file.exists(sp_file(st, "page_standard")),
                    "this tflspec's t_summary extends no page_standard style")
}
sp_page <- list(header = list(first = list(list(left = "ACME Pharma", right = "Page {PAGE} of {TOTAL_PAGES}"))),
                rtf_page = list(margin_left_in = 0.75, margin_right_in = 0.75))

test_that(".style_page_set() writes the copied style's page:, keeping its comments and other keys", {
  root <- tempfile("stp")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- sp_study(root)
  sp_skip(st)
  f <- sp_file(st, "page_standard")
  before <- readLines(f, encoding = "UTF-8")
  yb <- yaml::yaml.load(paste(before, collapse = "\n"))
  out <- .style_page_set(st, "tflspec_v1", "page_standard", sp_page)
  expect_identical(out, normalizePath(f, winslash = "/"))
  y <- yaml::read_yaml(f)
  expect_identical(y$page$rtf_page, list(margin_left_in = 0.75, margin_right_in = 0.75))
  expect_identical(y$page$header$first[[1L]]$left, "ACME Pharma")
  # (the other keys as they were, in their order; the comments kept)
  expect_identical(names(y), names(yb))
  keep <- setdiff(names(yb), "page")
  expect_identical(y[keep], yb[keep])
  expect_identical(grep("^#", readLines(f), value = TRUE), grep("^#", before, value = TRUE))
  # the file's own page, read back
  expect_identical(.style_page_get(st, "tflspec_v1", "page_standard"), sp_page)
  # (tflspec still reads the definition and the one that extends it)
  rd <- get0(".tpl_def", envir = asNamespace("tflspec"), mode = "function", inherits = FALSE)
  if (is.function(rd)) {
    expect_no_error(rd("tflspec_v1/page_standard+style_table", st))
  }
})

test_that("a page: block between other keys is replaced in place; NULL removes it; none yet is added at the end", {
  root <- tempfile("stp")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- sp_study(root)
  sp_skip(st)
  f <- sp_file(st, "style_table")
  writeLines(c("# a comment", "name: style_table", "label: Standard table", "page:",
               "  rtf_page: {margin_left_in: 1}", "  # the block's own comment goes with it", "",
               "# the parent", "extends: page_standard"), f)
  .style_page_set(st, "tflspec_v1", "style_table", list(rtf_page = list(margin_left_in = 0.5)))
  expect_identical(readLines(f),
                   c("# a comment", "name: style_table", "label: Standard table", "page:",
                     "  rtf_page:", "    margin_left_in: 0.5", "", "# the parent", "extends: page_standard"))
  # NULL, or an empty list: the block goes, the rest stays
  .style_page_set(st, "tflspec_v1", "style_table", NULL)
  expect_identical(readLines(f), c("# a comment", "name: style_table", "label: Standard table",
                                   "", "# the parent", "extends: page_standard"))
  expect_null(.style_page_get(st, "tflspec_v1", "style_table"))
  .style_page_set(st, "tflspec_v1", "style_table", list())
  expect_false(any(grepl("^page:", readLines(f))))
  # no page: yet -- added at the end
  .style_page_set(st, "tflspec_v1", "style_table", list(rtf_page = list(margin_top_in = 1)))
  x <- readLines(f)
  expect_identical(x[seq_len(6L)], c("# a comment", "name: style_table", "label: Standard table",
                                     "", "# the parent", "extends: page_standard"))
  expect_identical(x[-seq_len(6L)], c("page:", "  rtf_page:", "    margin_top_in: 1.0"))
  expect_identical(.style_page_get(st, "tflspec_v1", "style_table"), list(rtf_page = list(margin_top_in = 1)))
})

test_that(".style_page_set() keeps the file's CRLF line ends", {
  root <- tempfile("stp")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- sp_study(root)
  sp_skip(st)
  f <- sp_file(st, "page_standard")
  x <- readLines(f, encoding = "UTF-8")
  con <- file(f, open = "wb")
  writeLines(x, con, sep = "\r\n", useBytes = TRUE)
  close(con)
  .style_page_set(st, "tflspec_v1", "page_standard", sp_page)
  b <- readBin(f, "raw", file.size(f))
  expect_true(sum(b == as.raw(10L)) > 1L)
  expect_identical(sum(b == as.raw(13L)), sum(b == as.raw(10L)))
  expect_identical(.style_page_get(st, "tflspec_v1", "page_standard"), sp_page)
  # and LF stays LF
  con <- file(f, open = "wb")
  writeLines(x, con, sep = "\n", useBytes = TRUE)
  close(con)
  .style_page_set(st, "tflspec_v1", "page_standard", sp_page)
  expect_false(any(readBin(f, "raw", file.size(f)) == as.raw(13L)))
})

test_that("a text that reads as another type or as a tag stays a text; true stays true; a tag stays a tag", {
  root <- tempfile("stp")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- sp_study(root)
  sp_skip(st)
  f <- sp_file(st, "page_standard")
  page <- list(rtf_tables = list(auto_section = TRUE),
               header = list(first = list(list(left = "!unset", center = "yes", right = "~"))))
  .style_page_set(st, "tflspec_v1", "page_standard", page)
  y <- yaml::read_yaml(f)
  expect_identical(y$page$header$first[[1L]], list(left = "!unset", center = "yes", right = "~"))
  # (true, not yes: tflspec reads a yes as the text "yes")
  expect_true(any(grepl("^ +auto_section: true$", readLines(f))))
  got <- .style_page_get(st, "tflspec_v1", "page_standard")
  expect_identical(got, page)
  expect_null(attr(got$header$first[[1L]]$left, "tag"))
  # a tag as the reader keeps it (the attribute "tag") is written as the tag
  .style_page_set(st, "tflspec_v1", "page_standard",
                  list(header = list(first = list(list(right = structure("", tag = "!unset"))))))
  expect_true(any(grepl("right: !unset", readLines(f), fixed = TRUE)))
  expect_identical(attr(.style_page_get(st, "tflspec_v1", "page_standard")$header$first[[1L]]$right, "tag"),
                   "!unset")
})

test_that("a style or a series the study has not copied stops with the copy to make first", {
  root <- tempfile("stp")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- sp_study(root)
  sp_skip(st)
  expect_false(file.exists(sp_file(st, "page_small")))
  expect_error(.style_page_set(st, "tflspec_v1", "page_small", sp_page),
               "the style tflspec_v1/page_small is not copied into the study")
  expect_error(.style_page_set(st, "tflspec_v1", "page_small", sp_page),
               paste0("tfl_copy_templates(\"", normalizePath(st, winslash = "/"), "\", \"tflspec_v1/page_small\")"),
               fixed = TRUE)
  expect_error(.style_page_set(st, "acme_v9", "page_standard", sp_page), "series acme_v9 is not copied")
  expect_null(.style_page_get(st, "tflspec_v1", "page_small"))
  # (names and the page checked)
  expect_error(.style_page_set(st, "tflspec_v1", "Standard", sp_page), "not a style name")
  expect_error(.style_page_set(st, "tflspec_v1", "page_standard", list(1)), "named list")
  expect_error(.style_page_set(file.path(root, "none"), "tflspec_v1", "page_standard", sp_page), "no study folder")
})

test_that(".style_save_edits() writes each draft and lists its file", {
  root <- tempfile("stp")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- sp_study(root)
  sp_skip(st)
  files <- .style_save_edits(st, list(`tflspec_v1/page_standard` = sp_page))
  expect_identical(names(files), c("file", "status"))
  expect_identical(files$status, "written")
  expect_true(endsWith(files$file, file.path("tflspec_v1", "templates", "page_standard.yml")))
  expect_identical(.style_page_get(st, "tflspec_v1", "page_standard"), sp_page)
  expect_identical(nrow(.style_save_edits(st, list())), 0L)
  # (the comments tflspec ships in the block go without a word)
  expect_length(.take_save_notes(st), 0L)
  # one typed there by hand: the file with it is kept, and said
  f <- .style_page_file(st, "tflspec_v1", "page_standard")
  x <- append(readLines(f), "  # agreed with QA", grep("^page:", readLines(f)))
  writeLines(x, f)
  .style_save_edits(st, list(`tflspec_v1/page_standard` = sp_page))
  k <- list.files(file.path(st, "spec", ".backup"), "^page_standard", recursive = TRUE, full.names = TRUE)
  expect_length(k, 1L)
  expect_identical(readLines(k), x)
  expect_length(.take_save_notes(st), 1L)
  expect_error(.style_save_edits(st, list(page_standard = sp_page)), "<series>/<name>")
})

# ---- the study's save (as test-series-one-save.R does for series_edits)

sp_saved_study <- function(env = parent.frame()) {
  ok <- tryCatch(.series_available() && is.data.frame(tflspec::tfl_series_list()),
                 error = function(e) FALSE)
  testthat::skip_if(!isTRUE(ok), "this tflspec has no template series")
  home <- local_home(env)
  s <- suppressMessages(sample_study_copy(home))
  invisible(tfl_copy_templates(s$path, "tflspec_v1/t_summary"))
  sp_skip(s$path)
  s
}

test_that("the study's save writes the Page tab's style_edits into the copy, and keeps none in the planner", {
  skip_on_cran()
  s <- sp_saved_study()
  s$planner$style_edits <- list(`tflspec_v1/page_standard` = sp_page)
  out <- suppressMessages(save_study(s))
  expect_null(out$planner$style_edits)
  expect_identical(.style_page_get(s$path, "tflspec_v1", "page_standard"), sp_page)
  expect_true(any(endsWith(out$files$file, file.path("tflspec_v1", "templates", "page_standard.yml"))))
  # the state saved has none either: the study opens with no unsaved page
  expect_null(open_study(s$meta$study_id)$planner$style_edits)
})

test_that("a save that stops writes no style page either", {
  skip_on_cran()
  s <- sp_saved_study()
  f <- sp_file(s$path, "page_standard")
  before <- tools::md5sum(f)
  s$planner$style_edits <- list(`tflspec_v1/page_standard` = sp_page)
  testthat::with_mocked_bindings(
    expect_error(suppressMessages(save_study(s)), "no program"),
    .save_ard = function(...) stop("no program", call. = FALSE))
  expect_identical(tools::md5sum(f), before)
})
