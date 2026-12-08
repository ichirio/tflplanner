# The new-report dialog picks one template or several (canon 12-08: a
# report's `template: name:` lists templates whose steps do not overlap,
# applied in the order written; an overlap is an error naming both).

pick_study <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  file.copy(system.file("sample", "SAMPLE-01", package = "tflplanner"), root, recursive = TRUE)
  file.path(root, "SAMPLE-01")
}

test_that("several names are one name as tflspec keeps it, and back, in the order picked", {
  two <- c("tflspec_v1/standard_letter", "tflspec_v1/standard_table_style")
  expect_identical(.tpl_join(two), "tflspec_v1/standard_letter+standard_table_style")
  expect_identical(.tpl_name_parts(.tpl_join(two)), two)
  expect_identical(.tpl_name_parts(.tpl_join(rev(two))), rev(two))
  expect_identical(.tpl_join("tflspec_v1/tflspec_summary"), "tflspec_v1/tflspec_summary")
  expect_identical(.tpl_name_parts("tflspec_v1/tflspec_summary"), "tflspec_v1/tflspec_summary")
  expect_identical(.tpl_name_shown(.tpl_join(two)), "tflspec_v1/standard_letter + tflspec_v1/standard_table_style")
  expect_error(.tpl_join(c("tflspec_v1/standard_letter", "other_v1/standard_table_style")), "one series")
})

test_that("the picked templates go together only when their steps do not overlap: tflspec's error", {
  sd <- pick_study()
  expect_null(.tpl_pick_problem("tflspec_v1/tflspec_summary", sd))
  expect_null(.tpl_pick_problem(c("tflspec_v1/standard_letter", "tflspec_v1/standard_table_style"), sd))
  # (a layout brings its page already: a page style beside it overlaps)
  msg <- .tpl_pick_problem(c("tflspec_v1/tflspec_summary", "tflspec_v1/small_letter"), sd)
  expect_match(msg, "the report names tflspec_summary and small_letter, and both set the page step", fixed = TRUE)
  msg <- .tpl_pick_problem(c("tflspec_v1/standard_letter", "tflspec_v1/small_letter"), sd)
  expect_match(msg, "standard_letter and small_letter", fixed = TRUE)
  expect_match(.tpl_pick_problem(c("tflspec_v1/standard_letter", "tflspec_v1/standard_letter"), sd),
               "once", fixed = TRUE)
})

test_that("a study holds several templates when it holds a copy of each", {
  sd <- pick_study()
  expect_true(.tpl_is_copied(sd, "tflspec_v1/standard_letter+standard_table_style"))
  expect_false(.tpl_is_copied(sd, "tflspec_v1/standard_letter+no_such_style"))
  expect_length(.tpl_copy_files(sd, "tflspec_v1/standard_letter+standard_table_style"), 2L)
})

test_that("the dialog's list: the templates, then the styles; a page style for every kind", {
  sd <- pick_study()
  tb <- .tpl_list("table", sd, styles = TRUE)
  fg <- .tpl_list("figure", sd, styles = TRUE)
  expect_true(all(c("tflspec_v1/standard_letter", "tflspec_v1/standard_table_style") %in% tb$name))
  expect_true("tflspec_v1/small_a4" %in% fg$name)
  expect_true("tflspec_v1/standard_figure_style" %in% fg$name)
  expect_false("tflspec_v1/standard_figure_style" %in% tb$name)
  expect_false("tflspec_v1/standard_table_style" %in% fg$name)
  # (templates first)
  expect_identical(tb$style, sort(tb$style))
  expect_true("tflspec_v1/tflspec_summary" %in% tb$name[!tb$style])
  # (without styles, as before: no style)
  expect_false(any(.tpl_list("table", sd)$name %in% tb$name[tb$style]))
  g <- c("Templates", "Page styles", "Content styles")
  ch <- .tpl_pick_choices(tb, function(n) n, g)
  expect_identical(names(ch), g)
  expect_identical(unname(unlist(ch$Templates)), tb$name[!tb$style])
  # (a page style: the page step only; a content style: content or figure_style)
  expect_true(all(c("tflspec_v1/standard_letter", "tflspec_v1/small_letter") %in% unlist(ch[["Page styles"]])))
  expect_true("tflspec_v1/standard_table_style" %in% unlist(ch[["Content styles"]]))
  expect_false("tflspec_v1/standard_table_style" %in% unlist(ch[["Page styles"]]))
  chf <- .tpl_pick_choices(fg, function(n) n, g)
  expect_true("tflspec_v1/standard_figure_style" %in% unlist(chf[["Content styles"]]))
  one <- .tpl_pick_choices(tb[tb$style, ][1L, ], function(n) n, g)
  expect_length(one, 1L)
  expect_true(is.list(one[[1L]]))
})

test_that("the list knows the steps a template sets, its parents' too (a page style: page only)", {
  sd <- pick_study()
  tb <- .tpl_list("table", sd, styles = TRUE)
  fg <- .tpl_list("figure", sd, styles = TRUE)
  st <- function(x, n) x$steps[match(n, x$name)]
  expect_identical(st(tb, "tflspec_v1/standard_letter"), "page")
  expect_identical(st(tb, "tflspec_v1/standard_table_style"), "content")
  expect_identical(st(fg, "tflspec_v1/standard_figure_style"), "figure_style")
  expect_identical(st(tb, "tflspec_v1/tflspec_summary"), "data,analysis,content,page")
})

test_that("the report head names its templates in order, each with its layout (spec 2-4-5)", {
  sd <- pick_study()
  tpl <- file.path(sd, "spec", "series", "tflspec_v1", "templates")
  writeLines(c("name: demog", "label: Demographics", "extends: tflspec_summary"), file.path(tpl, "demog.yml"))
  tr <- function(x) x
  expect_identical(.tpl_head_text("tflspec_v1/demog", sd, tr),
                   "Report template: demog (layout: tflspec_v1/tflspec_summary)")
  # (a page style or a look is no layout)
  expect_identical(.tpl_head_text("tflspec_v1/tflspec_summary", sd, tr), "Report template: tflspec_summary")
  expect_identical(.tpl_head_text("tflspec_v1/standard_letter+standard_table_style", sd, tr),
                   "Report template: standard_letter + standard_table_style")
})

test_that("a report on several templates written by the dialog's way reads back as the list", {
  sd <- pick_study()
  o <- tflspec::tfl_output("T-9", "table", template = list(name = .tpl_join(
    c("tflspec_v1/standard_letter", "tflspec_v1/standard_table_style"))))
  f <- file.path(sd, "spec", "outputs", "T-9.yml")
  tflspec::tfl_write_output(o, f)
  expect_true(any(readLines(f) == "  name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]"))
  expect_true(.tpl_names_style(tflspec::tfl_read_output(f)$template$name, sd))
})
