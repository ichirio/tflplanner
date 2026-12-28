# The add-report dialog's template list as a tree (spec 2-4-7-1, 2-4-7-1-1,
# 2-4-7-1-2): .tpl_tree() on rows made here, and on the installed series

tree_rows <- function(...) {
  r <- list(...)
  out <- data.frame(name = vapply(r, `[[`, "", "name"), label = "",
                    style = vapply(r, function(x) x$style %||% NA_character_, ""))
  out$kinds <- I(lapply(r, function(x) x$kinds %||% character()))
  out$parents <- I(lapply(r, function(x) x$parents %||% character()))
  out
}

test_that("2-4-7-1: the list is the kind, then page and look; a content style of its kind only, none chosen", {
  rows <- tree_rows(
    list(name = "s/page_standard", style = "page"),
    list(name = "s/style_table", style = "content", kinds = "table"),
    list(name = "s/style_figure", style = "content", kinds = "figure"),
    list(name = "s/t_summary", kinds = "table"),
    list(name = "s/f_km", kinds = "figure"))
  tb <- .tpl_tree("table", rows)
  expect_identical(tb$group, c("table", "page_look", "page_look"))
  expect_identical(tb$name, c("s/t_summary", "s/page_standard", "s/style_table"))
  # (a style is picked as a template is, 2-4-7)
  expect_identical(tb$selectable, c(TRUE, TRUE, TRUE))
  fg <- .tpl_tree("figure", rows)
  expect_identical(fg$name, c("s/f_km", "s/page_standard", "s/style_figure"))
})

test_that("2-4-7-1-1: a kind's templates as the tree of what each extends; a kind in each of its headings; none under Other", {
  rows <- tree_rows(
    list(name = "s/t_summary", kinds = "table"),
    list(name = "s/t_ds_1", kinds = "table", parents = "s/t_summary"),
    list(name = "s/t_dm_1", kinds = "table", parents = "s/t_summary"),
    list(name = "s/t_dm_1_sub", parents = "s/t_dm_1"),
    list(name = "s/t_both", kinds = c("table", "listing")),
    list(name = "s/odd"))
  tb <- .tpl_tree("table", rows)
  expect_identical(tb$name, c("s/t_both", "s/t_summary", "s/t_dm_1", "s/t_dm_1_sub", "s/t_ds_1", "s/odd"))
  expect_identical(tb$depth, c(0L, 0L, 1L, 2L, 1L, 0L))
  expect_identical(tb$path[[4L]], "t_summary > t_dm_1 > t_dm_1_sub")
  expect_identical(tb$group, c(rep("table", 5L), "other"))
  expect_identical(.tpl_tree("listing", rows)$name, c("s/t_both", "s/odd"))
})

test_that("2-4-7-1, 2-4-7-1-3: the styles at the bottom, below Other; each heading's lines in name order too", {
  rows <- tree_rows(
    list(name = "s/page_standard", style = "page"),
    list(name = "s/t_summary", kinds = "table"),
    list(name = "s/t_dm_1", kinds = "table", parents = "s/t_summary"),
    list(name = "s/a_first", kinds = "table"),
    list(name = "s/odd"))
  tb <- .tpl_tree("table", rows)
  expect_identical(tb$group, c("table", "table", "table", "other", "page_look"))
  expect_identical(tb$name, c("s/a_first", "s/t_summary", "s/t_dm_1", "s/odd", "s/page_standard"))
  # (name order: a_first, t_dm_1, t_summary -- the child before its parent)
  t1 <- tb[tb$group == "table", ]
  expect_identical(t1$name[order(t1$by_name)], c("s/a_first", "s/t_dm_1", "s/t_summary"))
  expect_identical(tb$by_name[tb$group != "table"], c(1L, 1L))
})

test_that("2-4-7-1-2: two processing parents, a parent not found, parents that go round: shown and marked", {
  rows <- tree_rows(
    list(name = "s/a", kinds = "table"),
    list(name = "s/b", kinds = "table"),
    list(name = "s/two", kinds = "table", parents = c("s/b", "s/a")),
    list(name = "s/lost", kinds = "table", parents = "s/gone"),
    list(name = "s/x", kinds = "table", parents = "s/y"),
    list(name = "s/y", kinds = "table", parents = "s/x"))
  tb <- .tpl_tree("table", rows)
  w <- stats::setNames(tb$warn, tb$name)
  expect_identical(unname(w[c("s/two", "s/lost", "s/x", "s/y")]), c("parents", "missing", "cycle", "cycle"))
  # (the parent not found is named)
  expect_identical(tb$parent[tb$name == "s/lost"], "gone")
  expect_true(all(is.na(w[c("s/a", "s/b")])))
  # (under the first parent; at the top when none is found)
  expect_identical(tb$path[tb$name == "s/two"], "b > two")
  expect_identical(tb$depth[tb$name %in% c("s/lost", "s/x", "s/y")], c(0L, 0L, 0L))
})

test_that("2-4-7-1: the installed series' list -- its styles under page and look, its templates by what they extend", {
  skip_if(!nrow(.tpl_series_templates()), "no series")
  rows <- .tpl_tree_rows()
  tb <- .tpl_tree("table", rows)
  look <- tb[tb$group == "page_look", ]
  expect_gt(nrow(look), 0L)
  expect_true(all(look$selectable))
  # (a page style is no table template)
  expect_false(any(tb$name[tb$group == "table"] %in% look$name))
  expect_true(all(tb$selectable[tb$group == "table"]))
})

test_that("the list opens with the kind's usual template, never a sample", {
  expect_identical(.tpl_tree_first(c("s/sample_dm_fn", "s/t_event", "s/t_summary"), "table"), "s/t_summary")
  expect_identical(.tpl_tree_first(c("s/sample_dm_fn", "s/t_event"), "table"), "s/t_event")
  expect_identical(.tpl_tree_first("s/sample_dm_fn", "table"), "s/sample_dm_fn")
  expect_identical(.tpl_tree_first(character(), "table"), "")
})

test_that("2-4-7-1-4: the lines show the names without their series; the value is the series' name", {
  rows <- tree_rows(
    list(name = "s/t_summary", kinds = "table"),
    list(name = "s/t_dm", kinds = "table", parents = "s/t_summary"),
    list(name = "s/page_standard", style = "page"))
  tb <- .tpl_tree("table", rows)
  h <- as.character(.tpl_tree_input("x", "T", tb, "table", function(x) x, function(n) ""))
  dd <- regmatches(h, gregexpr("data-data=\"[^\"]*\"", h))[[1L]]
  dd <- lapply(gsub("&quot;", "\"", sub("^data-data=\"(.*)\"$", "\\1", dd)), jsonlite::fromJSON)
  expect_identical(vapply(dd, `[[`, "", "value"), c("s/t_summary", "s/t_dm", "s/page_standard"))
  expect_identical(vapply(dd, `[[`, "", "name"), c("t_summary", "t_dm", "page_standard"))
  expect_false(any(grepl("s/", vapply(dd, `[[`, "", "text"), fixed = TRUE)))
  # (the switch: "Hierarchy view" / "A-Z")
  o <- as.character(.tpl_tree_order_input(function(x) x))
  expect_match(o, "Hierarchy view", fixed = TRUE)
  expect_match(o, ">A-Z<", fixed = TRUE)
})

test_that("2-4-7, 2-4-7-2, 2-4-7-4: the templates picked as one name; those that cannot go together, tflspec's error", {
  skip_if_not(dir.exists(tflspec::tfl_series_dir("tflspec_v1")))
  expect_null(.tpl_pick(NULL)$name)
  expect_null(.tpl_pick(c("", NA))$error)
  expect_identical(.tpl_pick("tflspec_v1/t_summary"), list(name = "tflspec_v1/t_summary", error = NULL))
  # a page style and a look style: in the order picked
  pk <- .tpl_pick(c("tflspec_v1/page_small", "tflspec_v1/style_table"))
  expect_identical(pk$name, "tflspec_v1/page_small+style_table")
  expect_null(pk$error)
  # steps that overlap -- a template's own page, the same style twice: the
  # step and both names
  pk <- .tpl_pick(c("tflspec_v1/t_summary", "tflspec_v1/page_small"))
  expect_match(pk$error, "t_summary and page_small, and both set the page step", fixed = TRUE)
  expect_match(.tpl_pick(c("tflspec_v1/style_table", "tflspec_v1/style_table"))$error, "style_table", fixed = TRUE)
  # two series
  expect_match(.tpl_pick(c("tflspec_v1/page_small", "other/style_table"))$error, "one series", fixed = TRUE)
  # shown without the series, "a + b"
  expect_identical(.tpl_name_shown("tflspec_v1/page_small+style_table"), "tflspec_v1/page_small + style_table")
  expect_identical(.tpl_name_shown("tflspec_v1/t_summary"), "tflspec_v1/t_summary")
})

test_that("2-4-7-1: a style is picked like a template; the list takes several", {
  skip_if_not(dir.exists(tflspec::tfl_series_dir("tflspec_v1")))
  rows <- .tpl_tree_rows(NULL)
  tr <- .tpl_tree("table", rows)
  expect_true(all(tr$selectable))
  h <- as.character(.tpl_tree_input("x", "Template", tr, "table", identity, desc = function(n) ""))
  expect_false(grepl(" disabled", h, fixed = TRUE))
  expect_match(h, "multiple", fixed = TRUE)
  expect_match(h, "remove_button", fixed = TRUE)
})

test_that("2-4-7-2: the error said in the screen's words -- the two templates and the step, or the series", {
  skip_if_not(dir.exists(tflspec::tfl_series_dir("tflspec_v1")))
  err <- .tpl_pick(c("tflspec_v1/t_summary", "tflspec_v1/page_small"))$error
  expect_identical(.tpl_pick_error_text(err, identity),
                   "t_summary and page_small both set the step 4 page: they cannot be picked together.")
  err <- .tpl_pick(c("tflspec_v1/page_small", "other/style_table"))$error
  expect_match(.tpl_pick_error_text(err, identity), "come from two series (tflspec_v1 and other)", fixed = TRUE)
  expect_identical(.tpl_pick_error_text("something else", identity), "These templates cannot be picked together.")
  # (in Japanese)
  ja <- function(x) tr(x, "ja")
  expect_match(.tpl_pick_error_text(.tpl_pick(c("tflspec_v1/t_summary", "tflspec_v1/page_small"))$error, ja),
               "一緒に選べません", fixed = TRUE)
})

test_that("2-4-7-1-3: the order is a small switch under the list's heading, no field of its own", {
  h <- as.character(.tpl_tree_order_input(identity))
  expect_match(h, 'aria-label="Order of the templates"', fixed = TRUE)
  expect_false(grepl(">Order of the templates<", h, fixed = TRUE))
  expect_match(h, "rp-tpl-order small", fixed = TRUE)
  expect_match(h, "Hierarchy view", fixed = TRUE)
})

test_that("2-4-7-3: a style's line says it is one (the page waits for a template's steps only)", {
  skip_if_not(dir.exists(tflspec::tfl_series_dir("tflspec_v1")))
  tr <- .tpl_tree("table", .tpl_tree_rows(NULL))
  h <- as.character(.tpl_tree_input("x", NULL, tr, "table", identity, desc = function(n) ""))
  expect_match(h, '&quot;name&quot;:&quot;style_table&quot;[^>]*&quot;style&quot;:true', perl = TRUE)
  expect_match(h, '&quot;name&quot;:&quot;t_summary&quot;[^>]*&quot;style&quot;:false', perl = TRUE)
  expect_false(grepl("modal_how", .tpl_js, fixed = TRUE))
})

test_that("2-4-5: a report template's layout is the top of its chain; none for a layout, a style or a chain that cannot be read", {
  rows <- tree_rows(
    list(name = "s/style_table", style = "content", kinds = "table"),
    list(name = "s/t_summary", kinds = "table"),
    list(name = "s/t_dm", kinds = "table", parents = "s/t_summary"),
    list(name = "s/t_dm_sub", kinds = "table", parents = "s/t_dm"),
    list(name = "s/two", kinds = "table", parents = c("s/t_summary", "s/t_dm")),
    list(name = "s/lost", kinds = "table", parents = "s/gone"),
    list(name = "s/a", kinds = "table", parents = "s/b"),
    list(name = "s/b", kinds = "table", parents = "s/a"))
  expect_identical(.tpl_layout_of("s/t_dm", rows), "s/t_summary")
  expect_identical(.tpl_layout_of("s/t_dm_sub", rows), "s/t_summary")
  for (n in c("s/style_table", "s/t_summary", "s/two", "s/lost", "s/a", "s/page+style")) {
    expect_null(.tpl_layout_of(n, rows))
  }
  # (the series as installed: its styles are no layout)
  expect_identical(.tpl_layout_of("tflspec_v1/t_dm_baseline"), "tflspec_v1/t_summary")
  expect_null(.tpl_layout_of("tflspec_v1/t_survival"))
  # (read for one template: it and what it extends, no other file)
  one <- .tpl_tree_rows(of = "tflspec_v1/t_dm_baseline")
  all <- .tpl_tree_rows()
  expect_true(all(c("tflspec_v1/t_dm_baseline", "tflspec_v1/t_summary") %in% one$name))
  expect_lt(nrow(one), nrow(all))
  at <- match(one$name, all$name)
  expect_identical(unclass(one$parents), unclass(all$parents)[at])
  expect_identical(one$style, all$style[at])
})
