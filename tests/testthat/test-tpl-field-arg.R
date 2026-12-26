# A template argument's field read back the way it was drawn, by the
# card (.tpl_field_arg()): an empty or untouched field is "not given" (not written: the template's
# default), "(none)" is !unset, and a list never carries "" entries or a map
# where a sequence is declared.  Fictional values only.

# a list argument whose default the "name | text" rows cannot show (an
# unnamed sequence): drawn as its YAML box
fa_box <- list(name = "keys", type = "list", default = c(".overall", "group1", "-n"))
# a map argument: the "name | text" rows
fa_rows <- list(name = "labels", type = "list")

# The card's read of an edit, then the report's args it gives
fa_card <- function(raw, type, prm, shown = prm$default) {
  .tpl_set_arg(list(), prm, .tpl_field_arg(raw, type, prm, shown, echo = FALSE))
}

test_that("a list drawn as its YAML box is read as YAML: untouched it is no argument", {
  box <- .tpl_yaml_block(fa_box$default)
  expect_identical(.tpl_type(fa_box), "list")
  expect_null(.tpl_list_text(fa_box$default, fa_box))
  # untouched: the default, not a map of "" (the add-report bug)
  expect_identical(.tpl_untouched(fa_box$default, "list", fa_box), fa_box$default)
  expect_null(.tpl_field_arg(box, "list", fa_box, fa_box$default))
  # empty, blank, all entries empty: not given
  for (raw in list("", " \n  \n", "- ''\n- ''")) {
    expect_null(.tpl_field_arg(raw, "list", fa_box, fa_box$default), info = raw)
  }
  # "(none)": !unset
  expect_s3_class(.tpl_field_arg("(none)", "list", fa_box, fa_box$default), "tfl_unset")
  # an edit: a sequence, its empty entries dropped
  expect_identical(.tpl_field_arg("- .overall\n- ''\n- label", "list", fa_box, fa_box$default),
                   c(".overall", "label"))
  # not YAML: an error the card says; the dialog writes nothing
  expect_error(.tpl_field_arg("- a\n b: [", "list", fa_box, fa_box$default))
})

test_that("the card reads a field: untouched or empty no argument, (none) unset, an edit as typed", {
  box <- .tpl_yaml_block(fa_box$default)
  # untouched, empty, blank: no argument (the default)
  for (raw in list(box, "", " \n ")) expect_length(fa_card(raw, "list", fa_box), 0L)
  expect_s3_class(fa_card("(none)", "list", fa_box)$keys, "tfl_unset")
  expect_identical(fa_card("- label", "list", fa_box)$keys, "label")
  # the rows field: an empty value cell is not given
  expect_length(fa_card("SEX", "list", fa_rows, NULL), 0L)
  expect_identical(fa_card("AGE | Age\nSEX |", "list", fa_rows, NULL)$labels, c(AGE = "Age"))
})

test_that("a sequence of plain values gets the value-a-line field, not the rows", {
  expect_identical(.tpl_param_type(list(type = "list<string>", input = "text")), "lines")
  expect_identical(.tpl_param_type(list(type = "list<number>", input = "text")), "lines")
  expect_identical(.tpl_param_type(list(type = "list<integer>")), "lines")
  # a map, or a list beside R, keeps its own field
  expect_identical(.tpl_param_type(list(type = "list<number>|r", input = "text")), "list")
  expect_identical(.tpl_param_type(list(type = "list<column>", input = "pick")), "vars")
  expect_identical(.tpl_type(list(name = "x", type = "lines", multiple = TRUE)), "lines")
  # its text a value a line, read back so
  expect_identical(.tpl_lines_text(c("Body system", "  Term")), "Body system\n  Term")
  expect_identical(.tpl_lines_text(NULL), "")
  expect_identical(.tpl_lines_parse("Body system\n\n  Term  \n"), c("Body system", "  Term"))
  expect_null(.tpl_lines_parse(" \n "))
  # a map where a sequence belongs (a map of "" the dialog once wrote): its
  # values only, so it reads back as not given
  bad <- list(`- .overall` = "", `- label` = "")
  expect_identical(.tpl_lines_text(bad), "")
  expect_null(.tpl_field_arg(.tpl_lines_text(bad), "lines", list(name = "sort", type = "lines")))
})

test_that("f_km's x_breaks: a number a line", {
  skip_if_not_installed("tflspec")
  k <- "tflspec_v1/f_km"
  prm <- .tpl_params(k)
  skip_if(is.null(prm$x_breaks), "tflspec has no f_km x_breaks")
  x <- prm$x_breaks
  expect_identical(.tpl_type(x), "lines")
  expect_identical(.tpl_field_arg("0\n30", "lines", x), c(0, 30))
  expect_equal(.tpl_field_arg("- 0\n- 30", "lines", x), c(0, 30))
  expect_identical(fa_card("0\n30", "lines", x)$x_breaks, c(0, 30))
  expect_null(.tpl_field_arg("", "lines", x))
  expect_s3_class(.tpl_field_arg("(none)", "lines", x), "tfl_unset")
})

test_that("a list of one entry is a list, as typed; a lone word is not a list", {
  expect_identical(.tpl_yaml_read("- label"), "label")
  expect_identical(.tpl_yaml_read("# keys\n\n- label\n"), "label")
  expect_identical(.tpl_yaml_read("[label]"), "label")
  expect_error(.tpl_yaml_read("label"), "is expected")
})
