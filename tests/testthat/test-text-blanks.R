# A text a field gives back as the card drew it is no edit, and a text whose blank
# at an edge matters (cont_label " (Cont.)") keeps what is typed.

text_params <- function() {
  tpls <- sub("[.]yml$", "", list.files(system.file("series", "tflspec_v1", "templates", package = "tflspec"), "^[tfl]_.*[.]yml$"))
  out <- list()
  for (t in tpls) {
    nm <- paste0("tflspec_v1/", t)
    prm <- .tpl_params(nm)
    for (a in names(prm)) {
      p <- .tpl_series_default(prm[[a]], NULL, nm)
      if (identical(.tpl_type(p), "text") && is.character(p$default) && length(p$default) == 1L) out[[paste(nm, a)]] <- p
    }
  }
  out
}

test_that("a text field that gives back what the card drew is no edit, for every text argument of the templates", {
  ps <- text_params()
  expect_gt(length(ps), 20L)
  for (k in names(ps)) {
    p <- ps[[k]]
    drawn <- .tpl_show(p$default)
    # (the field's echo, as the browser sends it: untouched)
    expect_null(.tpl_field_arg(drawn, "text", p, shown = p$default, echo = TRUE), info = k)
    expect_identical(.tpl_untouched(p$default, "text", p), .tpl_field_arg(drawn, "text", p, shown = p$default, echo = FALSE), info = k)
  }
})

test_that("a text whose blank at an edge matters comes back as typed; the others are trimmed as before", {
  ps <- text_params()
  blanks <- Filter(function(p) .tpl_edge_blank(p$default), ps)
  expect_true(any(grepl("cont_label", names(blanks))))
  for (k in names(blanks)) {
    p <- blanks[[k]]
    d <- p$default
    expect_identical(.tpl_field_arg(d, "text", p, shown = d, echo = FALSE), d, info = k)
    # typed on purpose, with or without the blank
    expect_identical(.tpl_field_arg("(Contd.)", "text", p, shown = d, echo = FALSE), "(Contd.)", info = k)
    expect_identical(.tpl_field_arg(" (Contd.)", "text", p, shown = d, echo = FALSE), " (Contd.)", info = k)
    # emptied: the default (nothing written)
    expect_null(.tpl_field_arg("", "text", p, shown = d, echo = FALSE), info = k)
    expect_null(.tpl_field_arg("  ", "text", p, shown = d, echo = FALSE), info = k)
    # and the report's args: the default typed back is not written, a text of its own is
    expect_identical(.tpl_set_arg(list(), p, d), list(), info = k)
    expect_identical(.tpl_set_arg(list(), p, "(Contd.)")[[p$name]], "(Contd.)", info = k)
  }
  # an argument whose default has no blank at an edge: a blank typed past it is not kept
  # (the value of a column, a dataset, a condition is never a text kept as typed)
  for (k in setdiff(names(ps), names(blanks))) {
    p <- ps[[k]]
    expect_identical(.tpl_field_arg(paste0("  ", "x y", " "), "text", p, shown = p$default, echo = FALSE), "x y", info = k)
  }
})
