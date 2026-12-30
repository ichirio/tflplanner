# 3-13-1-2, 3-13-3-2: the page step's values and lines as R functions, the
# ones the Page tab calls

pa_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))$planner
}

test_that("3-13-1-2: page_arg() and set_page_arg() read and set a report's page value; blank goes back, (none) is none", {
  skip_on_cran()
  p <- pa_sample()
  base <- page_arg(p, "T-14-3-1", "rtf_page", "orientation")
  expect_true(base %in% c("landscape", "portrait"))
  other <- setdiff(c("landscape", "portrait"), base)
  p2 <- set_page_arg(p, "T-14-3-1", "rtf_page", "orientation", other)
  expect_identical(page_arg(p2, "T-14-3-1", "rtf_page", "orientation"), other)
  # a number as typed, a size in points
  p3 <- set_page_arg(p2, "T-14-3-1", "rtf_page", "margin_left_in", "0.75")
  expect_identical(page_arg(p3, "T-14-3-1", "rtf_page", "margin_left_in"), "0.75")
  p3 <- set_page_arg(p3, "T-14-3-1", "rtf_style", "font_size_half_points", "9")
  expect_identical(page_arg(p3, "T-14-3-1", "rtf_style", "font_size_half_points"), "9")
  # blank: back to the layers below
  p4 <- set_page_arg(p2, "T-14-3-1", "rtf_page", "orientation", "")
  expect_identical(page_arg(p4, "T-14-3-1", "rtf_page", "orientation"), base)
  # (none): none
  p5 <- set_page_arg(p, "T-14-3-1", "rtf_page", "margin_left_in", "(none)")
  expect_true(is.na(page_arg(p5, "T-14-3-1", "rtf_page", "margin_left_in")))
  # the screen's call: the same
  expect_identical(.pgs_set_arg(p, "T-14-3-1", "rtf_page", "orientation", other)$spec$text,
                   p2$spec$text)
  expect_error(set_page_arg(p, "T-14-3-1", "rtf_page", "no_such", "1"), "no `no_such` under `rtf_page`")
  expect_error(page_arg(p, "T-14-3-1", "rtf_nope", "x"), "the functions are")
  expect_error(set_page_arg(p, "T-14-3-1", "rtf_style", "font_size_half_points", "big"), "number of points")
})

test_that("3-13-3-2: set_page_line() adds, replaces, leaves out and drops a line of a band; page_lines() lists them", {
  skip_on_cran()
  p <- pa_sample()
  d <- page_lines(p, "T-14-3-1", "footer")
  expect_identical(names(d), c("line", "left", "center", "right", "from"))
  # replace the report's own line
  p2 <- set_page_line(p, "T-14-3-1", "footer", "1", left = "A footer", right = "Page")
  d2 <- page_lines(p2, "T-14-3-1", "footer")
  expect_identical(d2$left[d2$line == "1"], "A footer")
  expect_identical(d2$right[d2$line == "1"], "Page")
  expect_identical(d2$from[d2$line == "1"], "own")
  # add: a new line after the last of the body
  p3 <- set_page_line(p2, "T-14-3-1", "footnotes", how = "add", left = "Source: ADSL")
  d3 <- page_lines(p3, "T-14-3-1", "footnotes")
  expect_true("Source: ADSL" %in% d3$left)
  expect_true(nrow(d3) > nrow(page_lines(p, "T-14-3-1", "footnotes")))
  # drop: the report's own line goes, the layers' shows again
  p4 <- set_page_line(p2, "T-14-3-1", "footer", "1", how = "drop")
  expect_false("1" %in% page_lines(p4, "T-14-3-1", "footer")$line)
  expect_true("last:1" %in% page_lines(p4, "T-14-3-1", "footer")$line)
  # omit: left out of this report
  p5 <- set_page_line(p, "T-14-1-1", "header", "first:1", how = "omit")
  d5 <- page_lines(p5, "T-14-1-1", "header")
  expect_true("{COMPANY}" %in% page_lines(p, "T-14-1-1", "header")$left)
  expect_false("{COMPANY}" %in% d5$left[d5$line == "first:1"])
  # the screen's call: the same
  expect_identical(.pgs_set_line(p, "T-14-3-1", "footer", "1", "A footer", NA, "Page")$spec$text,
                   set_page_line(p, "T-14-3-1", "footer", "1", left = "A footer", right = "Page")$spec$text)
  expect_error(set_page_line(p, "T-14-3-1", "footer"), "the line's number")
})

test_that("a line's own height stays when its text is changed", {
  skip_on_cran()
  p <- pa_sample()
  o <- p$spec$outputs[["T-14-3-1"]]
  o$page$footnotes <- list("1" = list(left = "A note", row_height_twips = 300L))
  p <- .spec_set_output(p, "T-14-3-1", o, page_only = TRUE)
  p2 <- set_page_line(p, "T-14-3-1", "footnotes", "1", left = "Another note")
  expect_identical(p2$spec$outputs[["T-14-3-1"]]$page$footnotes[["1"]],
                   list(left = "Another note", row_height_twips = 300L))
})
