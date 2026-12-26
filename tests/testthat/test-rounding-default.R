# spec 1-4-1, 1-1-5: the rounding is sas or r; a study without the setting
# shows tflspec's default and is not written to by opening or saving; a new
# study's options.yml says one

skip_on_cran()

rd_opts <- function(s) file.path(s$path, "spec", "options.yml")
rd_line <- function(s) {
  f <- rd_opts(s)
  if (file.exists(f)) grep("^rounding:", readLines(f, encoding = "UTF-8", warn = FALSE), value = TRUE) else character()
}

test_that("a new study's options.yml says the rounding: the company standard's, else tflspec's default", {
  local_home()
  def <- tflspec::.rounding_default()
  s <- new_study("RD-1")
  expect_identical(rd_line(s), paste("rounding:", def))
  # (a study made from a planner with no rounding too)
  s2 <- suppressMessages(new_study("RD-2", planner = add_output(new_planner(), "T1", type = "table", description = "one")))
  expect_identical(rd_line(s2), paste("rounding:", def))
  expect_identical(tflspec::tfl_read_study_spec(s2$path)$options$rounding, def)
  # the company standard says one: it is that
  other <- setdiff(c("sas", "r"), def)
  std <- company_standards()
  std$settings$value[std$settings$key == "rounding"] <- other
  p <- .new_study_rounding(new_planner(), std)
  expect_identical(unname(p$study[["rounding"]]), other)
  # a blank one in the standard is the default
  std$settings$value[std$settings$key == "rounding"] <- ""
  expect_identical(unname(.new_study_rounding(new_planner(), std)$study[["rounding"]]), def)
})

test_that("a study without the setting shows the default; opening and saving something else does not write it", {
  local_home()
  s <- new_study("RD-3")
  unlink(rd_opts(s))
  o <- open_study("RD-3")
  expect_identical(.forced_rounding(o$planner), tflspec::.rounding_default())
  o$planner <- set_study_page_value(o$planner, "font", "Arial")
  o2 <- save_study(o)
  expect_identical(rd_line(o2), character())
  expect_null(tflspec::tfl_read_study_spec(o2$path)$options$rounding)
  # (what the programs use is still the default)
  expect_true(any(grepl(tflspec::.rounding_default(),
                        tflspec::tfl_study_setup_code(tflspec::tfl_read_study_spec(o2$path)), fixed = TRUE)))
})

test_that("the rounding list has sas and r only", {
  skip_if_not(file.exists(test_path("..", "..", "R", "srv_study.R")), "source not available (installed package)")
  src <- paste(readLines(test_path("..", "..", "R", "srv_study.R"), encoding = "UTF-8"), collapse = "\n")
  expect_false(grepl("None forced", src, fixed = TRUE))
  expect_match(src, "setNames\\(c\\(\"r\", \"sas\"\\)", perl = TRUE)
  i18n <- paste(readLines(test_path("..", "..", "inst", "i18n", "strings", "common.csv"), encoding = "UTF-8"), collapse = "\n")
  expect_false(grepl("None forced", i18n, fixed = TRUE))
})
