# spec: SR0685 (tflspec 3-3-4), SR0697 (3-4-4), SR0698 (3-4-5): the page
# styles' footer ends with {PROGRAM_FULL}, the program's absolute path
# (tflspec#1300).  The page sample fills it, never prints the token.

pfull_planner <- function(left) {
  p <- new_planner()
  p <- add_output(p, "T1")
  set_sheet_rows(p, "footer", NA, data.frame(line = "99", left = left))
}

test_that("the page sample fills {PROGRAM_FULL} with the program in the study folder", {
  root <- tempfile("pfull-study")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  p <- pfull_planner("{PROGRAM_FULL}       Generated on: {DATETIME}")
  h <- as.character(.page_sample_html(p, "T1", "S-01", htmltools::div("BODY"),
                                      program = "t_1.R", root = root))
  expect_false(grepl("{PROGRAM", h, fixed = TRUE))
  full <- .preview_program("t_1.R", root)[["full"]]
  expect_true(grepl(basename(root), full, fixed = TRUE))
  expect_true(endsWith(full, "t_1.R"))
  expect_match(h, basename(root), fixed = TRUE)
  expect_match(h, "Generated on: ", fixed = TRUE)
})

test_that("the page sample fills {PROGRAM_NAME} and {PROGRAM_DIR}; no study: the program as given", {
  p <- pfull_planner("<{PROGRAM_FULL}> <{PROGRAM_NAME}> <{PROGRAM}>")
  h <- as.character(.page_sample_html(p, "T1", "S-01", htmltools::div("BODY"),
                                      program = "t_1.R"))
  expect_match(h, "&lt;t_1.R&gt; &lt;t_1.R&gt; &lt;t_1.R&gt;", fixed = TRUE)
  expect_identical(.preview_program("t_1.R", "/s")[["dir"]], study_layout()[["programs_tfl"]])
  expect_identical(.preview_program("", "/s")[["full"]], "")
})
