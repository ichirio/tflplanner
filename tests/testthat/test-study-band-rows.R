# The study's header and footer lines on the page sheets (.study_band_rows()):
# its copy of its series' standard page, numbered by tflspec's .cfg_numbers().
# The read is in a tryCatch, so a change of tflspec's function (its
# arguments, tflspec#1116) would show only as no rows: this test says so.
# Fictional data only.

test_that("a study's own header and footer lines are on its page sheets, numbered", {
  x <- .standard_planner("ABC-1")
  skip_if(is.null(.pgs_spec(x)), "the planner has no spec")
  hd <- .study_band_rows(x, "header")
  ft <- .study_band_rows(x, "footer")
  expect_gt(nrow(hd), 0L)
  expect_gt(nrow(ft), 0L)
  expect_true(all(is.na(hd$output_id)))
  # the header's first lines from 1
  expect_identical(hd$line, as.character(seq_len(nrow(hd))))
  # tflspec's function takes the band's blocks alone (tflspec#1116)
  cb <- list(first = list(`1` = list(left = "a")), last = list(`1` = list(left = "b")))
  expect_no_error(.tflspec_fn(".cfg_numbers")(cb))
})
