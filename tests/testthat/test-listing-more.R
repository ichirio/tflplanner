# The listing screen keeps and says the settings the listing sheets cannot
# say (tflspec's content_more / more, #474)

skip_if(utils::packageVersion("tflspec") < "0.0.24.9226")

lm_planner <- function() {
  x <- set_ard_rows(add_output(new_planner(), "L-1", type = "listing"), "datasets", "",
                    data.frame(dataset = "ADAE", path = "data/adam/adae.rds"))
  x <- set_lf_rows(x, "listings", "L-1", data.frame(type = "listing", dataset = "ADAE"))
  o <- x$spec$outputs[["L-1"]]
  col <- function(...) tflspec::tfl_call("listing_col", list(...))
  o$content <- list(
    tflspec::tfl_item("plan_listing", list(cols = list(
      col(vars = "USUBJID", label = "Subject"), col(vars = "AEDECOD", label = "Term", rel_width = 2L)))),
    tflspec::tfl_item("plan_hide", list(cols = "AESEQ")),
    tflspec::tfl_item("plan_paginate_group", list(heading = "{USUBJID}")))
  .spec_set_report(x, "L-1", o)
}

test_that("the listing's rows keep content_more and more", {
  x <- lm_planner()
  l <- lf_rows(x, "listings", "L-1")
  expect_match(l$content_more, "plan_hide", fixed = TRUE)
  cl <- lf_rows(x, "listing_cols", "L-1")
  expect_identical(cl$more, c(NA, "rel_width: 2"))
  # a form's edit of another column keeps them
  l$output_id <- NULL
  l$where <- "AESER == \"Y\""
  x <- set_lf_rows(x, "listings", "L-1", l)
  expect_match(lf_rows(x, "listings", "L-1")$content_more, "plan_paginate_group", fixed = TRUE)
})

test_that("the count and the note: items and columns kept", {
  x <- lm_planner()
  expect_identical(.lf_more_count(x, "L-1"), c(items = 2L, columns = 1L))
  h <- as.character(.lf_more_note(x, "L-1"))
  expect_match(h, "3 settings the sheet cannot say (kept)", fixed = TRUE)
  y <- add_output(new_planner(), "L-2", type = "listing")
  expect_null(.lf_more_note(y, "L-2"))
})

test_that("the grids show the kept columns read-only", {
  d <- data.frame(vars = "USUBJID", more = "rel_width: 2", stringsAsFactors = FALSE)
  h <- .grid(d, "listing_cols", "k", list(), read_only = "more")
  cols <- h$x$columns
  ro <- vapply(cols, function(c) isTRUE(c$readOnly), NA)
  expect_identical(ro, c(FALSE, TRUE))
})
