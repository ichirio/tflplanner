# The study's list of reports after an edit of it.

test_that("a report's description, the order and a report gone are in the object's list and its text", {
  p <- add_output(add_output(new_planner(), "T-A", type = "table"), "T-B", type = "table")
  toc <- function(p) p$spec$study$toc$outputs
  q <- .set_toc_key(p, "label", c("T-A" = "An edited description"))
  expect_identical(toc(q)[[1L]]$label, "An edited description")
  expect_true(any(grepl("An edited description", q$spec$text[["spec/toc.yml"]], fixed = TRUE)))
  expect_identical(.toc_ids(toc(.set_list_order(p, c("T-B", "T-A")))), c("T-B", "T-A"))
  expect_identical(.toc_ids(toc(remove_output(p, "T-A"))), "T-B")
})
