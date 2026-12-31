# The reports two views differ by (.body_changed_reports()), and the study's list of
# reports after an edit of it.

test_that("the reports a view differs by: a report's own rows, else none", {
  p <- add_output(add_output(new_planner(), "T-A", type = "table"), "T-B", type = "table")
  a <- .planner_body(p)
  b <- .planner_body(set_page_arg(p, "T-A", "rtf_page", "paper_size", "a4"))
  expect_identical(.body_changed_reports(b, a), "T-A")
  # (nothing changed: none)
  expect_null(.body_changed_reports(a, a))
  # (the study's own rows changed too: none)
  b$study[1L] <- paste0(b$study[1L], "x")
  expect_null(.body_changed_reports(b, a))
  # (a report gone, or the reports in another order: the study's list differs)
  expect_null(.body_changed_reports(.planner_body(remove_output(p, "T-A")), a))
  expect_null(.body_changed_reports(.planner_body(.set_list_order(p, c("T-B", "T-A"))), a))
})

test_that("a report's description, the order and a report gone are in the object's list and its text", {
  p <- add_output(add_output(new_planner(), "T-A", type = "table"), "T-B", type = "table")
  toc <- function(p) p$spec$study$toc$outputs
  q <- .set_toc_key(p, "label", c("T-A" = "An edited description"))
  expect_identical(toc(q)[[1L]]$label, "An edited description")
  expect_true(any(grepl("An edited description", q$spec$text[["spec/toc.yml"]], fixed = TRUE)))
  expect_identical(.toc_ids(toc(.set_list_order(p, c("T-B", "T-A")))), c("T-B", "T-A"))
  expect_identical(.toc_ids(toc(remove_output(p, "T-A"))), "T-B")
})
