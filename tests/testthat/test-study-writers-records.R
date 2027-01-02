# set_ard_rows() on the study's lists of data.yml beside the datasets and the analysis sets (#1513)

test_that("named sets of records are written into the SPEC, one changed alone; what has no writer is refused", {
  p <- set_ard_rows(new_planner(), "datasets", "", data.frame(dataset = "ADSL", path = "data/adam/adsl.rds"))
  p <- set_ard_rows(p, "records", "", data.frame(record_id = c("OLD", "YOUNG"), dataset = "ADSL", where = c("AGE > 65", "AGE < 18")))
  r <- p$spec$study$data$records
  expect_identical(vapply(r, `[[`, "", "id"), c("OLD", "YOUNG"))
  expect_identical(p$ard$records$record_id, c("OLD", "YOUNG"))
  d <- p$ard$records
  d$where[2L] <- "AGE < 12"
  q <- set_ard_rows(p, "records", "", d)
  expect_identical(q$spec$study$data$records[[1L]], r[[1L]])
  expect_identical(q$ard$records$where[2L], "AGE < 12")
  expect_error(set_ard_rows(p, "groups", "", data.frame(group_id = "G", level = "a", where = "AGE > 1")), "data.yml")
})
