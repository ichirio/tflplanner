# A report's program key reads its own rows: another report's row edited
# leaves it as it was, and a save writes no program again for it (#1203 G3)

test_that("one report's row edited: only that report's definition md5 moves", {
  p <- add_output(add_output(new_planner(), "T-A", description = "A", type = "table"),
                  "T-B", description = "B", type = "table")
  a0 <- .program_def_md5(p, "T-A")
  b0 <- .program_def_md5(p, "T-B")
  q <- p
  q$outputs$description[q$outputs$output_id == "T-A"] <- "A edited"
  expect_false(identical(.program_def_md5(q, "T-A"), a0))
  expect_identical(.program_def_md5(q, "T-B"), b0)
  # (a sheet's row of T-A too)
  r <- set_sheet_rows(q, "tables", "T-A", data.frame(cols = "TRT01A", rows = "group = variable"))
  expect_identical(.program_def_md5(r, "T-B"), b0)
})
