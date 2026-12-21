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

test_that("one report edited ahead of the spec: the others' keys stay in step (#1203 G3)", {
  skip_on_cran()
  local_home()
  p <- add_output(add_output(new_planner(), "T-A", type = "table"), "T-B", type = "table")
  s <- suppressMessages(new_study("KEY1", planner = p))
  p <- .spec_ensure(s$planner)
  b0 <- .program_def_md5(p, "T-B")
  a0 <- .program_def_md5(p, "T-A")
  q <- set_page_cell(p, "page", "paper_size", "T-A", "a4")
  expect_identical(.program_in_step(q), "T-A")
  expect_identical(.program_def_md5(q, "T-B"), b0)
  expect_false(identical(.program_def_md5(q, "T-A"), a0))
  # (the study's rows ahead: none in step)
  r <- q
  r$study[1L] <- paste0(r$study[1L], "x")
  expect_false(.program_in_step(r))
})

test_that("a report's program key reads its own TOC entry only (#1203 G3)", {
  st <- list(study = list(study_id = "S1"),
             toc = list(outputs = list(list(id = "T-A", label = "A"), list(id = "T-B", label = "B"))))
  st2 <- st
  st2$toc$outputs[[1L]]$label <- "A edited"
  expect_identical(.program_key_spec_study(st, "T-B"), .program_key_spec_study(st2, "T-B"))
  expect_false(identical(.program_key_spec_study(st, "T-A"), .program_key_spec_study(st2, "T-A")))
})
