# A table's own hierarchical analysis and its normalize_ard() (#1614)

test_that("a table's normalize_ard() has the hierarchy of its own hierarchical analysis, until a person sets another", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  p <- .spec_set_item(add_output(s$planner, "AE", "Adverse events"), "AE", "table_plan",
                      list(cols = "TRTA", rows = list(group1 = "AEBODSYS")))
  an <- function(p, vars, method = "hierarchical") {
    set_ard_rows(p, "analyses", "AE", if (length(vars)) data.frame(
      analysis_id = "TEAE", method = method, dataset = "ADAE", by = "TRTA", variables = vars, denominator = "ADSL"))
  }
  hier <- function(p) {
    it <- Filter(function(i) identical(i$fn, "normalize_ard"), .spec_output(p, "AE")$content)
    if (length(it)) as.character(unlist(it[[1L]]$args$hierarchy))
  }
  a <- an(p, "AEBODSYS | AEDECOD")
  expect_identical(hier(a), c("AEBODSYS", "AEDECOD"))
  expect_true(any(grepl('normalize_ard(hierarchy = c("AEBODSYS", "AEDECOD"))', program_code(a, "AE"), fixed = TRUE)))
  # the card says it
  it <- Filter(function(i) identical(i$fn, "normalize_ard"), builder_items(a, "AE"))[[1L]]
  expect_identical(as.character(unlist(it$args$hierarchy)), c("AEBODSYS", "AEDECOD"))
  expect_true(it$fixed)
  # other variables, no hierarchy any more, no analysis: it follows
  expect_identical(hier(an(a, "AESOC | AEDECOD")), c("AESOC", "AEDECOD"))
  expect_null(hier(an(a, "AEDECOD", "categorical")))
  expect_null(hier(an(a, NULL)))
  # (and the plan's other items are as they were)
  expect_identical(.spec_output(an(a, NULL), "AE")$content, .spec_output(p, "AE")$content)
  # one a person set stays, whatever the analysis says after it; so do the item's other arguments
  b <- .spec_set_item(a, "AE", "normalize_ard", list(hierarchy = "AEBODSYS", overall = "Any event"))
  expect_identical(hier(an(b, "AESOC | AEDECOD")), "AEBODSYS")
  expect_identical(hier(an(b, NULL)), "AEBODSYS")
  b <- .spec_set_item(a, "AE", "normalize_ard", list(hierarchy = c("AEBODSYS", "AEDECOD"), overall = "Any event"))
  b <- an(b, "AESOC | AEDECOD")
  expect_identical(.spec_output(b, "AE")$content[[1L]]$args[c("hierarchy", "overall")],
                   list(hierarchy = c("AESOC", "AEDECOD"), overall = "Any event"))
  # an edit of another analysis's cell writes nothing
  d <- .spec_set_item(p, "AE", "plan_columns", list(widths = list(row_label = 3)))
  expect_null(hier(an(d, "AGE", "continuous")))
  # a form's Undo: the analysis and its hierarchy as they were, taken away or changed in it;
  # with the report edited elsewhere meanwhile too
  a0 <- .spec_output(a, "AE")
  for (mine in list(an(a, NULL), an(a, "AESOC | AEDECOD"))) {
    expect_identical(.spec_output(.form_restore(mine, a, mine), "AE"), a0)
    now <- .spec_set_item(mine, "AE", "plan_columns", list(widths = list(row_label = 3)))
    back <- .form_restore(now, a, mine)
    expect_identical(hier(back), c("AEBODSYS", "AEDECOD"))
    expect_identical(ard_rows(back, "analyses", "AE")$variables, "AEBODSYS | AEDECOD")
    expect_true("plan_columns" %in% vapply(.spec_output(back, "AE")$content, function(i) i$fn, ""))
  }
  # saved and read again
  s$planner <- a
  suppressMessages(save_study(s))
  expect_identical(hier(open_study(s$meta$study_id)$planner), c("AEBODSYS", "AEDECOD"))
})
