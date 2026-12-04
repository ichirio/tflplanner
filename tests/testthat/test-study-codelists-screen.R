# [Study] -> Study code lists (#706, #933): the study's lists
# (spec/defaults.yml `codelists:`) read, changed, guarded and saved through
# tflspec's writer.  The server's parts are tested as functions.

test_that("a list's grid rows: in their order, labels or codes alone, a value twice stops", {
  d <- data.frame(value = c("F", "M", "", NA), label = c("Female", "Male", "x", NA),
                  order = c("2", "1", "3", NA), stringsAsFactors = FALSE)
  expect_identical(.scl_rows_list(d, "SEX"), c(M = "Male", F = "Female"))
  expect_identical(.scl_rows_list(data.frame(value = c("Y", "N")), "NY"), c("Y", "N"))
  # (a value with no label among labelled ones: its code)
  expect_identical(.scl_rows_list(data.frame(value = c("A", "B"), label = c("Arm A", NA)), "ARM"),
                   c(A = "Arm A", B = "B"))
  expect_error(.scl_rows_list(data.frame(value = c("A", "A")), "ARM"), "A value is in ARM twice: A.",
               fixed = TRUE)
  expect_identical(.scl_rows_list(data.frame(value = character()), "X"), character())
  # the new list's box
  r <- .scl_typed_rows("M = Male\n\nF\n")
  expect_identical(r$value, c("M", "F"))
  expect_identical(r$label, c("Male", NA))
  expect_identical(.scl_rows_list(r, "SEX"), c(M = "Male", F = "F"))
  expect_true(.scl_name_ok("SEX"))
  expect_true(.scl_name_ok("CL.AGEGR1_2"))
  expect_false(.scl_name_ok("1SEX"))
  expect_false(.scl_name_ok("SEX: M"))
  expect_false(.scl_name_ok(""))
})

test_that("a list against the company's: new, the same, or each value that differs", {
  expect_identical(.scl_compare(NULL, c(M = "Male")), "new")
  expect_identical(.scl_compare(c(M = "Male", F = "Female"), c(M = "Male", F = "Female")), "same")
  x <- .scl_compare(c(M = "Male", F = "Female"), c(F = "Female", M = "Man", U = "Unknown"))
  expect_identical(as.character(x), "differs")
  r <- attr(x, "rows")
  expect_identical(r$value, c("M", "F", "U"))
  expect_identical(r$study, c("Male", "Female", "-"))
  expect_identical(r$company, c("Man", "Female", "Unknown"))
  expect_identical(r$study_order, c("1", "2", NA))
})

test_that("the study's lists: changed through tflspec's writer, saved, read back the same", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_study("CL1"))
  p <- .spec_ensure(s$planner)
  before <- .scl_lists(p)
  # the company's lists came with the new study
  expect_true(length(before) > 0L)
  sm <- .scl_summary(p)
  expect_identical(sm$name, names(before))
  expect_true(all(sm$reports == ""))
  # a list edited, one added
  cl <- .scl_put(before, "SEX", c(F = "Female", M = "Male", U = "Unknown"))
  cl <- .scl_put(cl, "NY", c("N", "Y"))
  p <- .scl_set(p, cl)
  expect_identical(.scl_lists(p)[["SEX"]], c(F = "Female", M = "Male", U = "Unknown"))
  expect_identical(.scl_lists(p)[["NY"]], c("N", "Y"))
  dflt <- file.path("spec", "defaults.yml")
  expect_true(any(grepl("^codelists:", p$spec$text[[dflt]])))
  s$planner <- p
  s <- suppressMessages(save_study(s))
  # on disk: what tflspec reads is what the screen had, and the sheet of it
  on_disk <- tflspec::tfl_read_study_spec(s$path)$codelists
  expect_identical(on_disk, .scl_lists(p))
  expect_identical(.study_codelists_sheet(on_disk), .study_codelists_sheet(cl))
  s2 <- suppressMessages(open_study("CL1"))
  expect_identical(.scl_lists(s2$planner), .scl_lists(p))
  # every list taken out: the block is gone
  p3 <- .scl_set(s2$planner, list())
  expect_false(any(grepl("^codelists:", p3$spec$text[[dflt]])))
  expect_identical(.scl_lists(p3), list())
})

test_that("a change a report's reference would lose is not made; the reports are named", {
  p <- list(sheets = list(codelists = data.frame(
    output_id = c("T1", "T2", "T3"), variable = c("SEX", "SEX", "SEX"),
    value = c("M", "M", "F"), label = NA_character_, order = NA_character_,
    list = c("SEX: M", "SEX", NA), stringsAsFactors = FALSE)))
  old <- list(SEX = c(M = "Male", F = "Female"), RACE = c("WHITE", "ASIAN"))
  refs <- .scl_refs(p)
  expect_identical(refs$output_id, c("T1", "T2"))
  expect_identical(refs$codes, c("M", NA))
  # T3 has its own list of SEX
  expect_identical(.scl_own_reports(p, "SEX"), "T3")
  expect_identical(.scl_guard(p, .scl_put(old, "SEX", NULL), old),
                   "The list SEX is kept: reports refer to it (T1, T2).")
  expect_identical(.scl_guard(p, .scl_put(old, "SEX", c(F = "Female")), old),
                   "The values M of SEX are kept: reports pick them (T1).")
  # a value no report picks, a list none refers to: no message
  expect_identical(.scl_guard(p, .scl_put(old, "SEX", c(M = "Male")), old), character())
  expect_identical(.scl_guard(p, .scl_put(old, "RACE", NULL), old), character())
  ja <- .scl_guard(p, .scl_put(old, "SEX", c(F = "Female")), old, t = function(x) tr(x, "ja"))
  expect_identical(ja, sprintf(tr("The values %s of %s are kept: reports pick them (%s).", "ja"),
                               "M", "SEX", "T1"))
  sm <- .scl_summary(list(sheets = p$sheets, spec = list(study = list(codelists = old))))
  expect_identical(sm$reports, c("T1, T2", ""))
  expect_identical(sm$first, c("M, F", "WHITE, ASIAN"))
})

test_that("from the company standards: a new list is taken in, one that differs is not written over", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_study("CL2"))
  p <- .spec_ensure(s$planner)
  company <- .scl_company(standard_codelists())
  expect_identical(company, .scl_lists(p))
  mine <- .scl_put(.scl_lists(p), names(company)[1L], c(X = "Mine"))
  mine <- .scl_put(mine, names(company)[2L], NULL)
  p <- .scl_set(p, mine)
  p2 <- .scl_take_company(p, company, names(company)[1:3])
  expect_identical(attr(p2, "taken"), names(company)[2L])
  expect_identical(attr(p2, "differs"), names(company)[1L])
  expect_identical(attr(p2, "same"), names(company)[3L])
  # the one that differs stays the study's
  expect_identical(.scl_lists(p2)[[names(company)[1L]]], c(X = "Mine"))
  expect_identical(.scl_lists(p2)[[names(company)[2L]]], company[[2L]])
})

test_that("a block with keys the screen does not keep (color ...) is not written over", {
  dflt <- file.path("spec", "defaults.yml")
  p <- list(spec = list(study = list(codelists = list(TRT = c("A", "B"))), text = list()))
  p$spec$text[[dflt]] <- c("codelists:", "  TRT:", "  - {value: A, color: red}", "  - value: B")
  expect_identical(.scl_block_extra(p), "color")
  expect_error(.scl_set(p, list(TRT = c("A", "B", "C"))), "keys this screen does not keep (color)",
               fixed = TRUE)
  p$spec$text[[dflt]] <- c("codelists:", "  TRT:", "  - {value: A, label: Arm A}", "  - B")
  expect_identical(.scl_block_extra(p), character())
})
