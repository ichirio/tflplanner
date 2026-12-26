# The TOC and the shells in workbooks apart: the TOC's workbook holds the
# TOC alone -- its other sheets (a revision history, notes that mention a
# report number) are no shells; the shells' workbook is read as before.

books_book <- function(sheets) {
  skip_if_not_installed("openxlsx")
  wb <- openxlsx::createWorkbook()
  for (nm in names(sheets)) {
    openxlsx::addWorksheet(wb, nm)
    for (cl in sheets[[nm]]) {
      rc <- openxlsx::convertFromExcelRef(cl[[1L]])
      openxlsx::writeData(wb, nm, cl[[2L]], startCol = rc[[1L]],
                          startRow = as.integer(sub("^[A-Z]+", "", cl[[1L]])), colNames = FALSE)
    }
  }
  f <- withr::local_tempfile(fileext = ".xlsx", .local_envir = parent.frame())
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
  f
}

books_shell <- function(id, title) {
  list(list("A1", id), list("A2", title), list("B4", "Drug X (N=xx)"), list("C4", "Control (N=xx)"),
       list("A5", "Age (years)"), list("A6", "  n"), list("B6", "xx"), list("C6", "xx"))
}

test_that("shells in a workbook of their own: the TOC workbook's other sheets are no shells", {
  toc <- list(list("A1", "Output No"), list("B1", "Title"), list("C1", "Population"),
              list("A2", "Table 14.1.1"), list("B2", "Demographic and Baseline Characteristics"), list("C2", "SAF"),
              list("A3", "Table 14.3.1"), list("B3", "Treatment-Emergent Adverse Events"), list("C3", "SAF"))
  notes <- list(list("A1", "Revision history"), list("A2", "v1: Table 14.1.1 added"),
                list("A3", "v2: Table 14.3.1 added"), list("A4", "example file T-14-1-1.yml"),
                list("A5", "notes"), list("A6", "more notes"), list("A7", "and more"))
  f_toc <- books_book(list(TOC = toc, `Revision history` = notes, Notes = notes))
  conv <- list(list("A1", "General conventions"), list("A2", "All tables: N = number of subjects"),
               list("A3", "Percentages use the column N"), list("A4", "Dates are DDMMMYYYY"),
               list("A5", "Missing is shown as blank"), list("A6", "SOC sorted by frequency"))
  f_sh <- books_book(list(`General conventions` = conv,
                          `T-DM` = books_shell("Table 14.1.1", "Demographic and Baseline Characteristics"),
                          `T-AE` = books_shell("Table 14.3.1", "Treatment-Emergent Adverse Events")))
  x <- tfl_ai_read_shell(f_toc, shells = f_sh)
  roles <- stats::setNames(x$sheets$role, x$sheets$sheet)
  expect_identical(roles[["TOC"]], "toc")
  expect_identical(unname(roles[c("Revision history", "Notes")]), c("other", "other"))
  expect_identical(unname(roles[c("T-DM", "T-AE")]), c("shell", "shell"))
  # a sheet of conventions in the shells' workbook: no shell either
  expect_identical(roles[["General conventions"]], "other")
  expect_identical(x$toc$output_id, c("Table 14.1.1", "Table 14.3.1"))
  expect_identical(x$toc$shell, c("T-DM", "T-AE"))
  # the same sheets in one workbook: the notes mention reports, none names the sheet
  f_one <- books_book(list(TOC = toc, Notes = notes,
                           `T-DM` = books_shell("Table 14.1.1", "Demographic and Baseline Characteristics")))
  y <- tfl_ai_read_shell(f_one)
  expect_identical(stats::setNames(y$sheets$role, y$sheets$sheet)[["Notes"]], "other")
  # a person's sheet_roles still wins
  z <- tfl_ai_read_shell(f_toc, shells = f_sh, sheet_roles = c(Notes = "shell"))
  expect_identical(stats::setNames(z$sheets$role, z$sheets$sheet)[["Notes"]], "shell")
})

test_that("6-2-3-1-10: a sheet of notes is a shell when a report number names it, none when its text only mentions one", {
  say <- function(...) Map(function(i, x) list(paste0("A", i), x), seq_along(c(...)), c(...))
  shell_of <- function(id) say(id, "Medical history by system organ class", "Drug X (N=xx)", "n (%)", "xx (xx.x)")
  f <- books_book(list(
    TOC = list(list("A1", "Output No"), list("B1", "Title"), list("A2", "Table 14.1.1"), list("B2", "Demographics"),
               list("A3", "Table 14.1.4"), list("B3", "Medical history")),
    `T-DM` = books_shell("Table 14.1.1", "Demographics"),
    # named by a number at the head, in the name
    `Medical history` = shell_of("Table 14.1.4"), Legend = shell_of("Table 14.1.5: labels"), `Notes 14.1.6` = shell_of("Notes"),
    # only mentioned: an example of a title line, a list of changes, a number far down
    `General conventions` = say("General conventions", "Every title has three lines", "- Line 1: the output number (for example, \"Table 14.3.1.1\")",
                                "- Line 2: the title", "- Line 3: the population"),
    `Revision history` = say("Revision history", "v1: Table 14.1.1 added", "v2: Table 14.1.4 added", "v3: titles", "v4: footnotes"),
    Notes = say("Notes", "one", "two", "three", "four", "five", "Table 14.1.1 has its own footnote")))
  x <- tfl_ai_read_shell(f)
  roles <- stats::setNames(x$sheets$role, x$sheets$sheet)
  expect_identical(unname(roles[c("T-DM", "Medical history", "Legend", "Notes 14.1.6")]), rep("shell", 4L))
  expect_identical(unname(roles[c("General conventions", "Revision history", "Notes")]), rep("other", 3L))
})

test_that("6-2-3-1-10: the sample study's shells give six requests: the general conventions are none of their own", {
  local_home()
  d <- withr::local_tempdir()
  kit <- .ai_sample_kit(d)
  x <- tfl_ai_read_shell(kit$toc, shells = kit$shells)
  expect_identical(x$sheets$sheet[x$sheets$role == "shell"], c("T-DM", "T-AE", "T-LB-SUM", "T-LB-SHIFT", "F-KM", "L-SAE"))
  expect_identical(x$sheets$role[x$sheets$sheet == "General conventions"], "other")
})
