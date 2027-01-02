# A report's program key reads its own rows: another report's row edited
# leaves it as it was, and a save writes no program again for it (#1203 G3)

test_that("one report's row edited: only that report's definition md5 moves", {
  p <- add_output(add_output(new_planner(), "T-A", description = "A", type = "table"),
                  "T-B", description = "B", type = "table")
  a0 <- .program_def_md5(p, "T-A")
  b0 <- .program_def_md5(p, "T-B")
  q <- p
  q <- .set_report_label(q, "T-A", "A edited")
  expect_false(identical(.program_def_md5(q, "T-A"), a0))
  expect_identical(.program_def_md5(q, "T-B"), b0)
  # (a sheet's row of T-A too)
  r <- .spec_set_item(q, "T-A", "table_plan", list(cols = "TRT01A", rows = list(group = "variable")))
  expect_identical(.program_def_md5(r, "T-B"), b0)
})

test_that("a report added before another, or a row added to one, leaves the others' definition md5s (#1203)", {
  p <- add_output(add_output(new_planner(), "T-A", description = "A", type = "table"),
                  "T-B", description = "B", type = "table")
  one <- list(cols = "TRT01A", rows = list(group = "variable"))
  p <- .spec_set_item(p, "T-B", "table_plan", one)
  b0 <- .program_def_md5(p, "T-B")
  # (T-B's rows move down in the report list and in the sheet)
  q <- add_output(add_output(add_output(new_planner(), "T-A", description = "A", type = "table"),
                             "T-B", description = "B", type = "table"),
                  "T-0", description = "0", type = "table")
  q <- .set_list_order(q, c("T-0", "T-A", "T-B"))
  q <- .spec_set_item(q, "T-0", "table_plan", one)
  q <- .spec_set_item(q, "T-B", "table_plan", one)
  expect_identical(q$sheets$tables$output_id, c("T-0", "T-B"))
  expect_identical(rownames(p$outputs)[p$outputs$output_id == "T-B"], "2")
  expect_identical(rownames(q$outputs)[q$outputs$output_id == "T-B"], "3")
  expect_identical(.program_def_md5(q, "T-B"), b0)
})

test_that("one report edited: the others' keys stay (#1203 G3)", {
  skip_on_cran()
  local_home()
  p <- add_output(add_output(new_planner(), "T-A", type = "table"), "T-B", type = "table")
  s <- suppressMessages(new_study("KEY1", planner = p))
  p <- s$planner
  b0 <- .program_def_md5(p, "T-B")
  a0 <- .program_def_md5(p, "T-A")
  q <- set_page_arg(p, "T-A", "rtf_page", "paper_size", "a4")
  expect_identical(.program_def_md5(q, "T-B"), b0)
  expect_false(identical(.program_def_md5(q, "T-A"), a0))
})

test_that("a report's program key reads its own TOC entry only (#1203 G3)", {
  st <- list(study = list(study_id = "S1"),
             toc = list(outputs = list(list(id = "T-A", label = "A"), list(id = "T-B", label = "B"))))
  st2 <- st
  st2$toc$outputs[[1L]]$label <- "A edited"
  expect_identical(.program_key_spec_study(st, "T-B"), .program_key_spec_study(st2, "T-B"))
  expect_false(identical(.program_key_spec_study(st, "T-A"), .program_key_spec_study(st2, "T-A")))
})

test_that("a figure printing a table's numbers keys on the table's rows too (#1203 G3 review)", {
  p <- add_output(add_output(new_planner(), "T-A", description = "A", type = "table"),
                  "F-1", description = "F", type = "figure")
  local_mocked_bindings(.fig_ard_source = function(x, output_id)
    if (identical(output_id, "F-1")) list(kind = "table", id = "T-A") else list(kind = "own"))
  expect_identical(.program_reads(p, "F-1"), c("F-1", "T-A"))
  f0 <- .program_def_md5(p, "F-1")
  q <- p
  q <- .set_report_label(q, "T-A", "A edited")
  expect_false(identical(.program_def_md5(q, "F-1"), f0))
})

test_that("a report named 'shared' keys on its own rows; a report with no TOC entry keeps the TOC", {
  p <- add_output(add_output(new_planner(), "shared", description = "S", type = "table"),
                  "T-B", description = "B", type = "table")
  s0 <- .program_def_md5(p, "shared")
  q <- p
  q <- .set_report_label(q, "shared", "S edited")
  expect_false(identical(.program_def_md5(q, "shared"), s0))
  st <- list(toc = list(outputs = list(list(id = "T-1", label = "x"))))
  expect_identical(.program_key_spec_study(st, "T-1A"), st)
})

test_that("the same study in another folder: the same definition", {
  skip_on_cran()
  local_home()
  p <- add_output(add_output(new_planner(), "T-A", type = "table"), "T-B", type = "table")
  s <- suppressMessages(save_study(suppressMessages(new_study("KEY9", planner = p))))
  p <- s$planner
  moved <- file.path(withr::local_tempdir(), "moved")
  dir.create(moved)
  expect_true(file.copy(s$path, moved, recursive = TRUE))
  q <- p
  q$spec$study$dir <- file.path(moved, basename(s$path))
  expect_true(dir.exists(q$spec$study$dir))
  expect_false(identical(q$spec$study$dir, p$spec$study$dir))
  # (each folder's definition as its own study in work has it: the series'
  # files are read from the folder of the study in work)
  def <- function(pl) .with_study_context(pl$spec$study$dir, .program_def_md5(pl, "T-A"))
  expect_identical(def(q), def(p))
  # (and what the definition is of still moves it: the folder's own copy of the
  # series, read from that folder, and the report's rows)
  f <- file.path(.series_copy_root(q$spec$study$dir), "tflspec_v1", "added-here.yml")
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  writeLines("name: added-here", f)
  expect_false(identical(def(q), def(p)))
  unlink(f)
  expect_identical(def(q), def(p))
  q <- .set_report_label(q, "T-A", "edited")
  expect_false(identical(def(q), def(p)))
})

test_that("a record of before (every code list of the study in the key) counts as today's, and is written so once", {
  skip_on_cran()
  local_home()
  p <- add_output(new_planner(), "T-A", type = "table")
  s <- suppressMessages(save_study(suppressMessages(new_study("KEY8", planner = p))))
  p <- s$planner
  .with_study_context(s$path, {
    f <- file.path(s$path, study_layout()[["programs_tfl"]], report_info(p, "T-A")$program)
    chk <- .program_checksum(readLines(f, warn = FALSE, encoding = "UTF-8"))
    now <- .program_def_md5(p, "T-A")
    recorded <- function() {
      d <- .program_defs(dirname(f))
      d$definition[d$program == basename(f)]
    }
    expect_identical(recorded(), now)
    old <- .program_def_md5_old(p, "T-A")
    .program_defs_put(dirname(f), stats::setNames(list(c(chk, old)), basename(f)))
    expect_false(.program_def_current(f, chk, now))
    expect_true(.program_banner_current(p, "T-A", s$path))
    # (its lists are not known: every list counts)
    expect_identical(recorded(), paste0(sub("^2:", "3:", old), ":*"))
    # a folder that cannot be written to: the answer all the same, the record as it was
    .program_defs_put(dirname(f), stats::setNames(list(c(chk, old)), basename(f)))
    with_mocked_bindings(expect_true(.program_def_current(f, chk, now, old)),
                         .save_write = function(...) stop("read-only"))
    expect_identical(recorded(), old)
    .program_defs_put(dirname(f), stats::setNames(list(c(chk, now)), basename(f)))
    # today's record of another definition: the keys of before are not made
    expect_false(.program_def_current(f, chk, "3:another:", stop("made")))
    # (a table with no analyses: what it would be written as now, and not defined yet)
    expect_identical(.program_state(p, "T-A", f), "todo")
  })
})
