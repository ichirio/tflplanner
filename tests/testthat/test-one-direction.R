# One direction (tflplanner#1513): a study's definition is its object (`p$spec`);
# the rows (p$sheets, p$ard, p$lf, p$outputs, p$fig_designs, p$study, p$setup) are
# made from it when asked, and nobody writes them.  Fictional data only.

# the package's functions as they are loaded: a name's callers
od_callers <- function(what) {
  ns <- asNamespace("tflplanner")
  fns <- Filter(is.function, mget(ls(ns, all.names = TRUE), envir = ns))
  names(fns)[vapply(fns, function(f) what %in% all.names(body(f)), NA)]
}

# a study of two reports with an ARD, a listing and a figure
od_study <- function(env = parent.frame()) {
  local_home(env = env)
  suppressMessages(.create_sample01(run = FALSE))
  suppressMessages(open_study("SAMPLE-01"))
}

test_that("no function makes the object or a file of the rows", {
  # (tflspec's converter from rows to YAML: the AI kit's example of the format alone)
  expect_identical(od_callers("tfl_yaml_from_sheets"), ".ai_example_study")
  gone <- c(".spec_sync", ".spec_bridge", ".spec_now", ".spec_ensure", ".spec_in_step", ".spec_rebase", ".planner_sheets")
  expect_false(any(gone %in% ls(asNamespace("tflplanner"), all.names = TRUE)))
})

test_that("a planner's rows cannot be written, and the words name what to use", {
  p <- .spec_set_item(add_output(new_planner(), "T-1", type = "table"), "T-1", "table_plan", list(cols = "TRT01A"))
  was <- p
  no <- "made from the study's definition and cannot be written.*set_ard_rows\\(\\)"
  expect_error(p$sheets$tables$cols[1L] <- "x", no)
  expect_error(p[["sheets"]][["cells"]] <- data.frame(), no)
  expect_error(p$ard$analyses <- data.frame(), no)
  for (k in .rv_parts) {
    expect_error(p[[k]] <- NULL, no, info = k)
    expect_error(eval(substitute(p$K <- 1, list(K = as.name(k)))), no, info = k)
  }
  expect_identical(p, was)
  expect_false(any(.rv_parts %in% names(unclass(p))))
  # what is not rows is written as before
  p$anything <- 1
  p[["other"]] <- 2
  expect_identical(c(p$anything, p[["other"]]), c(1, 2))
})

test_that("a study's state holds no rows", {
  skip_on_cran()
  s <- od_study()
  st <- .read_state("SAMPLE-01")
  expect_identical(st$format, 5L)
  expect_null(st$planner)
  expect_identical(c(st$reports, st$analyses), c(nrow(s$planner$outputs), nrow(s$planner$ard$analyses)))
})

test_that("a folder with a study.yml alone is a study with no report yet, and takes one", {
  skip_on_cran()
  local_home()
  d <- file.path(withr::local_tempdir(), "OD-2")
  dir.create(d)
  y <- c("# ours", "study_id: OD-2", "title: A study", "spec_version: 3")
  writeLines(y, file.path(d, "study.yml"))
  s <- suppressMessages(register_study(d))
  expect_s3_class(s$planner$spec$study, "tfl_study_spec")
  expect_length(s$planner$spec$outputs, 0L)
  # (reading writes nothing)
  expect_identical(readLines(file.path(d, "study.yml")), y)
  # (with no copy of a series it opens; the first report needs one)
  tfl_copy_templates(d, series = "tflspec_v1")
  s <- suppressMessages(open_study("OD-2"))
  s$planner <- add_output(s$planner, "T-1", "One", process_code = "x <- 1")
  expect_true(.unsaved(s, suppressMessages(open_study("OD-2"))))
  suppressMessages(save_study(s))
  expect_true(all(y[1:3] %in% readLines(file.path(d, "study.yml"))))
  expect_identical(output_ids(suppressMessages(open_study("OD-2"))$planner), "T-1")
})

test_that("a study whose files do not read, its state without their text, shows no report, and no save or draft of it", {
  skip_on_cran()
  s <- od_study()
  st <- .read_state("SAMPLE-01")
  st$text <- NULL
  old <- .study_from_state(st)
  expect_true(old$planner$spec$unread)
  expect_identical(nrow(old$planner$outputs), 0L)
  expect_null(.code_spec(old$planner))
  expect_null(.state_of(old)$text)
  expect_error(save_study(old), class = "tflplanner_spec_invalid")
})
