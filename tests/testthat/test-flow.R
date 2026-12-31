flow_home <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "ws")))
  home
}

# the planner with one cell of its analyses changed
an_cell <- function(p, column, i, value) {
  a <- ard_rows(p, "analyses", "")
  a[[column]][i] <- value
  set_ard_rows(p, "analyses", "", a)
}

two_output_study <- function(id = "F1") {
  p <- add_output(new_planner(), "DM")
  p <- add_output(p, "SEX")
  p <- set_ard_rows(p, "datasets", "", data.frame(dataset = "ADSL", path = "data/adam/adsl.rds"))
  p <- set_ard_rows(p, "populations", "", data.frame(population_id = "SAF", dataset = "ADSL",
                                                     where = "SAFFL == \"Y\""))
  p <- set_ard_rows(p, "analyses", "DM", data.frame(
    analysis_id = "AGE", method = "continuous", population_id = "SAF", by = "TRT01A", variables = "AGE"))
  p <- set_ard_rows(p, "analyses", "SEX", data.frame(
    analysis_id = "SEX", method = "categorical", population_id = "SAF", by = "TRT01A", variables = "SEX"))
  s <- new_study(id, planner = p)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  s
}

test_that("the study ARD grows output by output, and says where it stands", {
  skip_on_cran()
  flow_home()
  s <- two_output_study()
  expect_equal(ard_status(s)$state, c("not built", "not built"))
  # the preview's ARD (#428): made for the report alone, in a folder of its
  # own -- the study ARD is not written
  expect_equal(ard_preview_state(s, "DM"), "missing")
  m <- fetch_ard(s, "DM")
  expect_identical(m$made, "here")
  expect_equal(m$variables$variable, "AGE")
  expect_false(file.exists(file.path(s$path, "output", "ard", "report", "DM.rds")))
  expect_equal(ard_status(s)$state, c("not built", "not built"))
  expect_equal(ard_preview_state(s, "DM"), "current")
  expect_identical(unique(ard_raw(s, "DM", rows = TRUE)$output_id), "DM")
  expect_false("output_id" %in% names(ard_raw(s, "DM")))
  # the preview normalizes the ARD read as the report's item says
  expect_identical(.preview_normalized(s$planner, "DM", ard_raw(s, "DM")), ard_data(s, "DM"))
  # what it is made from changes: outdated
  s2 <- s
  s2$planner <- an_cell(s2$planner, "label", 1, "Age")
  expect_equal(ard_preview_state(s2, "DM"), "outdated")

  update_study_ard(s, "DM")
  st <- ard_status(s)
  expect_equal(st$state, c("built", "not built"))
  a <- readRDS(file.path(s$path, "output", "ard", "report", "DM.rds"))
  expect_equal(unique(a$output_id), "DM")
  expect_equal(fetch_ard(s, "DM")$variables$variable, "AGE")
  # (the study ARD's rows, made from the definition as it is now: read)
  expect_identical(ard_info(s, "DM")$made, "study")

  update_study_ard(s, "SEX")
  a2 <- readRDS(file.path(s$path, "output", "ard", "report", "SEX.rds"))
  expect_identical(unique(a2$output_id), "SEX")
  # DM's file was left as it was
  expect_identical(readRDS(file.path(s$path, "output", "ard", "report", "DM.rds")), a)

  # the definition moves on: outdated; a failed update: error, ARD kept
  s$planner <- an_cell(s$planner, "statistics", 1, "N | mean")
  expect_equal(ard_status(s)$state[1], "outdated")
  s$planner <- an_cell(s$planner, "method", 2, "cards::ard_nope")
  s <- save_study(s)
  update_study_ard(s, "SEX")
  expect_equal(ard_status(s)$state[2], "error")
  a3 <- readRDS(file.path(s$path, "output", "ard", "report", "SEX.rds"))
  expect_identical(a3, a2)

  # the whole study at once records every output: the reports' own files
  # and records only, no collected study ARD in the working folder
  s$planner <- an_cell(s$planner, "method", 2, "categorical")
  r <- run_ard(s)
  expect_equal(ard_status(s)$state, c("built", "built"))
  ard_dir <- file.path(s$path, "output", "ard")
  expect_true(all(file.exists(file.path(ard_dir, "report",
                                        c("DM.rds", "DM.csv", "SEX.rds", "SEX.csv")))))
  expect_false(file.exists(file.path(ard_dir, "ard.rds")))
  expect_false(file.exists(file.path(ard_dir, "ard_status.csv")))
  expect_false(any(grepl("^collect_ard\\(", r$code)))
  expect_true(any(grepl("^  save_ard\\(", r$code)))
})

test_that("two people saving different parts both keep their changes", {
  skip_on_cran()
  flow_home()
  s <- two_output_study("F2")
  ard_person <- open_study("F2")
  table_person <- open_study("F2")
  base_a <- ard_person
  base_t <- table_person

  ard_person$planner <- an_cell(ard_person$planner, "label", 1, "Age")
  save_study(ard_person, base = base_a)
  table_person$planner <- .pgs_set_line(table_person$planner, "DM", "titles", "3", center = "Demographics")
  save_study(table_person, base = base_t)

  now <- open_study("F2")
  expect_equal(now$planner$ard$analyses$label[1], "Age")
  expect_equal(now$planner$sheets$titles$center, "Demographics")

  # the analyses of two reports, one each: both kept
  a <- b <- base <- now
  a$planner <- an_cell(a$planner, "label", 1, "Age at entry")
  save_study(a, base = base)
  b$planner <- an_cell(b$planner, "label", 2, "Sex at birth")
  save_study(b, base = base)
  expect_equal(open_study("F2")$planner$ard$analyses$label, c("Age at entry", "Sex at birth"))

  # the same part changed by both: the second save stops
  a <- open_study("F2")
  b <- open_study("F2")
  base <- a
  a$planner <- an_cell(a$planner, "label", 1, "Age (years)")
  save_study(a, base = base)
  b$planner <- an_cell(b$planner, "label", 1, "Age, years")
  err <- tryCatch(save_study(b, base = base), tflplanner_conflict = function(e) e)
  expect_s3_class(err, "tflplanner_conflict")
  # (the report is named, not the table its rows are in)
  expect_equal(err$parts, "report:DM")
  expect_match(conditionMessage(err), "since you opened the study: report DM.", fixed = TRUE)
  expect_equal(open_study("F2")$planner$ard$analyses$label[1], "Age (years)")
})
