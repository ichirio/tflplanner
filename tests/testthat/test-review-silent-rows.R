# Faults a rule of the review once said nothing of: each gives its row now,
# and the same definitions, right, give none.

.sr_rows <- function(s, rule) {
  r <- .rv_review(s)
  r[r$rule == rule, , drop = FALSE]
}

# the listing made a listing of the report's analysis data (a template's)
.sr_listing <- function() {
  s <- .rv_study()
  s$listings$listings$dataset <- NA
  s$listings$listings$where <- NA
  s$listings$listings$data <- "lst_sub"
  add <- s$ard$analysis_data[c(1L, 3L), ]
  add$output_id <- "L-1"
  add$data_id <- c("adsl_sub", "lst_sub")
  add$where <- c(NA, 'AESEV == "SEVERE"')
  s$ard$analysis_data <- rbind(s$ard$analysis_data, add)
  s$ard$analysis_data$derive <- NA_character_
  s$ard$analysis_data$then <- NA_character_
  s
}

test_that("L02: a column of a listing of an analysis data is checked against the data", {
  s <- .sr_listing()
  expect_identical(nrow(.sr_rows(s, "L02")), 0L)
  s$listings$listing_cols$vars[2] <- "AEDECOD1"
  r <- .sr_rows(s, "L02")
  expect_identical(r$sheet, "listing_cols")
  expect_identical(r$row, "2")
  expect_match(r$message, "AEDECOD1, which ADAE does not have", fixed = TRUE)
  s$listings$listing_cols$vars[2] <- "AEDECOD"
  s$listings$listings$sort <- "USUBJID | -NOSUCH"
  expect_identical(.sr_rows(s, "L02")$field, "sort")
})

test_that("L02: a column the data's derive or data step makes is there", {
  s <- .sr_listing()
  s$listings$listing_cols$vars[2] <- "AEDUR"
  s$listings$listings$sort <- "AEDUR"
  # given by the dataset's derive when it is read
  s$ard$datasets$derive[2] <- "AEDUR = 1"
  expect_identical(nrow(.sr_rows(s, "L02")), 0L)
  # by the data's derive
  s$ard$datasets$derive[2] <- NA
  s$ard$analysis_data$derive[s$ard$analysis_data$data_id == "lst_sub"] <- "AEDUR = 1"
  expect_identical(nrow(.sr_rows(s, "L02")), 0L)
  # by a data step: what it leaves cannot be known
  s$ard$analysis_data$derive <- NA_character_
  s$ard$analysis_data$then[s$ard$analysis_data$data_id == "lst_sub"] <-
    "dplyr::mutate(AEDUR = 1)"
  expect_identical(nrow(.sr_rows(s, "L02")), 0L)
})

test_that("L02: a dataset listing's derived column is there; own code's columns are not judged", {
  s <- .rv_study()
  s$listings$listing_cols$vars[2] <- "AEDUR"
  s$ard$datasets$derive[2] <- "AEDUR = 1"
  expect_identical(nrow(.sr_rows(s, "L02")), 0L)
  s$ard$datasets$derive[2] <- NA
  lf <- tflspec::tfl_listing_spec(s$listings, check = FALSE)
  x <- tflspec::.review_ard_sheets(s$ard)
  facts <- .cov_rv_facts(s)
  expect_length(.rule_l02(lf, x, facts), 1L)
  expect_length(.rule_l02(lf, x, facts, list(rework = "L-1")), 0L)
  expect_length(.rule_l02(lf, x, facts, list(step = "L-1")), 0L)
})

test_that("D01: a listing's missing dataset is said under it, once for the study", {
  p <- add_output(new_planner(), "L-1", type = "listing")
  p <- set_ard_rows(p, "datasets", "", data.frame(
    dataset = c("ADSL", "ADAE"), level = "ADaM", path = c("adsl.rds", "adae.rds"), derive = NA))
  p <- set_ard_rows(p, "analysis_data", "L-1", data.frame(
    data_id = c("adsl_sub", "lst_sub"), from = c("ADSL", "ADAE"),
    population_id = NA, subjects_in = c(NA, "adsl_sub")))
  p <- set_lf_rows(p, "listings", "L-1", data.frame(dataset = "ADAE", data = "lst_sub",
                                                    population_id = NA_character_))
  expect_setequal(.report_datasets(p, "L-1"), c("ADAE", "ADSL"))
  dir <- withr_tempdir()
  saveRDS(data.frame(USUBJID = "S01"), file.path(dir, "adsl.rds"))
  r <- .rule_d01(list(path = dir, planner = p))
  expect_identical(r$output_id, c(NA, "L-1"))
  expect_identical(r$row, c("ADAE", "ADAE"))
  saveRDS(data.frame(USUBJID = "S01"), file.path(dir, "adae.rds"))
  expect_null(.rule_d01(list(path = dir, planner = p)))
})

test_that("C04: a code of a report's own list that the study's list does not have", {
  p <- add_output(new_planner(), "T-1")
  # the report's codes as written, and the study's list the rule reads
  with_codes <- function(value = c("F", "M", "A"), list = NA_character_) {
    q <- p
    q$spec$study$codelists <- base::list(SEX = study)
    set_codelist(q, "T-1", data.frame(variable = c("SEX", "SEX", "ARM"),
                                      value = value, list = list))
  }
  study <- c(F = "Female", M = "Male")
  p1 <- with_codes()
  expect_identical(nrow(.rules_study_codes(p1)), 0L)
  # a study's list of codes alone
  study <- c("F", "M")
  expect_identical(nrow(.rules_study_codes(with_codes())), 0L)
  r <- .rules_study_codes(with_codes(c("F", "X", "A")))
  expect_identical(r[c("rule", "output_id", "row")],
                   data.frame(rule = "C04", output_id = "T-1", row = "SEX"),
                   ignore_attr = TRUE)
  expect_identical(r$message, "The code list of SEX in T-1 has a code not in the study's list.")
  # the study's own list, referred to: nothing to differ from (set_codelist()
  # takes no `list` cell: the writer under it does)
  q <- p
  q$spec$study$codelists <- base::list(SEX = study)
  q <- .spec_put_codelists(q, "T-1", data.frame(variable = c("SEX", "SEX", "ARM"),
                                                value = c("F", "X", "A"), list = c("SEX", "SEX", NA)))
  expect_identical(nrow(.rules_study_codes(q)), 0L)
})

test_that("A16: a dataset's derive that replaces a column of the file", {
  s <- .rv_study()
  s$ard$datasets$derive[1] <- "AGEGR = ifelse(AGE < 65, 1, 2)"
  expect_identical(nrow(.sr_rows(s, "A16")), 0L)
  s$ard$datasets$derive[1] <- "AGE = AGE + 1"
  r <- .sr_rows(s, "A16")
  expect_identical(r$sheet, "datasets")
  expect_identical(r$row, "ADSL")
  expect_match(r$message, "AGE replaces the column of ADSL", fixed = TRUE)
})

test_that("U05: a table's content code has the ARD its program reads", {
  p <- add_output(new_planner(), "T-1")
  p <- set_ard_rows(p, "datasets", "", data.frame(dataset = "ADSL", level = "ADaM",
                                                  path = "adsl.rds", derive = NA))
  u05 <- function(p) {
    r <- .rules_step_code(p)
    r$output_id[r$rule == "U05"]
  }
  p <- set_step_code(p, "T-1", "content", "content <- rtfreporter::table_plan(ard)")
  # no analyses: nothing reads an ARD
  expect_identical(u05(p), "T-1")
  p <- set_ard_rows(p, "analyses", "T-1", data.frame(analysis_id = "SEX", method = "categorical",
                                                     dataset = "ADSL", variables = "SEX"))
  expect_true(.code_reads_ard(p, "T-1", step = "content"))
  expect_identical(u05(p), character())
  # its data step makes its data itself: no ARD there unless its code makes one
  p <- set_step_code(p, "T-1", "data", "data <- ard")
  expect_identical(u05(p), c("T-1", "T-1"))
  p <- set_step_code(p, "T-1", "data", "ard <- data.frame()")
  expect_identical(u05(p), character())
  # a listing has none
  p <- add_output(p, "L-1", type = "listing")
  p <- set_step_code(p, "L-1", "content", "content <- ard")
  expect_identical(u05(p), "L-1")
})
