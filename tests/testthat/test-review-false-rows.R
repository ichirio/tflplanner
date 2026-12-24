# Definitions that are right, of which a rule of the review once spoke: each
# gives no row now, and the same rule still speaks of the fault it is for
# (the faults' own cases: fixtures/review-data-cases.R).

.fr_rows <- function(s, rule) {
  r <- .rv_review(s)
  r[r$rule == rule, , drop = FALSE]
}

test_that("A01: a column `add` brings may be one the analysis set's dataset is given when read", {
  s <- .rv_study()
  s$ard$datasets$derive <- c('TRTGRP = ifelse(TRT01A == "Placebo", "Placebo", "Drug A")', NA)
  s$ard$analysis_data$add <- c(NA, NA, "TRTGRP")
  expect_identical(nrow(.fr_rows(s, "A01")), 0L)
  s$ard$analysis_data$add[3] <- "TRTGRX"
  expect_match(.fr_rows(s, "A01")$message, "TRTGRX", fixed = TRUE)
})

test_that("A05: a number counted under a condition is not judged by the whole column's values", {
  s <- .rv_study()
  s$data$ADVS <- data.frame(
    USUBJID = rep(s$data$ADSL$USUBJID, 6L), TRT01A = rep(s$data$ADSL$TRT01A, 6L),
    PARAMCD = rep(c("ECOG", "SYSBP"), c(8L, 40L)), AVAL = c(rep(0:1, 4L), 101:140))
  s$ard$datasets <- rbind(s$ard$datasets, data.frame(dataset = "ADVS", level = "ADaM", path = "advs.rds", derive = NA))
  add <- s$ard$analysis_data[1L, ]
  add[c("data_id", "from", "population_id", "subjects_in", "where")] <-
    list("advs_ecog", "ADVS", NA, "adsl_sub", 'PARAMCD == "ECOG"')
  s$ard$analysis_data <- rbind(s$ard$analysis_data, add)
  one <- s$ard$analyses[s$ard$analyses$analysis_id == "SEX", ]
  one[c("analysis_id", "data", "variables")] <- list("ECOG", "advs_ecog", "AVAL")
  s$ard$analyses <- rbind(s$ard$analyses, one)
  expect_identical(nrow(.fr_rows(s, "A05")), 0L)
  # every parameter's values counted together: said
  s$ard$analysis_data$where[4L] <- NA
  expect_identical(.fr_rows(s, "A05")$row, "ECOG")
})

test_that("A13: the group counted again under a condition is another count", {
  a <- data.frame(output_id = "T1", analysis_id = c("BIGN", "AGE65"), method = "categorical",
                  data = "adsl_sub", where = c(NA, "AGE >= 65"), dataset = NA, population_id = NA,
                  by = NA, variables = "TRT01A", stringsAsFactors = FALSE)
  expect_identical(nrow(stack_n_twice(a)), 0L)
  a$where <- NA
  expect_identical(stack_n_twice(a)$analysis_id, c("BIGN", "AGE65"))
  a$data[2L] <- "adsl_fas"
  expect_identical(nrow(stack_n_twice(a)), 0L)
})

test_that("C05: a number's code list is not said to have too many values", {
  s <- .rv_study()
  s$data$ADSL$AGEGR1N <- rep(1:2, 4L)
  s$ard$analyses$variables[s$ard$analyses$analysis_id == "SEX"] <- "AGEGR1N"
  s$spec$codelists$variable[3:4] <- "AGEGR1N"
  s$spec$codelists$value[3:4] <- c("1", "2")
  expect_identical(nrow(.fr_rows(s, "C05")), 0L)
})

test_that("S01: the settings only this app reads are not in the AI review's spec", {
  s <- .rv_study()
  s$ard$study <- rbind(s$ard$study, data.frame(key = "adam_levels_file", value = "define.xml"))
  b <- list(ard = s$ard, table = s$spec, listing = s$listings)
  st <- .ai_folder_sheets(b)$study
  expect_identical(st$key, "id")
})
