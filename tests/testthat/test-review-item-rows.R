# An item that repeats over condition rows (`params:` and `conditions:`, as
# f_forest_hr's HR and t_event's EVT) is reviewed row by row against the
# study's data, with each {param} filled from the row (moved from tflspec with
# the rules, on the sample study's forest plot F-14-2-4).

# the review with the data of the sample study, with the forest plot's
# conditions rows `rows` (YAML lines) in place of its own, and an events table
.ir_review <- function(rows = NULL, env = parent.frame()) {
  h <- withr::local_tempdir(.local_envir = env)
  s <- sample_study_copy(home = h)
  dir <- file.path(s$path, "spec", "outputs")
  if (!is.null(rows)) {
    f <- file.path(dir, "F-14-2-4.yml")
    txt <- readLines(f, encoding = "UTF-8")
    own <- grep("^    - \\{subgroup:", txt)
    txt <- append(txt[-own], paste0("    - ", rows), after = own[1L] - 1L)
    writeLines(enc2utf8(txt), f, useBytes = TRUE)
  }
  writeLines(c("spec_version: 3", "id: T-EVT", "kind: table", "label: Overview of events",
               "template:", "  name: tflspec_v1/t_event", "  from: ADAE", "  by: [TRT01A]",
               "  events:", "    - {id: ANY, label: Any TEAE}",
               "    - {id: SER, label: Any serious TEAE, where: !r AESER == \"Y\"}"),
             file.path(dir, "T-EVT.yml"))
  s <- suppressMessages(reload_from_spec(s, home = h))
  list(review = study_review(s, data = "read", ard = FALSE, home = h, lang = "en"),
       facts = review_facts(s, home = h))
}

test_that("a forest plot with subgroup rows has no A02 for its {where}", {
  r <- .ir_review()$review
  expect_false(any(r$rule %in% c("A02", "A03") & r$output_id %in% "F-14-2-4"))
  expect_false(any(grepl("{where}", r$message, fixed = TRUE)))
})

test_that("a wrong column in one condition row is one A02 naming the real condition and the row", {
  r <- .ir_review(c("{subgroup: SEX, subgroup_lvl: Female, where: !r SEX == \"F\"}",
                    "{subgroup: SEX, subgroup_lvl: Male, where: !r SEXX == \"M\"}"))$review
  a <- r[r$rule %in% "A02" & r$output_id %in% "F-14-2-4", ]
  expect_identical(nrow(a), 1L)
  expect_match(a$message, 'SEXX == "M"', fixed = TRUE)
  expect_match(a$message, "no column SEXX", fixed = TRUE)
  expect_match(a$message, "subgroup SEX, subgroup_lvl Male", fixed = TRUE)
  expect_false(any(r$rule %in% "A03" & r$output_id %in% "F-14-2-4"))
})

test_that("a condition no record meets is one A03 naming the row", {
  r <- .ir_review(c("{subgroup: SEX, subgroup_lvl: Female, where: !r SEX == \"F\"}",
                    "{subgroup: SEX, subgroup_lvl: Unknown, where: !r SEX == \"U\"}"))$review
  a <- r[r$rule %in% "A03" & r$output_id %in% "F-14-2-4", ]
  expect_identical(nrow(a), 1L)
  expect_match(a$message, 'SEX == "U"', fixed = TRUE)
  expect_match(a$message, "subgroup SEX, subgroup_lvl Unknown", fixed = TRUE)
  expect_false(any(r$rule %in% "A02" & r$output_id %in% "F-14-2-4"))
})

test_that("t_event's rows are reviewed with their own where, and an item without params is as before", {
  x <- .ir_review()
  r <- x$review
  expect_false(any(r$rule %in% c("A02", "A03") & r$output_id %in% "T-EVT"))
  w <- x$facts$conditions$where
  expect_true(any(grepl('SEX == "F"', w, fixed = TRUE)))
  expect_true(any(grepl('AESER == "Y"', w, fixed = TRUE)))
  expect_false(any(grepl("{", w, fixed = TRUE)))
})
