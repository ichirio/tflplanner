# The study review's rules against the data and the ARD run (R/review_data.R):
# each with a case that makes it fire (fixtures/review-data-cases.R), on a
# study it finds nothing wrong with (helper-review-data.R).  (Moved from
# tflspec's test-review.R with the rules.)

.rvd_cases <- function() source(test_path("fixtures", "review-data-cases.R"))$value

.rvd_case_review <- function(cs) {
  s <- cs$edit(.rv_study())
  facts <- if (cs$data) do.call(tfl_data_facts, c(list(s$data, populations = s$ard,
    listings = tflspec::tfl_listing_spec(s$listings, check = FALSE)), cs$facts))
  if (!is.null(cs$ard)) {
    if (is.null(facts)) facts <- list()
    facts$ard <- cs$ard
  }
  .rvd(s$spec, s$ard, s$listings, facts = facts)
}

# the rules of this package's catalog that need the data or the ARD run
.rvd_rules <- function() {
  cat <- .review_catalog()
  cat$rule[cat$checked_by == "tflplanner" & cat$needs %in% c("data", "ard")]
}

test_that("the clean study has nothing to review with its data", {
  expect_identical(nrow(.rv_review(.rv_study())), 0L)
})

test_that("every rule against the data or the ARD run has a case, and every case gives its row", {
  cat <- .review_catalog()
  cases <- .rvd_cases()
  # (D02, D03: the study's files, test-review*.R)
  mine <- setdiff(.rvd_rules(), c("D02", "D03"))
  expect_identical(setdiff(mine, vapply(cases, `[[`, "", "rule")), character(0),
                   info = "rules of the catalog no case makes fire")
  for (cs in cases) {
    r <- .rvd_case_review(cs)
    hit <- r[r$rule == cs$rule & r$sheet == cs$sheet & r$row == cs$row &
               r$field == cs$field &
               ((is.na(cs$output_id) & is.na(r$output_id)) |
                  (!is.na(r$output_id) & r$output_id %in% cs$output_id)), , drop = FALSE]
    expect_true(nrow(hit) >= 1L, info = paste(cs$rule, cs$sheet, cs$row, cs$field,
                                               "--", paste(r$rule, r$sheet, r$row, r$field,
                                                           collapse = "; ")))
    if (!is.null(cs$level) && nrow(hit)) {
      expect_identical(hit$level[1L], cs$level, info = cs$rule)
    }
    expect_true(all(r$rule %in% c(cat$rule)), info = cs$rule)
  }
})

test_that("the catalog is tflspec's and this package's: one row a rule", {
  cat <- .review_catalog()
  expect_named(cat, c("rule", "level", "area", "needs", "checked_by", "message", "hint"))
  expect_false(anyDuplicated(cat$rule) > 0L)
  expect_true(all(cat$level %in% c("error", "check", "hand")))
  expect_true(all(cat$checked_by %in% c("tflspec", "tflplanner")))
  expect_true(all(nzchar(cat$message)))
  # C03: the programs stop on a data value the code list does not have
  expect_identical(cat$level[cat$rule == "C03"], "error")
})

test_that("no rule that needs the data fires without them", {
  for (cs in .rvd_cases()) {
    cs$data <- FALSE
    cs$ard <- NULL
    r <- .rvd_case_review(cs)
    expect_false(any(r$rule %in% .rvd_rules()), info = cs$rule)
  }
})

test_that("the rows without facts are among those with them", {
  for (cs in .rvd_cases()) {
    if (!cs$data) next
    with <- .rvd_case_review(cs)
    cs$data <- FALSE
    without <- .rvd_case_review(cs)
    k <- function(r) paste(r$rule, r$output_id, r$sheet, r$row, r$field)
    expect_true(all(k(without) %in% k(with)), info = cs$rule)
  }
})

test_that("each row's message is its template filled with its values", {
  cat <- .review_catalog()
  tp <- tflspec::tfl_review_templates()
  # the rules whose message is the whole sentence, with words of their own
  own <- c("T06", "T07", "L02")
  for (cs in .rvd_cases()) {
    r <- .rvd_case_review(cs)
    for (i in seq_len(nrow(r))) {
      expect_identical(r$message[i], do.call(sprintf, c(list(r$template[i]), as.list(r$args[[i]]))),
                       info = paste(r$rule[i], r$message[i]))
      if (r$rule[i] %in% own) {
        expect_false(identical(r$template[i], "%s"), info = paste(r$rule[i], r$message[i]))
        expect_true(r$template[i] %in% tp$template[tp$rule == r$rule[i]],
                    info = paste(r$rule[i], r$message[i]))
      } else if (r$rule[i] %in% cat$rule) {
        expect_identical(r$template[i], cat$message[cat$rule == r$rule[i]], info = r$rule[i])
      }
    }
  }
  # the one the cases do not make: cells for a variable the ARD does not
  # analyse
  s <- .rv_study()
  s$spec$cells <- rbind(s$spec$cells, data.frame(output_id = "T-1", variable = "WEIGHT",
                                                 row = "n", template = "{N}"))
  f <- list(`T-1` = list(groups = list(TRT01A = c("Drug", "Placebo")),
                         variables = list(AGE = list(levels = character(),
                                                     stats = c("N", "mean", "sd"),
                                                     contexts = "continuous")),
                         stats = c("N", "mean", "sd")))
  r <- .rvd(s$spec, s$ard, facts = list(ard = f))
  t7 <- r[r$rule == "T07", ]
  expect_true("the cells are written for %s, which the ARD does not analyse" %in% t7$template)
  # tfl_check_ard() says the same sentences
  expect_identical(r$message[r$rule == "T07"][1L],
                   sprintf(t7$template[1L], t7$args[[1L]]))
})

test_that("A01: columns an analysis data adds are the population's data's, not its own dataset's (#293 P6)", {
  s <- .rv_study()
  # the AEs with SEX added from ADSL by the subject: no column missing
  s$ard$analysis_data$add[3] <- "SEX"
  r <- .rv_review(s)
  expect_false(any(r$rule == "A01" & grepl("SEX", r$message, fixed = TRUE)))
  # a column the population's data has not got is still found
  s$ard$analysis_data$add[3] <- "NOPE"
  r <- .rv_review(s)
  expect_true(any(r$rule == "A01" & grepl("NOPE", r$message, fixed = TRUE)))
})

test_that("A01: the columns of an analysis data's arrange are checked (#851)", {
  s <- .rv_study()
  a01 <- function(s, pat) {
    r <- .rv_review(s)
    any(r$rule == "A01" & r$field == "arrange" & grepl(pat, r$message, fixed = TRUE))
  }
  s$ard$analysis_data[c("add", "derive", "arrange")] <- NA_character_
  # X, -X and desc(X) of a column the data has: nothing found
  s$ard$analysis_data$arrange[2] <- "USUBJID|-AGE|desc(SEX)"
  s$ard$analysis_data$add[2] <- "SEX"
  expect_false(a01(s, "USUBJID"))
  expect_false(a01(s, "SEX"))
  # a column made by this row's derive is there for arrange
  s$ard$analysis_data$derive[2] <- "AGEX = AGE + 1"
  s$ard$analysis_data$arrange[2] <- "-AGEX"
  expect_false(a01(s, "AGEX"))
  # a column the data has not got, plain, descending or desc()
  for (e in c("NOPE", "-NOPE", "desc(NOPE)")) {
    s$ard$analysis_data$arrange[2] <- e
    expect_true(a01(s, "NOPE"))
  }
  # a malformed element is reported as it stands
  s$ard$analysis_data$arrange[2] <- "USUBJID|+AGE"
  expect_true(a01(s, "+AGE"))
})

test_that("C04 says a code not in the study's list", {
  r <- .review_catalog()
  c04 <- r[r$rule == "C04", ]
  expect_identical(c04$message, "The code list of %s in %s has a code not in the study's list.")
  expect_match(c04$hint, "Add the code to the study's list", fixed = TRUE)
})
