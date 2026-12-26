# 6-2-3-2-1: the ADaM summary gives each parameter's decimals, and says where
# they come from (define, collected, estimated, not settled)

dg <- function(d, vl = NULL) .ai_param_digits(d, vl)
one <- function(r, p, unit = NA_character_) {
  r[r$parameter == p & (if (is.na(unit)) is.na(r$unit) else !is.na(r$unit) & r$unit == unit), , drop = FALSE]
}
# a lab: parameter A needs no decimal, B one, C two
lab <- function(n = 20L) {
  data.frame(PARAMCD = rep(c("A", "B", "C"), each = n),
             AVAL = c(seq(10, by = 3, length.out = n), seq(1.1, by = 0.7, length.out = n),
                      seq(0.25, by = 0.13, length.out = n)),
             stringsAsFactors = FALSE)
}
vl_of <- function(where, digits = NA_integer_, format = NA_character_) {
  data.frame(dataset = "ADLB", variable = "AVAL", where = where, label = NA_character_,
             digits = as.integer(digits), format = format, stringsAsFactors = FALSE)
}

test_that("6-2-3-2-1 estimated: the digits the values need, with the share they cover; a parameter a row", {
  r <- dg(lab())
  expect_identical(r$parameter, c("A", "B", "C"))
  expect_identical(r$digits, c(0L, 1L, 2L))
  expect_identical(r$source, rep("estimated", 3L))
  expect_equal(r$share, rep(1, 3L))
  expect_identical(r$n, rep(20L, 3L))
  # (the share of the values that the digits cover: 19 of 20 need no decimal)
  d <- lab()
  d$AVAL[d$PARAMCD == "A"][1L] <- 10.5
  r <- one(dg(d), "A")
  expect_identical(r$digits, 0L)
  expect_identical(r$source, "estimated")
  expect_equal(r$share, 0.95)
  # (a quarter of them with a decimal: that is the digit)
  d$AVAL[d$PARAMCD == "A"][1:5] <- c(10.5, 11.5, 12.5, 13.5, 14.5)
  r <- one(dg(d), "A")
  expect_identical(r$digits, 1L)
  expect_equal(r$share, 1)
})

test_that("6-2-3-2-1 estimated: floating-point noise is no decimal; missing values do not count", {
  d <- data.frame(PARAMCD = "N", AVAL = c(0.1 + 0.2, 5.6000000000000005, 0.7 + 0.1, 2.5, 1.5, NA, NA))
  r <- dg(d)
  expect_identical(r$digits, 1L)
  expect_identical(r$n, 5L)
  expect_equal(r$share, 1)
  # (all missing: no values)
  r <- dg(data.frame(PARAMCD = "N", AVAL = c(NA_real_, NA_real_)))
  expect_identical(r$source, "not settled")
  expect_identical(r$n, 0L)
  expect_true(is.na(r$digits))
})

test_that("6-2-3-2-1 not settled: long decimals (a mean, a conversion) and a handful of values are never a number", {
  set.seed(1)
  d <- rbind(data.frame(PARAMCD = "LONG", AVAL = c(7.123456789, 8.987654321, 6.5555555555, 9.1234567891, 5.7654321987, 7.3333333333)),
             data.frame(PARAMCD = "FEW", AVAL = c(1.5, 2.5, 3.5)),
             data.frame(PARAMCD = "OK", AVAL = c(1, 2, 3, 4, 5, 6)))
  r <- dg(d)
  expect_identical(one(r, "LONG")$source, "not settled")
  expect_true(is.na(one(r, "LONG")$digits))
  expect_identical(one(r, "FEW")$source, "not settled")
  expect_true(is.na(one(r, "FEW")$digits))
  expect_identical(one(r, "FEW")$n, 3L)
  expect_identical(one(r, "OK")$digits, 0L)
  # (the text says so, without a number)
  txt <- .ai_digits_text(cbind(dataset = "ADLB", variable = "AVAL", r, stringsAsFactors = FALSE))
  expect_match(paste(txt, collapse = "\n"), "LONG not settled (long decimals)", fixed = TRUE)
  expect_match(paste(txt, collapse = "\n"), "FEW not settled (few values)", fixed = TRUE)
})

test_that("6-2-3-2-1 define first: its digits; a format without digits is 0, one that says nothing falls through", {
  vl <- rbind(vl_of("PARAMCD == \"A\"", digits = 3L),
              vl_of("PARAMCD == \"B\"", format = "4."),
              vl_of("PARAMCD IN (\"C\")", format = "BEST12."))
  r <- dg(lab(), vl)
  expect_identical(one(r, "A")$source, "define")
  expect_identical(one(r, "A")$digits, 3L)
  expect_identical(one(r, "B")$source, "define")
  expect_identical(one(r, "B")$digits, 0L)
  expect_identical(one(r, "B")$note, "4.")
  # (the data say 1 decimal; the define's 4. says 0: the define is the study's)
  expect_identical(one(r, "C")$source, "estimated")
  expect_identical(one(r, "C")$digits, 2L)
  txt <- paste(.ai_digits_text(cbind(dataset = "ADLB", variable = "AVAL", r, stringsAsFactors = FALSE), "define.xml"), collapse = "\n")
  expect_match(txt, "B 0 (define.xml, format 4.)", fixed = TRUE)
  expect_match(txt, "A 3 (define.xml)", fixed = TRUE)
})

test_that("6-2-3-2-1 define: the where clause forms; a clause on more than the parameter is not read", {
  expect_identical(.ai_digits_where("PARAMCD == \"BILI\""), "BILI")
  expect_identical(.ai_digits_where("PARAMCD EQ 'BILI'"), "BILI")
  expect_identical(.ai_digits_where("PARAMCD IN (\"ALT\", \"AST\")"), c("ALT", "AST"))
  expect_identical(.ai_digits_where("PARAMCD %in% c(\"ALT\", \"AST\")"), c("ALT", "AST"))
  expect_null(.ai_digits_where("PARAMCD == \"ALT\" & AVISIT == \"Week 2\""))
  expect_null(.ai_digits_where(NA_character_))
  expect_identical(.ai_digits_define(NA, "8.1")$digits, 1L)
  expect_identical(.ai_digits_define(NA, "8.")$digits, 0L)
  expect_true(is.na(.ai_digits_define(NA, "DATE9.")$digits))
  expect_identical(.ai_digits_define(2L, "8.1")$digits, 2L)
})

test_that("6-2-3-2-1 collected: a character result that holds numbers gives the digits as written, before the values", {
  d <- data.frame(PARAMCD = "A", AVAL = c(5, 5.1, 5.2, 5.3, 5.4, 5.5),
                  AVALC = c("5.0", "5.1", "5.2", "5.3", "5.4", "5.5"), stringsAsFactors = FALSE)
  r <- dg(d)
  expect_identical(r$source, "collected")
  expect_identical(r$digits, 1L)
  # (a few "<0.5" among the numbers do not spoil it; trailing zeros count)
  d <- data.frame(PARAMCD = "A", AVAL = rep(1, 20), AVALC = c("<0.5", rep("1.00", 19)), stringsAsFactors = FALSE)
  r <- dg(d)
  expect_identical(r$source, "collected")
  expect_identical(r$digits, 2L)
  # (a result that is words is no number: the values decide)
  d <- data.frame(PARAMCD = "A", AVAL = c(1, 2, 3, 4, 5, 6), AVALC = c("LOW", "NORMAL", "HIGH", "NORMAL", "LOW", "HIGH"),
                  stringsAsFactors = FALSE)
  r <- dg(d)
  expect_identical(r$source, "estimated")
  # (the define comes first)
  d <- data.frame(PARAMCD = "A", AVAL = c(5, 5.1, 5.2, 5.3, 5.4, 5.5),
                  AVALC = c("5.0", "5.1", "5.2", "5.3", "5.4", "5.5"), stringsAsFactors = FALSE)
  expect_identical(dg(d, vl_of("PARAMCD == \"A\"", digits = 2L))$source, "define")
})

test_that("6-2-3-2-1 one parameter in two units: each unit its own digits", {
  d <- data.frame(PARAMCD = "GLUC",
                  AVAL = c(5.5, 6.1, 5.9, 6.3, 6.0, 99, 105, 110, 98, 101),
                  AVALU = rep(c("mmol/L", "mg/dL"), each = 5), stringsAsFactors = FALSE)
  r <- dg(d)
  expect_identical(nrow(r), 2L)
  expect_identical(one(r, "GLUC", "mmol/L")$digits, 1L)
  expect_identical(one(r, "GLUC", "mg/dL")$digits, 0L)
  expect_match(paste(.ai_digits_text(cbind(dataset = "ADLB", variable = "AVAL", r, stringsAsFactors = FALSE)), collapse = "\n"),
               "GLUC [mg/dL] 0 (estimated, 100%), GLUC [mmol/L] 1 (estimated, 100%)", fixed = TRUE)
  # (the same unit all through: one row)
  d$AVALU <- "x"
  expect_identical(nrow(dg(d)), 1L)
})

test_that("6-2-3-2-1 the summary: the sample's lab gives ALT 0, AST 0, BILI 1, HGB 0, NEUT 2, PLAT 0; counts only", {
  def <- system.file("ai-sample", "define.xml", package = "tflplanner")
  skip_if(!nzchar(def), "no ai-sample")
  x <- list(adsl = tflspec::adsl, adlb = tflspec::adlb)
  s <- tfl_ai_adam_summary(x, define = def)
  r <- s$digits
  expect_identical(r$parameter, c("ALT", "AST", "BILI", "HGB", "NEUT", "PLAT"))
  expect_identical(r$digits, c(0L, 0L, 1L, 0L, 2L, 0L))
  expect_identical(r$source, c("define", "define", "define", "estimated", "define", "estimated"))
  txt <- format(s)
  expect_match(txt, "- ADLB AVAL: ALT 0 (define.xml, format 4.), AST 0 (define.xml, format 4.), BILI 1 (define.xml), HGB 0 (estimated, 100%), NEUT 2 (define.xml), PLAT 0 (estimated, 100%)", fixed = TRUE)
  # (without the define: all from the values, the same digits)
  s2 <- tfl_ai_adam_summary(x)
  expect_identical(s2$digits$digits, r$digits)
  expect_identical(unique(s2$digits$source), "estimated")
  # (the same data, the same bytes)
  expect_identical(format(tfl_ai_adam_summary(x, define = def)), txt)
  # (no subject, no value in the section)
  sec <- sub("^.*## Digits by parameter", "## Digits by parameter", txt)
  expect_false(grepl(tflspec::adlb$USUBJID[[1L]], sec, fixed = TRUE))
})

test_that("6-2-3-2-1 a dataset without parameters has no section", {
  s <- tfl_ai_adam_summary(list(adsl = tflspec::adsl))
  expect_identical(nrow(s$digits), 0L)
  expect_false(grepl("Digits by parameter", format(s), fixed = TRUE))
})
