# The review's rules, one case each: one change to the clean study of
# helper-review-data.R (`edit`) and the row the review must give for it
# (`rule`, `output_id`, `sheet`, `row`, `field`).  test-review-data.R fails
# for a rule of this package's catalog that needs the data or the ARD run
# and that no case here expects.  (Moved from tflspec's review-cases.R.)
# `facts`: arguments of tfl_data_facts(); `ard`: the reports' ARD facts.
rc <- function(rule, edit, output_id, sheet, row, field, level = NULL,
               facts = list(), ard = NULL, data = TRUE) {
  list(rule = rule, edit = edit, output_id = output_id, sheet = sheet,
       row = row, field = field, level = level, facts = facts, ard = ard,
       data = data)
}
# ARD facts of T-1 as the clean study's ARD would have them
ard_t1 <- function(stats = c("N", "mean", "sd", "n", "p"), groups = list(TRT01A = c("Drug", "Placebo")),
                   conditions = NULL) {
  list(`T-1` = list(groups = groups,
                    variables = list(AGE = list(levels = character(), stats = c("N", "mean", "sd"), contexts = "continuous"),
                                     SEX = list(levels = c("F", "M"), stats = c("n", "p"), contexts = "categorical")),
                    stats = stats, conditions = conditions))
}

list(
  rc("C02", function(s) {
       s$spec$codelists <- rbind(s$spec$codelists,
         data.frame(output_id = "T-1", variable = "SEX", value = "U", order = 3))
       s
     }, "T-1", "codelists", "SEX / U", "value"),
  rc("C03", function(s) { s$data$ADSL$SEX[1] <- "U"; s },
     "T-1", "codelists", "SEX", "value", level = "error"),
  rc("C05", function(s) s, "T-1", "codelists", "SEX", "value",
     facts = list(max_levels = 1L)),
  rc("A01", function(s) { s$ard$analyses$by[2] <- "TRT01X"; s },
     "T-1", "analyses", "AGE", "by", level = "error"),
  rc("A02", function(s) { s$ard$populations$where <- 'SAFFX == "Y"'; s },
     NA, "populations", "SAF", "where", level = "error"),
  rc("A03", function(s) { s$ard$analysis_data$where[3] <- 'TRTEMFL == "Z"'; s },
     "T-2", "analyses", "TEAE", "data"),
  rc("A04", function(s) { s$data$ADSL$SAFFL[7] <- "No"; s },
     NA, "populations", "SAF", "where"),
  rc("A05", function(s) { s$ard$analyses$variables[2] <- "SEX"; s },
     "T-1", "analyses", "AGE", "method"),
  rc("A16", function(s) { s$ard$populations$derive <- "SEX = tolower(SEX)"; s },
     NA, "populations", "SAF", "derive"),
  rc("A17", function(s) s, "T-1", "analyses", "AGE", "", level = "error",
     ard = ard_t1(conditions = data.frame(
       output_id = "T-1", analysis_id = "AGE", variable = "AGE", groups = "",
       level = "error", message = "no data", statistics = "mean")),
     data = FALSE),
  rc("T06", function(s) s, "T-1", "cells", "continuous /  / Mean (SD)", "template",
     ard = ard_t1(stats = c("N", "mean", "n", "p")), data = FALSE),
  rc("T07", function(s) s, "T-1", "tables", "", "cols",
     ard = ard_t1(groups = list(ARM = c("A", "B"))), data = FALSE),
  rc("T08", function(s) {
       s$spec$variables$levels <- c(NA, "F | M | U")
       s
     }, "T-1", "variables", "SEX", "levels", ard = ard_t1(), data = FALSE),
  rc("L02", function(s) { s$listings$listing_cols$vars[2] <- "AETERM"; s },
     "L-1", "listing_cols", "2", "vars", level = "error")
)
