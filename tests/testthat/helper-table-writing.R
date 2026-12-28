# The kind of risky writing that is tflplanner's own (helper-risky-writing.R,
# tflplanner#1513): a planner's tables.  A report and the study are objects
# (`p$spec`); the tables are a view made from them, on their way out.  Counted:
# a planner's `$sheets`, `$ard`, `$lf`, `$outputs`, `$fig_designs`, `$setup`,
# read or assigned (`p$spec$outputs` and a report's `o$ard` are the objects'),
# and every call of .spec_sync() and tfl_ard_spec().  No new code goes through
# them.
.tables_of <- c("p", "x", "q", "x0", "p2", "body", "base", "planner")
.tables_names <- c("sheets", "ard", "lf", "outputs", "fig_designs", "setup")
.tables_places <- function(pd) {
  k <- which(pd$terminal)
  tok <- pd$token[k]
  text <- pd$text[k]
  n <- length(k)
  left <- c("", text[-n])
  right <- c(text[-1L], "")
  is_it <- (tok == "'$'" & left %in% .tables_of & right %in% .tables_names) |
    (tok == "SYMBOL_FUNCTION_CALL" & text %in% c(".spec_sync", "tfl_ard_spec"))
  k[is_it]
}
planner_kinds <- c(rw_kinds, list(tables = structure(.tables_places, whole = TRUE)))
planner_words <- c(rw_words, tables = "a planner's tables are read or written (sheets, ard, lf, outputs, fig_designs, setup, .spec_sync(), tfl_ard_spec()): use the report's or the study's object (.spec_now(), .spec_output(), .spec_set_report())")
