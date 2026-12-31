# The kind of risky writing that is tflplanner's own (helper-risky-writing.R,
# tflplanner#1513): a planner's tables.  A report and the study are objects
# (`p$spec`); the tables are a view made from them, on their way out.  Counted:
# a planner's `$sheets`, `$ard`, `$lf`, `$outputs`, `$fig_designs`, `$setup`,
# read or assigned (`p$spec$outputs` and a report's `o$ard` are the objects'),
# and every call of .spec_sync() and tfl_ard_spec().  No new code goes through
# them.  Counted besides, on their own (`table_writes`): the places that write
# into them -- an assignment to one, or a call of set_sheet_rows() --.  The rows
# are made from the objects in one place; that place says so (`# safe: ...`).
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
.table_writes_places <- function(pd) {
  k <- which(pd$terminal)
  text <- pd$text[k]
  tok <- pd$token[k]
  names_of <- c(.tables_names, "study")
  # what is assigned to, up to where it is cut to size: p$sheets$cells[i, "x"]
  into <- lapply(which(tok == "LEFT_ASSIGN"), function(a) {
    kin <- which(pd$parent == pd$parent[k[a]])
    if (!length(kin) || pd$parent[k[a]] == 0L) return(integer())
    at <- which(k >= 1L & pd$line1[k] * 1e4 + pd$col1[k] >= pd$line1[kin[1L]] * 1e4 + pd$col1[kin[1L]] & seq_along(k) < a)
    if (!length(at)) return(integer())
    open <- c(`[` = 1L, `[[` = 2L, `]` = -1L)[text[at]]
    open <- cumsum(ifelse(is.na(open), 0L, open))
    j <- which(text[at] %in% .tables_of)
    hit <- vapply(j, function(i) {
      s <- text[at[-seq_len(i)]]
      isTRUE(open[i] == 0L && ((s[1L] %in% "$" && s[2L] %in% names_of) ||
                                 (s[1L] %in% "[[" && gsub("[\"']", "", s[2L]) %in% names_of)))
    }, NA)
    k[at[j[hit]]][seq_len(any(hit))]
  })
  sort(c(unlist(into), k[tok == "SYMBOL_FUNCTION_CALL" & text == "set_sheet_rows"]))
}
planner_kinds <- c(rw_kinds, list(tables = structure(.tables_places, whole = TRUE),
                                  table_writes = structure(.table_writes_places, whole = TRUE)))
planner_words <- c(rw_words, tables = "a planner's tables are read or written (sheets, ard, lf, outputs, fig_designs, setup, .spec_sync(), tfl_ard_spec()): use the report's or the study's object (.spec_now(), .spec_output(), .spec_set_report())",
                   table_writes = "a planner's rows are written (an assignment into sheets, ard, lf, outputs, fig_designs, setup, study, or set_sheet_rows()): write the report's or the study's object (.spec_set_item(), .spec_set_report(), .pgs_set_line(), .set_toc_key()); the rows follow")
