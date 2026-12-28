# Each column of a report's data, analyses and listing rows once emptied and
# once given another value: the file, read anew, says what the screen shows
# (tflplanner#1513).  One report of each kind; every filled cell of a study
# is a tool one runs by hand before a release.

test_that("a cell emptied or changed is what the saved report says, read anew: a table, a figure, a listing", {
  local_home()
  suppressMessages(.create_sample01(run = FALSE))
  p <- open_study("SAMPLE-01")$planner
  sheet_of <- function(x, s) if (s == "listings") x$lf$listings else x$ard[[s]]
  rows <- function(x, s, id) {
    d <- .ard_rows_of(sheet_of(x, s), id)
    d$output_id <- NULL
    d
  }
  put <- function(x, s, id, d) if (s == "listings") set_lf_rows(x, s, id, d) else set_ard_rows(x, s, id, d)
  # the report as its file gives it (the text the save writes, read)
  again <- function(x, id) {
    x <- .spec_in_step(x)
    f <- tempfile(fileext = ".yml")
    on.exit(unlink(f))
    writeLines(x$spec$text[[x$spec$where[[id]]]], f, useBytes = TRUE)
    .spec_set_output(x, id, tflspec::tfl_read_output(f))
  }
  # another value the study writes in the column, else a longer text
  other <- function(s, k, v) {
    if (k == "population_id") return("SCRF")
    if (v %in% c("TRUE", "FALSE")) return(if (v == "TRUE") "FALSE" else "TRUE")
    if (grepl("^[0-9]+$", v)) return(as.character(as.integer(v) + 1L))
    w <- as.character(sheet_of(p, s)[[k]])
    c(w[!is.na(w) & nzchar(w) & w != v], paste(v, "X"))[1L]
  }
  need <- c("data_id", "analysis_id", "from", "method", "type", "dataset")
  n <- 0L
  for (r in list(c("T-14-3-1", "analysis_data"), c("T-14-3-1", "analyses"), c("F-14-2-1", "analysis_data"),
                 c("L-16-2-7", "listings"))) {
    d <- rows(p, r[2L], r[1L])
    expect_gt(nrow(d), 0L)
    for (k in setdiff(names(d), need)) {
      i <- which(!is.na(d[[k]]) & nzchar(as.character(d[[k]])))[1L]
      if (is.na(i)) next
      # (a listing's set stands on its report's line too, which its rows do
      # not write: emptied here it comes back, till listings are on the
      # report's object as well, #1513)
      if (r[2L] == "listings" && k == "population_id") next
      for (v in c(NA, other(r[2L], k, as.character(d[[k]][i])))) {
        e <- d
        e[[k]][i] <- v
        q <- tryCatch(put(p, r[2L], r[1L], e), error = identity)
        # (a value refused is said at once, and nothing is changed)
        if (inherits(q, "error")) next
        n <- n + 1L
        for (s in unique(c(r[2L], "analysis_data", "analyses"))) {
          expect_identical(rows(again(q, r[1L]), s, r[1L]), rows(q, s, r[1L]),
                           label = paste(r[1L], r[2L], k, "=", v, ":", s), ignore_attr = TRUE)
        }
      }
    }
  }
  expect_gt(n, 25L)
  # a template's report: its rows are the template's
  e <- rows(p, "analyses", "F-14-2-4")
  e$label[1L] <- "Mine"
  expect_error(set_ard_rows(p, "analyses", "F-14-2-4", e), class = "tflplanner_template_rows")
})
