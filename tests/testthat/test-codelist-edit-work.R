# The work of one edit of a code list and the save after it, counted: the
# screens ask for the codelists rows alone (R/rows_view.R), not the report's
# content before and after it.

counted <- function(fn, expr) {
  n <- 0L
  suppressMessages(trace(fn, tracer = function() n <<- n + 1L,
                         where = asNamespace("tflspec"), print = FALSE))
  on.exit(suppressMessages(untrace(fn, where = asNamespace("tflspec"))), add = TRUE)
  force(expr)
  n
}

test_that("a code list edit and a save say no item on the sheets again", {
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  r <- "14.1.3"
  new <- NULL
  said <- resolved <- NULL
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    session$setInputs(target = r, nav = "make", step = "page")
    session$setInputs(cl21_open = 1, cl21_all = TRUE)
    w <- jsonlite::fromJSON(output[["cl21_hot"]], simplifyVector = FALSE)$x
    hdr <- unlist(w$colHeaders)
    j <- match("label", hdr)
    data <- w$data
    old <- data[[1L]][[j]]
    data[[1L]][[j]] <- "Edited"
    v <- list(list(data = data,
                   changes = list(event = "afterChange", changes = list(list(0L, "label", old, "Edited"))),
                   params = list(planner_key = w$planner_key, rClass = "data.frame",
                                 rColHeaders = as.list(hdr), rColClasses = w$rColClasses,
                                 rDataDim = list(length(data), length(hdr)))))
    names(v) <- "cl21_hot"
    said <<- counted(".sheets_said", {
      resolved <<- counted("tfl_resolve_output", {
        do.call(session$setInputs, v)
        session$setInputs(save = 1)
      })
    })
    new <<- sheet_rows(rv$p, "codelists", r)
  })
  expect_true("Edited" %in% new$label)
  expect_identical(said, 0L)
  expect_lte(resolved, 61L)
})

