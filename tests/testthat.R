library(testthat)
library(tflplanner)

# (s1/check-memory only: which file runs, and what its process holds)
LogR <- R6::R6Class("LogR", inherit = testthat::Reporter, public = list(
  initialize = function(...) {
    super$initialize(...)
    self$capabilities$parallel_support <- TRUE
    self$capabilities$parallel_updates <- TRUE
  },
  start_file = function(file) self$say("start", file),
  end_file = function() self$say("end", ""),
  # what each result brings to this process, and which of its parts
  add_result = function(context, test, result) {
    size <- function(x) tryCatch(length(serialize(x, NULL)), error = function(e) NA) / 2^20
    n <- size(result)
    if (isTRUE(n > 0.5)) {
      parts <- c(vapply(unclass(result), size, 0), srcref = size(attr(result, "srcref")))
      parts <- sort(parts, decreasing = TRUE)[1:min(4, length(parts))]
      self$say("big", sprintf("%.1f MB %s | %s | %s | %s", n, class(result)[1L], substr(test, 1, 50),
                              paste(sprintf("%s %.1f", names(parts), parts), collapse = " "),
                              substr(gsub("\n", " ", conditionMessage(result)), 1, 150)))
    }
  },
  say = function(what, file) {
    f <- Sys.getenv("MEM_LOG")
    if (nzchar(f)) cat(format(Sys.time(), "%H:%M:%S"), what, file, "\n", file = f, append = TRUE)
  }))
flt <- Sys.getenv("MEM_FILTER")
test_check("tflplanner", filter = if (nzchar(flt)) flt, reporter = testthat::MultiReporter$new(
  reporters = list(testthat::CheckReporter$new(), LogR$new())))
