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
  say = function(what, file) {
    f <- Sys.getenv("MEM_LOG")
    if (nzchar(f)) cat(format(Sys.time(), "%H:%M:%S"), what, file, "\n", file = f, append = TRUE)
  }))
test_check("tflplanner", reporter = testthat::MultiReporter$new(
  reporters = list(testthat::CheckReporter$new(), LogR$new())))
