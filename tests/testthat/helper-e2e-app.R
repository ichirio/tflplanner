# The browser tests start the app in an R of its own.  If the test's R is
# killed from outside, its on.exit() does not run and that app stays (0.8 GB
# each).  This code, put in front of the app's, ends the app when the test's R
# is gone, checked every 5 s.  ps, not tools::pskill(pid, 0L): on Windows pskill
# ends the process whatever the signal.
.e2e_guard_code <- function(pid = Sys.getpid()) {
  sprintf(paste("w <- function() {",
                "if (!isTRUE(tryCatch(ps::ps_is_running(ps::ps_handle(%dL)), error = function(e) FALSE))) quit('no');",
                "later::later(w, 5) }; w();"), as.integer(pid))
}
