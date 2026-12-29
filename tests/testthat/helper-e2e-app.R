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

# The study saved as a user does, and the save over: the button that said
# "Saving..." is gone and a new one can be pressed, as after every press, with
# files written or none.  `js`, `wait_for`: the test's own.
.e2e_save <- function(js, wait_for) {
  js("(() => { const b = document.querySelector('#save'); b.dataset.pressed = '1'; b.click(); return true; })()")
  testthat::expect_true(wait_for("$('#save').length && !$('#save')[0].dataset.pressed && !$('#save').prop('disabled')", 60),
                        info = "the save ended")
}
