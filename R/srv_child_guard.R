# A child R that has loaded other packages than this session says it on the
# screen (8-7-4-2): looked at while the app runs
.srv_child_guard <- function() {
  shiny::observe({
    shiny::invalidateLater(3000)
    .guard_say(.guard_poll())
  })
}
