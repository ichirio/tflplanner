# Edits that wait a moment before they are written (a form's fields, taken
# together once the typing pauses), and the one step that takes in what
# waits: before a save, and before another report is opened, so that an edit
# is written into the report it was made in, and into the save after it.

# `value` (a reactive: what a form's fields say) given to `apply` once it
# has not changed for `ms` milliseconds, or at .waiting_take().  `drawn`
# (a reactive) changes with each drawing of the form: what a drawing says
# first is no edit, so it is never taken in early.
.waiting <- function(session, value, apply, ms, drawn) {
  e <- new.env(parent = emptyenv())
  later <- shiny::debounce(value, ms)
  shiny::observeEvent(later(), {
    v <- later()
    e$last <- list(v)
    e$drawn <- drawn()
    # (taken in already: once is enough)
    taken <- identical(e$taken, list(v))
    e$taken <- NULL
    if (!taken) apply(v)
  })
  take <- function() {
    # (a form not drawn, or not for this report: nothing waits)
    v <- tryCatch(list(value()), shiny.silent.error = function(err) NULL)
    if (is.null(v) || identical(v, e$last) || !identical(drawn(), e$drawn)) return()
    e$last <- e$taken <- v
    # (what cannot be written is said by the form; the save goes on)
    tryCatch(apply(v[[1L]]), shiny.silent.error = function(err) NULL)
  }
  session$userData$waiting <- c(session$userData$waiting, take)
  invisible(take)
}

.waiting_take <- function(session) {
  shiny::isolate(for (f in session$userData$waiting) f())
  invisible()
}

# A reactive value that says its `value()` (a function of reactives) only when
# it is another than it said last.  A form drawn from it is drawn again for
# that alone, not for every change of the study that its reactives read (a
# plain reactive tells its readers at each one: the form came back with new
# field ids under what was being typed).  Made before the readers' flush
# (`priority`), so they see the new value in the same one.
.changed_only <- function(value, priority = 10000) {
  x <- shiny::reactiveVal(NULL)
  shiny::observe({
    now <- value()
    if (!identical(now, shiny::isolate(x()))) x(now)
  }, priority = priority)
  x
}
