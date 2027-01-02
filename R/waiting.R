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

# What is still to come in sight, by name: `due()` (reactive) TRUE while it
# waits or is being made.  Work behind, that nobody waits for, is not said
# here.
.in_sight <- function(session, name, due) {
  session$userData$in_sight[[name]] <- due
  invisible()
}

# The page's question whether its busy mark may go (.updating_js), answered
# once nothing in sight is still to come: after all the page said before, and
# after what was drawn.
.settle_server <- function(session) {
  asked <- shiny::reactiveVal(NULL)
  shiny::observeEvent(session$input$rp_settle, asked(session$input$rp_settle))
  shiny::observe({
    n <- asked()
    shiny::req(n)
    for (due in session$userData$in_sight) if (isTRUE(due())) return()
    asked(NULL)
    session$onFlushed(function() {
      if (!session$isClosed()) session$sendCustomMessage("rp-settled", list(n = n))
    }, once = TRUE)
  }, priority = -1000)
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
