# An output's value equal to the one last sent is not sent again: the page
# keeps what it shows (and the ring goes off: the drawing is cancelled).  A
# value sent again is drawn anew by the browser, and binds every input in it
# anew, each saying its value back.
#
# `render`: a render function (shiny::renderUI(...) and the like).  What is
# compared is the finished value, as it would go to the page.
# `drawn_for`: a function giving what else the page's copy is for.  A value
# is sent again when this differs, though it is equal.  An output whose
# inputs a person changes needs it: the page then differs from what was
# sent, which is right after their own edit and wrong after an undo, a
# discard or the same study opened again -- say those here.
#
# The function made here holds what was last sent, so it is one session's:
# make it where the output is assigned.  After an error or a req() that
# emptied the output, the same value as before is sent again.  An output
# drawn anew by its parent needs nothing: the page puts the value it has
# into the new place
.send_if_new <- function(render, drawn_for = function() NULL) {
  was <- NULL
  new <- function(shinysession, name, ...) {
    value <- withCallingHandlers(
      render(shinysession, name, ...),
      # (a cancelled drawing leaves the page's; anything else empties it)
      error = function(e) if (!inherits(e, "shiny.output.cancel")) was <<- NULL)
    now <- list(value, shiny::isolate(drawn_for()))
    if (identical(now, was)) shiny::req(FALSE, cancelOutput = TRUE)
    was <<- now
    value
  }
  kept <- attributes(render)
  kept$srcref <- NULL
  attributes(new) <- kept
  new
}
