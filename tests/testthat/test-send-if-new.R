# .send_if_new(): a value equal to the one the page has is not sent.

# what one asking of the output gives: the value sent, or "kept" (cancelled).
# Asked once, then looked at: an expectation may work its argument out twice
asked <- function(render, session) {
  tryCatch(shiny::withReactiveDomain(session, render(session, "x")),
           shiny.output.cancel = function(e) "kept")
}
sent <- function(value) as.character(value$html)

test_that("the same value is not sent again; a changed one is", {
  session <- shiny::MockShinySession$new()
  say <- "one"
  out <- .send_if_new(shiny::renderUI(shiny::p(say)))
  expect_s3_class(out, "shiny.render.function")
  value <- asked(out, session)
  expect_match(sent(value), "one")
  expect_identical(asked(out, session), "kept")
  say <- "two"
  value <- asked(out, session)
  expect_match(sent(value), "two")
})

test_that("an error or a req() that empties the output: the value is sent again; a cancel keeps it", {
  session <- shiny::MockShinySession$new()
  say <- "one"
  out <- .send_if_new(shiny::renderUI({
    if (say == "stop") stop("broken")
    if (say == "empty") shiny::req(FALSE)
    if (say == "wait") shiny::req(FALSE, cancelOutput = TRUE)
    shiny::p(say)
  }))
  asked(out, session)
  for (off in c("stop", "empty")) {
    say <- off
    expect_error(asked(out, session))
    say <- "one"
    value <- asked(out, session)
    expect_match(sent(value), "one")
  }
  say <- "wait"
  expect_identical(asked(out, session), "kept")
  say <- "one"
  expect_identical(asked(out, session), "kept")
})

test_that("drawn for something else, the same value is sent again; each session's own", {
  session <- shiny::MockShinySession$new()
  report <- "a"
  make <- function() .send_if_new(shiny::renderUI(shiny::textInput("t", "t", "x")),
                                  drawn_for = function() report)
  out <- make()
  asked(out, session)
  expect_identical(asked(out, session), "kept")
  report <- "b"
  value <- asked(out, session)
  expect_match(sent(value), "input")
  # (another session's output starts with nothing kept)
  value <- asked(make(), shiny::MockShinySession$new())
  expect_match(sent(value), "input")
})
