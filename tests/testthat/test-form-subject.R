# A form's value counts only for the subject its form was shown for (8-7-8):
# the server's half.  The page's half, in a browser: test-e2e-form-subject.R.

# the values of one message from the page, into a testServer() session
fs_send <- function(session, ..., stamp, kind = "report", chosen = "", user = TRUE, text = FALSE) {
  v <- list(...)
  page <- list(userData = session$userData, sendCustomMessage = function(...) NULL,
               manageInputs = function(data, ...) do.call(session$setInputs, data))
  .form_values(lapply(names(v), function(n) list(n = n, v = v[[n]], k = kind, s = stamp, w = chosen,
                                                 u = as.integer(user), x = as.integer(text))), page, "rp_form_in")
}

test_that("a value of the report open is taken; a stale one changes nothing and is said (8-7-8, 8-7-8-1)", {
  home <- local_home()
  two_studies()
  s <- open_study("S1")
  s$planner <- add_output(s$planner, "C", process_code = "c <- 3", description = "third")
  save_study(s)
  shown <- character()
  local_mocked_bindings(showNotification = function(ui, ...) shown <<- c(shown, as.character(ui)), .package = "shiny")
  shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    label <- function(id) rv$p$outputs$description[match(id, rv$p$outputs$output_id)]
    session$setInputs(target = "A", nav = "make")
    session$setInputs(description = "first")
    fs_send(session, description = "mine", stamp = "S1|A", text = TRUE)
    expect_identical(label("A"), "mine")
    open_report(session, "C")
    before <- rv$p
    long <- strrep("x", 300)
    fs_send(session, description = long, stamp = "S1|A", text = TRUE)
    # (chosen on the page, not yet open here: no more A's either)
    fs_send(session, description = "late", stamp = "S1|C", chosen = "S1|A", text = TRUE)
    expect_identical(rv$p, before)
    expect_identical(session$userData$form_refusals$said, c(TRUE, TRUE))
    expect_identical(session$userData$form_refusals$stamp, c("S1|A", "S1|C"))
    expect_match(shown[length(shown) - 1L], "report A, .*What you typed: x{200} [.]{3}$")
    # a control's own word when it is drawn: dropped, not said
    n <- length(shown)
    fs_send(session, description = "drawn", stamp = "S1|A", user = FALSE)
    expect_identical(rv$p, before)
    expect_length(shown, n)
    expect_identical(session$userData$form_refusals$said[3L], FALSE)
  })
})

test_that("a refused press fires nothing, twice pressed or repeated; a right one fires each time (8-7-8-1)", {
  fired <- 0L
  shiny::testServer(function(input, output, session) {
    now <- shiny::reactiveVal("S|A")
    session$userData$now <- now
    .form_subject_server(session, list(report = now), identity)
    shiny::observeEvent(input$b_card_remove, fired <<- fired + 1L)
    shiny::observeEvent(input$go, fired <<- fired + 100L)
  }, {
    session$setInputs(z = 1)
    press <- list(path = "2", t = 1)
    fs_send(session, b_card_remove = press, stamp = "S|A")
    fs_send(session, b_card_remove = press, stamp = "S|A")
    expect_identical(fired, 2L)
    fs_send(session, `go:shiny.action` = 1L, stamp = "S|A")
    expect_identical(fired, 102L)
    session$userData$now("S|B")
    session$flushReact()
    for (i in 1:2) {
      fs_send(session, b_card_remove = press, stamp = "S|A")
      fs_send(session, `go:shiny.action` = 2L, stamp = "S|A")
    }
    expect_identical(fired, 102L)
    expect_identical(nrow(session$userData$form_refusals), 4L)
    # the report's number changed: its form is drawn again, and counts then
    session$userData$now("S|B2")
    fs_send(session, b_card_remove = press, stamp = "S|B")
    expect_identical(fired, 102L)
    fs_send(session, b_card_remove = press, stamp = "S|B2")
    expect_identical(fired, 103L)
  })
})

test_that("values keep the type Shiny's own handlers give them", {
  got <- list()
  page <- list(userData = list(form_subject = list(study = function() "S")), sendCustomMessage = function(...) NULL,
               manageInputs = function(data, ...) got <<- data)
  v <- list(`d:shiny.date` = "2027-01-04", `n:shiny.number` = 3, `m:shiny.number` = NULL, `a:shiny.action` = 2L,
            tick = TRUE, many = list("a", "b"), none = NULL)
  .form_values(lapply(names(v), function(n) list(n = n, v = v[[n]], k = "study", s = "S", w = "", u = 1L, x = 0L)),
               page, "rp_form_in")
  want <- utils::getFromNamespace("applyInputHandlers", "shiny")(v, page)
  expect_identical(got, want)
  expect_s3_class(got$d, "Date")
  expect_s3_class(got$a, "shinyActionButtonValue")
  expect_identical(got$many, c("a", "b"))
})

test_that("switched off, the page is told no subject and nothing is stamped", {
  withr::local_options(tflplanner.form_subject = FALSE)
  shiny::testServer(function(input, output, session) {
    .form_subject_server(session, list(report = function() "S|A"), identity)
  }, expect_null(session$userData$form_subject))
})

test_that("the study opened from the list while a field is open: its text is the study's before (8-7-8)", {
  local_home()
  two_studies()
  shiny::testServer(server_for("S1"), {
    session$setInputs(nav = "study")
    was <- .form_subject_now("study", session$userData)
    expect_identical(was, "S1")
    session$userData$rv$study <- open_study("S2")
    session$flushReact()
    fs_send(session, m_title = "stale", kind = "study", stamp = was, text = TRUE)
    expect_null(input$m_title)
    expect_identical(session$userData$form_refusals$subject, "S2")
    fs_send(session, m_title = "right", kind = "study", stamp = "S2", text = TRUE)
    expect_identical(input$m_title, "right")
  })
})
