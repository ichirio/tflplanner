# One dialog at a time (.modal_scroll_js), in the browser: a dialog asked for
# while the one before is still coming up, stands or is closing takes its
# place.  Only when asked: TFLPLANNER_E2E=true.

dialog_page <- function(port) {
  ns <- asNamespace("tflplanner")
  ui <- bslib::page_fluid(
    theme = bslib::bs_theme(version = 5), shiny::tags$script(shiny::HTML(ns$.modal_scroll_js)),
    shiny::textInput("words", "Words"), shiny::textOutput("pressed"), shiny::div(style = "height: 3000px;"))
  server <- function(input, output, session) {
    pressed <- shiny::reactiveVal("")
    output$pressed <- shiny::renderText(pressed())
    show <- function(k) shiny::showModal(shiny::modalDialog(
      title = k, "text", easyClose = FALSE, footer = shiny::actionButton(paste0("ok_", k), "OK")), session = session)
    shiny::observeEvent(input$ask, {
      a <- input$ask
      pressed("")
      show("first")
      next_one <- function() {
        if (isTRUE(a$close)) shiny::removeModal(session = session)
        show("second")
      }
      if (a$gap < 0) next_one() else later::later(function() shiny::withReactiveDomain(session, next_one()), a$gap / 1000)
    })
    for (k in c("first", "second")) local({
      me <- k
      shiny::observeEvent(input[[paste0("ok_", me)]], {
        shiny::removeModal()
        pressed(me)
      })
    })
  }
  shiny::runApp(shiny::shinyApp(ui, server), port = port, launch.browser = FALSE)
}

test_that("of two dialogs asked for, the last one alone stands: its button closes it, and the page is free again", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("TFLPLANNER_E2E"), "true"), "TFLPLANNER_E2E is not true")
  skip_if_not_installed("chromote")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)), "no Chrome")
  base <- normalizePath(withr::local_tempdir("one-dialog"), "/")
  port <- httpuv::randomPort()
  dump("dialog_page", file.path(base, "page.R"))
  code <- paste(.e2e_guard_code(), sprintf("source('%s/page.R'); dialog_page(%dL)", base, port))
  app <- processx::process$new(file.path(R.home("bin"), "Rscript"), c("-e", code),
                               env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)))
  withr::defer(app$kill())
  url <- sprintf("http://127.0.0.1:%d", port)
  up <- FALSE
  for (i in 1:60) {
    up <- tryCatch({
      close(url(url, "r"))
      TRUE
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (up || !app$is_alive()) break
    Sys.sleep(1)
  }
  skip_if_not(up, "the app did not start")
  b <- chromote::ChromoteSession$new(width = 800, height = 600)
  withr::defer(try(b$close(), silent = TRUE))
  js <- function(x) {
    r <- b$Runtime$evaluate(x, awaitPromise = TRUE, returnByValue = TRUE, timeout_ = 60)
    if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description)
    r$result$value
  }
  wait_for <- function(cond) {
    isTRUE(js(sprintf("(async () => { for (let i = 0; i < 400; i++) { if (%s) return true;
      await new Promise(r => setTimeout(r, 25)); } return false; })()", cond)))
  }
  invisible(b$Page$navigate(url, timeout_ = 60))
  expect_true(wait_for("window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected() && window.bootstrap"))
  js("window.most = 0; window.errors = []; window.addEventListener('error', (e) => errors.push(e.message));
    (function f() { most = Math.max(most, document.querySelectorAll('.modal.show').length); requestAnimationFrame(f); })(); true")
  # the gap (ms; -1: in one answer of the server), and whether the first is closed by the server
  ways <- expand.grid(gap = c(-1, 0, 50, 100, 150, 300, 1000), close = c(FALSE, TRUE))
  for (i in seq_len(nrow(ways))) {
    way <- sprintf("gap %d, closed first %s", ways$gap[i], ways$close[i])
    js(sprintf("window.most = 0; Shiny.setInputValue('ask', {gap: %d, close: %s}, {priority: 'event'}); true",
               ways$gap[i], tolower(ways$close[i])))
    expect_true(wait_for("$('.modal.show .modal-title').text() === 'second'"), info = way)
    Sys.sleep(1)
    expect_identical(js("[$('.modal').length, $('#shiny-modal').length, $('.modal-backdrop').length, most].join(' ')"), "1 1 1 1", info = way)
    expect_true(js("(() => { const m = document.querySelector('.modal'); m.focus(); return m.contains(document.activeElement) && getComputedStyle(document.body).overflowY === 'hidden'; })()"), info = way)
    js("$('#ok_second').click(); true")
    expect_true(wait_for("$('#pressed').text() === 'second' && !$('.modal').length"), info = way)
    Sys.sleep(0.5)
    expect_identical(js("[$('.modal').length, $('.modal-backdrop').length, $('body').hasClass('modal-open'), getComputedStyle(document.body).overflowY].join(' ')"),
                     "0 0 false visible", info = way)
    # the field is under the mouse, and takes the text
    expect_true(js("(() => { const e = document.getElementById('words'), r = e.getBoundingClientRect(); e.value = ''; e.focus(); return document.elementFromPoint(r.left + 5, r.top + 5) === e; })()"), info = way)
    b$Input$insertText(text = "typed")
    expect_identical(js("document.getElementById('words').value"), "typed", info = way)
  }
  expect_identical(length(js("errors")), 0L, info = paste(unlist(js("errors")), collapse = " | "))
})
