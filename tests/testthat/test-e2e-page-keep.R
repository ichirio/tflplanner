# What is typed in a page field stays when the page form is drawn again under
# it (R/keep_typing.R, R/page_form.R): the first field's write draws the form
# again while the second is typed in; the second's text is there, with the
# focus, and is written when the field is left.  In headless Chrome.  Only
# when asked: TFLPLANNER_E2E=true.

test_that("text typed in a page field stays over a drawing of the form, and is written when left", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("TFLPLANNER_E2E"), "true"), "TFLPLANNER_E2E is not true")
  skip_if_not_installed("chromote")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)), "no Chrome")
  base <- tempfile("page-keep")
  dir.create(base)
  on.exit(unlink(base, recursive = TRUE), add = TRUE)
  log <- file.path(base, "said.txt")
  writeLines(.page_form_js, file.path(base, "page.js"))
  writeLines(.keep_typing_js, file.path(base, "keep.js"))
  writeLines(.builder_cards_js, file.path(base, "cards.js"))
  port <- httpuv::randomPort()
  # (a write takes a second, and the form comes back with the value as the
  # server has it: upper case; a text with "no" is refused: kept, marked, and
  # said again after each drawing, as the page step does)
  code <- sprintf(paste(
    "library(shiny); v <- reactiveValues(a = 'A0', b = 'B0'); no <- new.env();",
    "say <- function(session, k) session$sendCustomMessage('rp-field-problem',",
    "  list(id = paste0('f', k), msg = if (!is.null(no[[k]])) 'refused', value = no[[k]]));",
    "ui <- fluidPage(tags$script(HTML('function rpScrollY() { return 0; } function rpScrollTo(y) {}')),",
    "  tags$script(HTML(paste(readLines('%1$s/page.js'), collapse = '\\n'))),",
    "  tags$script(HTML(paste(readLines('%1$s/keep.js'), collapse = '\\n'))),",
    "  tags$script(HTML(paste(readLines('%1$s/cards.js'), collapse = '\\n'))),",
    "  uiOutput('page_form'));",
    "server <- function(input, output, session) {",
    "  observeEvent(input$pg_edit, { e <- input$pg_edit; k <- e$name;",
    "    if (identical(e$value, isolate(v[[k]]))) return();",
    "    cat(k, e$value, '\\n', file = '%2$s', append = TRUE); Sys.sleep(1);",
    "    no[[k]] <- if (grepl('no', e$value)) e$value; say(session, k);",
    "    if (is.null(no[[k]])) v[[k]] <- toupper(e$value) });",
    "  output$page_form <- renderUI({ session$onFlushed(function() for (k in ls(no)) if (!is.null(no[[k]])) say(session, k));",
    "    tags$div(`data-pg-target` = 'r',",
    "    tags$input(type = 'text', class = 'pg-in', id = 'fa', `data-key` = 'info:a', `data-kind` = 'info', `data-name` = 'a', value = v$a),",
    "    tags$input(type = 'text', class = 'pg-in', id = 'fb', `data-key` = 'info:b', `data-kind` = 'info', `data-name` = 'b', value = v$b)) }) };",
    "runApp(shinyApp(ui, server), port = %3$dL, launch.browser = FALSE)"),
    normalizePath(base, "/"), normalizePath(log, "/", mustWork = FALSE), port)
  code <- paste(.e2e_guard_code(), code)
  app <- processx::process$new(file.path(R.home("bin"), "Rscript"), c("-e", code),
                               env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)))
  on.exit(app$kill(), add = TRUE)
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
  on.exit(try(b$close(), silent = TRUE), add = TRUE, after = FALSE)
  js <- function(x) b$Runtime$evaluate(x, awaitPromise = TRUE, returnByValue = TRUE)$result$value
  wait_for <- function(cond) {
    js(sprintf("(async () => { for (let i = 0; i < 150; i++) { if (%s) return true;
       await new Promise(r => setTimeout(r, 100)); } return false; })()", cond))
  }
  field <- function(k) sprintf("document.querySelector('[data-key=\"info:%s\"]')", k)
  enter <- function(k) js(sprintf("(() => { const e = %s; e.focus(); e.select(); })()", field(k)))
  val <- function(k) js(sprintf("%s.value", field(k)))
  focus <- function() js("document.activeElement.getAttribute('data-key')")
  type <- function(text) b$Input$insertText(text = text)

  invisible(b$Page$navigate(url, timeout_ = 60))
  expect_true(wait_for(paste(field("b"), "&& window.Shiny")))
  Sys.sleep(1)
  # a value left, then at once text in the next field: the form comes back under it
  enter("a")
  type("one")
  enter("b")
  type("half ")
  expect_true(wait_for(sprintf("%s.value === 'ONE'", field("a"))))
  expect_identical(c(val("b"), focus()), c("half ", "info:b"))
  type("typed")
  expect_identical(c(val("b"), focus()), c("half typed", "info:b"))
  # left: written, whole
  js("document.activeElement.blur()")
  expect_true(wait_for(sprintf("%s.value === 'HALF TYPED'", field("b"))))
  # (a second one would be written after the first is shown)
  Sys.sleep(2.5)
  expect_identical(trimws(readLines(log)), c("a one", "b half typed"))

  # a refused text is the app's to show, not typed there: the next entry in
  # its field, made while the form comes back, is what stays
  enter("b")
  type("no 1")
  js("document.activeElement.blur()")
  expect_true(wait_for("document.querySelector('#fb.is-invalid')"))
  enter("a")
  type("two")
  enter("b")
  type("good")
  js("document.activeElement.blur(); document.activeElement === document.body")
  expect_true(wait_for(sprintf("%s.value === 'GOOD'", field("b"))))
  Sys.sleep(2.5)
  expect_identical(c(val("a"), val("b")), c("TWO", "GOOD"))
  expect_false(js("!!document.querySelector('#fb.is-invalid')"))
  # ... and is not put over a text being typed
  enter("b")
  type("no 2")
  js("document.activeElement.blur()")
  expect_true(wait_for("document.querySelector('#fb.is-invalid')"))
  enter("a")
  type("three")
  enter("b")
  type("half ")
  expect_true(wait_for(sprintf("%s.value === 'THREE'", field("a"))))
  Sys.sleep(1)
  expect_identical(c(val("b"), focus()), c("half ", "info:b"))
  type("done")
  js("document.activeElement.blur()")
  expect_true(wait_for(sprintf("%s.value === 'HALF DONE'", field("b"))))
  # a text refused after a drawing made before it: shown as typed, marked
  enter("a")
  type("four")
  enter("b")
  type("no 3")
  js("document.activeElement.blur()")
  expect_true(wait_for("document.querySelector('#fb.is-invalid')"))
  Sys.sleep(1.5)
  expect_identical(c(val("a"), val("b")), c("FOUR", "no 3"))
})
