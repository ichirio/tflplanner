# What is typed in a template card's field stays when the card is drawn again
# (R/keep_typing.R): a page of two fields whose card comes back after each
# value, in headless Chrome.  Only when asked: TFLPLANNER_E2E=true.

test_that("text typed in a field stays over a drawing of its card, and is said once, when left", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("TFLPLANNER_E2E"), "true"), "TFLPLANNER_E2E is not true")
  skip_if_not_installed("chromote")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)), "no Chrome")
  base <- tempfile("keep-typing")
  dir.create(base)
  on.exit(unlink(base, recursive = TRUE), add = TRUE)
  log <- file.path(base, "said.txt")
  writeLines(.keep_typing_js, file.path(base, "keep.js"))
  dump(".text_unless_typed", file.path(base, "fill.R"), envir = asNamespace("tflplanner"))
  port <- httpuv::randomPort()
  code <- sprintf(paste(
    "library(shiny); source('%1$s/fill.R'); v <- reactiveValues(a = 'A0', b = 'B0', z = 0);",
    "ui <- fluidPage(tags$script(HTML(paste(readLines('%1$s/keep.js'), collapse = '\\n'))), uiOutput('tpl_card'), textInput('name', 'N', 'x_1'),",
    "  tags$script(HTML(\"$(document).on('shiny:value', function(e) {",
    "    if (/rp-keep/.test(JSON.stringify(e.value))) e.preventDefault(); });\")));",
    "server <- function(input, output, session) {",
    "  say <- function(n) observeEvent(input[[n]], {",
    "    if (identical(input[[n]], isolate(v[[n]]))) return();",
    "    cat(n, input[[n]], '\\n', file = '%2$s', append = TRUE); Sys.sleep(1); v[[n]] <- toupper(input[[n]]) });",
    "  say('a'); say('b');",
    "  observeEvent(input$z, { if (!identical(input$z, 'Z0')) v$z <- isolate(v$z) + 1 });",
    "  observeEvent(input$fill, { Sys.sleep(1.5); .text_unless_typed(session, 'name', 'x_2') });",
    "  observeEvent(input$name, cat('name', input$name, '\\n', file = '%2$s', append = TRUE), ignoreInit = TRUE);",
    "  kept <- 0;",
    "  output$tpl_card <- renderUI(if (v$z > kept) { kept <<- v$z; v$a; v$b;",
    "    HTML(paste('<!--rp-keep-->', kept)) } else tagList(textInput('z', 'Z', 'Z0', updateOn = 'blur'), textInput('a', 'A', v$a, updateOn = 'blur'),",
    "    textInput('b', 'B', v$b, updateOn = 'blur'))) };",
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
  enter <- function(id) js(sprintf("(() => { const e = document.getElementById('%s'); e.focus(); e.select(); })()", id))
  type <- function(text) b$Input$insertText(text = text)
  val <- function(id) js(sprintf("document.getElementById('%s').value", id))
  focus <- function() js("document.activeElement.id")

  invisible(b$Page$navigate(url, timeout_ = 60))
  expect_true(wait_for("document.getElementById('b') && window.Shiny && Shiny.setInputValue"))
  Sys.sleep(1)
  # a value, then at once text in the next field: the card comes back under it
  enter("a")
  type("one")
  enter("b")
  type("half ")
  expect_true(wait_for("document.getElementById('a').value === 'ONE'"))
  expect_identical(c(val("b"), focus()), c("half ", "b"))
  type("typed")
  Sys.sleep(2)
  expect_identical(c(val("b"), focus()), c("half typed", "b"))
  expect_identical(trimws(readLines(log)), "a one")
  # left: said, whole, and shown as the server took it
  js("document.activeElement.blur()")
  expect_true(wait_for("document.getElementById('b').value === 'HALF TYPED'"))
  expect_identical(trimws(readLines(log)), c("a one", "b half typed"))
  # a field that has the focus and nothing unsent: the server's value is shown
  enter("a")
  type("two")
  enter("b")
  expect_true(wait_for("document.getElementById('a').value === 'TWO'"))
  expect_identical(c(val("b"), focus()), c("HALF TYPED", "b"))
  # an answer that leaves the card on the page (after "z"), then at once one
  # that draws it: the field typed in now is kept, not the one before it
  enter("z")
  type("edit")
  enter("a")
  Sys.sleep(1)
  type("three")
  enter("b")
  type("again")
  expect_true(wait_for("document.getElementById('a').value === 'THREE'"))
  expect_identical(c(val("b"), focus()), c("again", "b"))
  # left for no field at all: the focus is not brought back
  js("document.activeElement.blur()")
  expect_true(wait_for("document.getElementById('b').value === 'AGAIN'"))
  expect_identical(js("document.activeElement === document.body"), TRUE)
  # a name the app puts in by itself: over the text it knows, and said back;
  # not over one typed while it was busy
  unlink(log)
  js("Shiny.setInputValue('fill', 1)")
  expect_true(wait_for("document.getElementById('name').value === 'x_2'"))
  Sys.sleep(1)
  js("Shiny.setInputValue('fill', 2)")
  enter("name")
  type("mine")
  Sys.sleep(4)
  expect_identical(val("name"), "mine")
  expect_identical(trimws(readLines(log)), c("name x_2", "name mine"))
})
