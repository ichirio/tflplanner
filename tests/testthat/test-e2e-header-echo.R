# A field of the column header's grid drawn by the server says nothing back
# (R/keep_typing.R); one typed in before says what it holds when drawn again,
# in headless Chrome.  Only when asked: TFLPLANNER_E2E=true.

test_that("the header's fields drawn are no inputs; one typed in before is", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("TFLPLANNER_E2E"), "true"), "TFLPLANNER_E2E is not true")
  skip_if_not_installed("chromote")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)), "no Chrome")
  base <- tempfile("header-echo")
  dir.create(base)
  on.exit(unlink(base, recursive = TRUE), add = TRUE)
  writeLines(.keep_typing_js, file.path(base, "keep.js"))
  port <- httpuv::randomPort()
  # a grid drawn again at each press of the button; `said`: the names of the
  # grid's fields the server has had a value of
  code <- sprintf(paste(
    "library(shiny);",
    "ui <- fluidPage(tags$script(HTML(paste(readLines('%1$s/keep.js'), collapse = '\\n'))),",
    "  actionButton('again', 'again'), uiOutput('grid'), textOutput('said'));",
    "server <- function(input, output, session) {",
    "  output$grid <- renderUI({ input$again;",
    "    tags$div(class = 'rp-hgrid-wrap', `data-n` = paste0('n', as.integer(input$again)),",
    "      textAreaInput('h_text', NULL, 'Stub'),",
    "      selectInput('h_align', NULL, c('', 'left'), selected = '', selectize = FALSE),",
    "      checkboxInput('h_bold', 'bold', TRUE)) });",
    "  output$said <- renderText({",
    "    v <- list(h_text = input$h_text, h_align = input$h_align, h_bold = input$h_bold);",
    "    paste(c('said', names(Filter(Negate(is.null), v))), collapse = ' ') }) };",
    "runApp(shinyApp(ui, server), port = %2$dL, launch.browser = FALSE)"),
    normalizePath(base, "/"), port)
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
  drawn <- function(n) wait_for(sprintf("document.querySelector('[data-n=n%d] .shiny-bound-input')", n))
  said <- function() js("document.getElementById('said').textContent")

  invisible(b$Page$navigate(url, timeout_ = 60))
  expect_true(drawn(0L))
  Sys.sleep(1)
  expect_identical(said(), "said")
  js("document.getElementById('h_text').focus()")
  b$Input$insertText(text = " typed")
  js("document.getElementById('h_text').blur()")
  expect_true(wait_for("document.getElementById('said').textContent.includes('h_text')"))
  # drawn again: the field typed in says the text it is drawn with, the others
  # nothing
  js("document.getElementById('again').click()")
  expect_true(drawn(1L))
  Sys.sleep(1)
  expect_identical(said(), "said h_text")
  js("document.getElementById('h_bold').click()")
  expect_true(wait_for("document.getElementById('said').textContent.includes('h_bold')"))
})
