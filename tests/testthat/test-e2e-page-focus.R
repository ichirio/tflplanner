# The page form drawn again takes the focus back to its own field only
# (R/page_form.R): a field outside the form that is typed in keeps the focus
# and its text, in headless Chrome.  Only when asked: TFLPLANNER_E2E=true.

test_that("the page form drawn again leaves the focus where the user types", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("TFLPLANNER_E2E"), "true"), "TFLPLANNER_E2E is not true")
  skip_if_not_installed("chromote")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)), "no Chrome")
  base <- tempfile("page-focus")
  dir.create(base)
  on.exit(unlink(base, recursive = TRUE), add = TRUE)
  writeLines(.page_form_js, file.path(base, "page.js"))
  port <- httpuv::randomPort()
  # the description's text draws the form again, as the page step does
  code <- sprintf(paste(
    "library(shiny);",
    "ui <- fluidPage(tags$script(HTML('function rpScrollY() { return 0; } function rpScrollTo(y) {}')),",
    "  tags$script(HTML(paste(readLines('%1$s/page.js'), collapse = '\\n'))),",
    "  textInput('description', 'D', ''), uiOutput('page_form'));",
    "server <- function(input, output, session) {",
    "  output$page_form <- renderUI({ input$description; input$pg_edit;",
    "    tags$div(`data-pg-target` = 'r', `data-n` = paste0('n', nchar(input$description)),",
    "      tags$input(type = 'text', class = 'pg-in', id = 'foot', `data-key` = 'footnotes:1:left', value = 'F')) }) };",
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
  drawn <- function(n) wait_for(sprintf("document.querySelector('[data-n=n%d]')", n))
  val <- function(id) js(sprintf("document.getElementById('%s').value", id))
  focus <- function() js("document.activeElement.id")

  invisible(b$Page$navigate(url, timeout_ = 60))
  expect_true(drawn(0L))
  # a field of the form, then the description: the form drawn again under it
  js("document.getElementById('foot').focus()")
  js("document.getElementById('description').focus()")
  b$Input$insertText(text = "one")
  expect_true(drawn(3L))
  Sys.sleep(0.5)
  expect_identical(focus(), "description")
  b$Input$insertText(text = "two")
  expect_identical(c(val("description"), val("foot")), c("onetwo", "F"))
  expect_true(drawn(6L))
  # the form's own field, drawn again while in focus: found again
  js("document.getElementById('foot').focus()")
  js("Shiny.setInputValue('pg_edit', 1); document.getElementById('foot').dataset.old = 'yes'")
  expect_true(wait_for("document.getElementById('foot') && !document.getElementById('foot').dataset.old"))
  Sys.sleep(0.5)
  expect_identical(focus(), "foot")
})
