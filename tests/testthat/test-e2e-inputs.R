# The page's inputs reach the server, all of them and in order, with no
# empty update (.updating_js drops shiny 1.11-1.16's empty sends): a plain
# shiny page with the app's script, in headless Chrome.  Not on CRAN, not
# without Chrome and chromote, and only when asked: TFLPLANNER_E2E=true.

test_that("inputs set in the page arrive in order, and no empty update is sent", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("TFLPLANNER_E2E"), "true"), "TFLPLANNER_E2E is not true")
  skip_if_not_installed("chromote")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)), "no Chrome")
  `%||%` <- function(a, b) if (is.null(a)) b else a
  base <- tempfile("tflplanner-e2e")
  dir.create(base)
  on.exit(unlink(base, recursive = TRUE), add = TRUE)
  log <- file.path(base, "got.txt")
  port <- httpuv::randomPort()
  # (a form of 30 inputs drawn again on a click: each bound anew)
  code <- sprintf(paste(
    "library(shiny); js <- tflplanner:::.updating_js;",
    "ui <- fluidPage(tags$script(HTML(js)), actionButton('again', 'again'), uiOutput('form'));",
    "server <- function(input, output, session) {",
    "  output$form <- renderUI({ input$again; lapply(1:30, function(i) textInput(paste0('f', i), NULL, 'x')) });",
    "  for (nm in c('a', 'b', 'c')) local({ n <- nm; observeEvent(input[[n]], cat(n, input[[n]], '\\n', file = '%s', append = TRUE)) })",
    "};",
    "runApp(shinyApp(ui, server), port = %dL, launch.browser = FALSE)"),
    normalizePath(log, "/", FALSE), port)
  code <- paste(.e2e_guard_code(), code)
  app <- processx::process$new(file.path(R.home("bin"), "Rscript"), c("-e", code),
                               env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
                               stdout = "|", stderr = "2>&1")
  on.exit(app$kill(), add = TRUE)
  url <- sprintf("http://127.0.0.1:%d", port)
  up <- FALSE
  for (i in 1:60) {
    if (!app$is_alive()) break
    up <- tryCatch({
      con <- url(url)
      ok <- tryCatch({ readLines(con, n = 1L, warn = FALSE); TRUE }, finally = close(con))
      ok
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (up) break
    Sys.sleep(1)
  }
  skip_if_not(up, "the app did not start")
  b <- chromote::ChromoteSession$new(width = 1280, height = 900)
  on.exit(try(b$close(), silent = TRUE), add = TRUE)
  js <- function(code, timeout = 60) {
    r <- b$Runtime$evaluate(code, awaitPromise = TRUE, returnByValue = TRUE, timeout_ = timeout)
    if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% "error")
    r$result$value
  }
  b$Page$navigate(url, timeout_ = 60)
  ok <- js(paste0("(async () => { const t0 = Date.now(); while (Date.now() - t0 < 30000) {",
                  " if (window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected() &&",
                  " document.getElementById('f30')) return true;",
                  " await new Promise(r => setTimeout(r, 200)); } return false; })()"))
  skip_if_not(isTRUE(ok), "the page did not connect")
  # every message sent counted; the form drawn again; three inputs in a row
  res <- js(paste0("(async () => { const ws = Shiny.shinyapp.$socket; const send = ws.send.bind(ws);",
                   " let empty = 0, sent = 0; ws.send = m => { sent++;",
                   " if (/\"method\":\"update\",\"data\":\\{\\}/.test(m)) empty++; return send(m); };",
                   " document.getElementById('again').click();",
                   " await new Promise(r => setTimeout(r, 2000));",
                   " Shiny.setInputValue('a', 1); Shiny.setInputValue('b', 2); Shiny.setInputValue('c', 3);",
                   # (an event's input sends the batch waiting with it: after a pause)
                   " await new Promise(r => setTimeout(r, 600));",
                   " Shiny.setInputValue('a', 4, {priority: 'event'});",
                   " await new Promise(r => setTimeout(r, 2000));",
                   " return {empty: empty, sent: sent, guard: !!Shiny.shinyapp.rpNoEmpty,",
                   " version: Shiny.version}; })()"))
  for (i in 1:20) if (file.exists(log) && length(readLines(log)) >= 4L) break else Sys.sleep(0.5)
  got <- trimws(readLines(log))
  expect_identical(got, c("a 1", "b 2", "c 3", "a 4"))
  # (the versions with the fault: dropped; a newer one is left as it is)
  if (grepl("^1[.]1[1-6][.]", res$version)) {
    expect_true(res$guard)
    expect_identical(res$empty, 0L)
  }
})
