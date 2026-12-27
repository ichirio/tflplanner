# A cell typed in while its grid is drawn again (R/keep_grid_cell.R): a grid
# in a card that comes back after each edit, in headless Chrome.  Only when
# asked: TFLPLANNER_E2E=true.

test_that("a cell typed in stays open over a drawing of its grid, and the old drawing says nothing more", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("TFLPLANNER_E2E"), "true"), "TFLPLANNER_E2E is not true")
  skip_if_not_installed("chromote")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)), "no Chrome")
  base <- tempfile("keep-grid-cell")
  dir.create(base)
  on.exit(unlink(base, recursive = TRUE), add = TRUE)
  log <- file.path(base, "said.txt")
  writeLines(.keep_grid_cell_js, file.path(base, "keep.js"))
  port <- httpuv::randomPort()
  # (an edit of `order` puts the rows in that order and numbers them anew)
  code <- sprintf(paste(
    "library(shiny); library(rhandsontable);",
    "v <- reactiveVal(data.frame(value = c('A', 'B', 'C'), label = c('a', 'b', 'c'), order = c('1', '2', '3')));",
    "ui <- fluidPage(tags$script(HTML(paste(readLines('%1$s/keep.js'), collapse = '\\n'))), uiOutput('card'), tags$p(id = 'away', 'x'), rHandsontableOutput('flat'));",
    "server <- function(input, output, session) {",
    "  output$card <- renderUI({ v(); rHandsontableOutput('grid') });",
    "  draw <- function() renderRHandsontable(hot_col(rhandsontable(v(), useTypes = FALSE), 'value', readOnly = TRUE));",
    "  output$grid <- draw(); output$flat <- draw();",
    "  for (id in c('grid', 'flat')) local({ me <- id; observeEvent(input[[me]], { ch <- input[[me]]$changes$changes; if (is.null(ch)) return();",
    "    for (x in ch) cat(x[[1]], x[[2]], x[[4]], '\\n', file = '%2$s', append = TRUE);",
    "    d <- v(); d[ch[[1]][[1]] + 1, ch[[1]][[2]] + 1] <- ch[[1]][[4]];",
    "    d <- d[order(as.numeric(d$order)), ]; d$order <- as.character(1:3); rownames(d) <- NULL; Sys.sleep(1.5); v(d) }) }) };",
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
  # real keys and clicks: the grid listens to the page, not to its cells
  type <- function(text) b$Input$insertText(text = text)
  key <- function(k, code, text = NULL) {
    b$Input$dispatchKeyEvent(type = "keyDown", key = k, code = k, windowsVirtualKeyCode = code, text = text)
    b$Input$dispatchKeyEvent(type = "keyUp", key = k, code = k, windowsVirtualKeyCode = code)
    Sys.sleep(0.1)
  }
  enter <- function() key("Enter", 13L, "\r")
  click <- function(what) {
    at <- js(sprintf("(() => { const r = %s.getBoundingClientRect(); return [r.x + r.width / 2, r.y + r.height / 2]; })()", what))
    for (e in c("mousePressed", "mouseReleased")) {
      b$Input$dispatchMouseEvent(type = e, x = at[[1L]], y = at[[2L]], button = "left", clickCount = 1L)
    }
    Sys.sleep(0.2)
  }
  hot <- "HTMLWidgets.getInstance(document.getElementById('grid')).hot"
  cell <- function(r, col) js(sprintf("%s.getDataAtCell(%d, %d)", hot, r, col))
  row_of <- function(text) wait_for(sprintf("document.getElementById('grid') && HTMLWidgets.getInstance(document.getElementById('grid')) && %s && %s.getDataAtCell(%s) === '%s'", hot, hot, text[[1L]], text[[2L]]))
  open_text <- function() js("document.activeElement.value")
  clear <- function() js("document.activeElement.select()")

  invisible(b$Page$navigate(url, timeout_ = 60))
  expect_true(row_of(c("0, 1", "a")))
  Sys.sleep(1)
  # a cell entered, half of the next one typed: the grid comes back under it
  click(paste0(hot, ".getCell(0, 1)"))
  enter()
  clear()
  type("one")
  enter()
  enter()
  clear()
  type("ha")
  expect_true(row_of(c("0, 1", "one")))
  Sys.sleep(1)
  expect_identical(open_text(), "ha")
  type("lf")
  enter()
  expect_true(row_of(c("1, 1", "half")))
  # the drawings before are gone: a click says nothing of theirs
  click("document.getElementById('away')")
  Sys.sleep(3)
  expect_identical(cell(1L, 1L), "half")
  expect_identical(trimws(readLines(log)), c("0 1 one", "1 1 half"))
  # rows put in another order: the cell goes with its row
  click(paste0(hot, ".getCell(0, 2)"))
  enter()
  clear()
  type("9")
  enter()
  key("ArrowLeft", 37L)
  enter()
  clear()
  type("mo")
  expect_true(row_of(c("2, 0", "A")))
  Sys.sleep(1)
  expect_identical(open_text(), "mo")
  type("ved")
  enter()
  expect_true(row_of(c("0, 1", "moved")))
  expect_identical(cell(0L, 0L), "B")
  # a grid drawn again in its own place, not with a card
  hot <- "HTMLWidgets.getInstance(document.getElementById('flat')).hot"
  Sys.sleep(1)
  click(paste0(hot, ".getCell(0, 1)"))
  enter()
  clear()
  type("two")
  enter()
  enter()
  clear()
  type("ha")
  expect_true(wait_for(paste0(hot, ".getDataAtCell(0, 1) === 'two'")))
  Sys.sleep(1)
  expect_identical(open_text(), "ha")
  type("lf 2")
  enter()
  expect_true(wait_for(paste0(hot, ".getDataAtCell(1, 1) === 'half 2'")))
})
