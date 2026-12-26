# A column made by conditions, changed after it was made: its condition is the
# one saved when its fields are opened again (R/condition_builder.R), in
# headless Chrome.  Only when asked: TFLPLANNER_E2E=true.

test_that("a made column opened again, and another way to make it chosen and left: its condition stays, one value changed changes that value only", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("TFLPLANNER_E2E"), "true"), "TFLPLANNER_E2E is not true")
  skip_if_not_installed("chromote")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)), "no Chrome")
  base <- tempfile("cond-reopen")
  dir.create(base)
  on.exit(unlink(base, recursive = TRUE), add = TRUE)
  port <- httpuv::randomPort()
  code <- sprintf(paste(
    "library(shiny); ns <- asNamespace('tflplanner'); d <- data.frame(AGE = c(30, 70, 80), SEX = c('F', 'M', 'F'));",
    "ui <- fluidPage(ns$.derive_editor_ui(identity, 'Columns', ''));",
    "server <- function(input, output, session) ns$.derive_editor_server(input, output, session, identity,",
    "  function(...) NULL, cols = reactive(names(d)), data = reactive(d));",
    "runApp(shinyApp(ui, server), port = %dL, launch.browser = FALSE)"), port)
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
  b <- chromote::ChromoteSession$new(width = 1000, height = 900)
  on.exit(try(b$close(), silent = TRUE), add = TRUE, after = FALSE)
  js <- function(x) b$Runtime$evaluate(x, awaitPromise = TRUE, returnByValue = TRUE)$result$value
  wait_for <- function(cond) {
    js(sprintf("(async () => { for (let i = 0; i < 100; i++) { if (%s) return true;
       await new Promise(r => setTimeout(r, 100)); } return false; })()", cond))
  }
  # (the row's field of a kind, by its name's start: its number is another each time)
  one <- function(kind) sprintf("document.querySelector('[id^=\"drv_cond-%s_\"]:not([id*=selectized]):not([id$=label])')", kind)
  type <- function(sel, text) {
    js(sprintf("(() => { const e = %s; e.focus(); e.select(); })()", sel))
    b$Input$insertText(text = text)
    js("document.activeElement.blur()")
    Sys.sleep(0.8)
  }
  press <- function(sel) {
    js(sprintf("%s.click()", sel))
    Sys.sleep(1.5)
  }
  shown <- function() js(sprintf("[%s.value, %s.value].join(' ')", one("op"), one("val")))
  made <- function() js("document.querySelector('#drv_list code').textContent")
  kind <- function(x) press(sprintf("document.querySelector('input[name^=\"drv_kind_\"][value=\"%s\"]')", x))

  invisible(b$Page$navigate(url, timeout_ = 60))
  expect_true(wait_for("document.getElementById('drv_new') && window.Shiny && Shiny.setInputValue"))
  Sys.sleep(1)
  press("document.getElementById('drv_new')")
  type("document.querySelector('input[id^=\"drv_name_\"]')", "OLD")
  press("[...document.querySelectorAll('.tfl-cond button')].find(e => /and/.test(e.textContent) || /or/.test(e.textContent))")
  js(sprintf("%s.selectize.setValue('AGE')", one("var")))
  Sys.sleep(1.5)
  js(sprintf("(() => { const e = %s; e.value = '>='; e.dispatchEvent(new Event('change', {bubbles: true})); })()", one("op")))
  Sys.sleep(1)
  type(one("val"), "65")
  type("document.querySelector('#drv_branches input[type=text]')", "Y")
  # another way chosen, and back: the rows as they were
  kind("cut")
  kind("cond")
  expect_identical(shown(), ">= 65")
  press("document.getElementById('drv_ok')")
  expect_match(made(), "AGE >= 65", fixed = TRUE)
  # opened again, its value alone changed
  press("[...document.querySelectorAll('#drv_list button')].find(e => e.textContent === 'Change')")
  expect_identical(shown(), ">= 65")
  type(one("val"), "50")
  press("document.getElementById('drv_ok')")
  expect_match(made(), "AGE >= 50", fixed = TRUE)
})
