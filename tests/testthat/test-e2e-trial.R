# "Trial run" in a real browser (4-1-7): headless Chrome (chromote) on the
# app started here.  A press's later steps run from the app's timers, outside
# any reactive context, where testServer never is: a value first read there
# stopped the whole app.  Only when asked: TFLPLANNER_E2E=true.

test_that("Trial run in the browser: the app goes on, the preview and the RTF come", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("TFLPLANNER_E2E"), "true"), "TFLPLANNER_E2E is not true")
  skip_if_not_installed("chromote")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)), "no Chrome")
  `%||%` <- function(a, b) if (is.null(a)) b else a
  base <- tempfile("tflplanner-e2e")
  dir.create(base)
  on.exit(unlink(base, recursive = TRUE), add = TRUE)
  port <- httpuv::randomPort()
  code <- sprintf(paste(
    "Sys.setenv(R_USER_CONFIG_DIR = '%1$s/config', R_USER_DATA_DIR = '%1$s/data',",
    "R_USER_CACHE_DIR = '%1$s/cache', TFLPLANNER_HOME = '%1$s/home');",
    "options(tflplanner.home = '%1$s/home');",
    "suppressMessages(tflplanner::setup_tflplanner(studies_root = '%1$s/studies', language = 'en'));",
    "suppressMessages(tflplanner:::.create_sample01(run = FALSE));",
    "tflplanner::run_app('SAMPLE-01', port = %2$dL, launch.browser = FALSE)"),
    normalizePath(base, "/"), port)
  code <- paste(.e2e_guard_code(), code)
  app <- processx::process$new(file.path(R.home("bin"), "Rscript"), c("-e", code),
                               env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
                               stdout = "|", stderr = "2>&1")
  on.exit(app$kill(), add = TRUE)
  url <- sprintf("http://127.0.0.1:%d", port)
  up <- FALSE
  for (i in 1:120) {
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
  b <- chromote::ChromoteSession$new(width = 1100, height = 900)
  on.exit(try(b$close(), silent = TRUE), add = TRUE)
  js <- function(code, timeout = 60) {
    r <- b$Runtime$evaluate(code, awaitPromise = TRUE, returnByValue = TRUE, timeout_ = timeout)
    if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% "error")
    r$result$value
  }
  wait_for <- function(cond, secs = 30) {
    js(sprintf("(async () => { const t0 = Date.now(); while (Date.now() - t0 < %d) { try { if (%s) return true; } catch (e) {} await new Promise(r => setTimeout(r, 200)); } return false; })()",
               secs * 1000, cond), timeout = secs + 10)
  }
  idle <- function() {
    Sys.sleep(0.8)
    wait_for("!document.documentElement.classList.contains('shiny-busy')", 60)
    Sys.sleep(0.8)
  }

  invisible(b$Page$navigate(url, timeout_ = 60))
  Sys.sleep(3)
  wait_for("window.$ && window.Shiny && Shiny.setInputValue && $('#target').length && $('#target')[0].selectize", 60)
  # (the start is over when the veil is off: nothing is pressed before)
  wait_for("!document.documentElement.classList.contains('rp-starting')", 60)
  Sys.sleep(2)
  js("(() => { $('.modal.show button').last().click(); return true; })()")
  Sys.sleep(1)
  # the report is chosen once, as soon as the list has entries, and it stays
  # (a late fill of the list does not put the start report back, #1064)
  wait_for("$('#target')[0].selectize && Object.keys($('#target')[0].selectize.options).length > 3", 120)
  js("(() => { $('#target')[0].selectize.setValue('T-14-1-1'); return true; })()")
  expect_true(wait_for("Shiny.shinyapp.$inputValues.target == 'T-14-1-1'", 30))
  Sys.sleep(10)
  expect_identical(js("$('#target')[0].selectize.getValue() + ' ' + Shiny.shinyapp.$inputValues.target"), "T-14-1-1 T-14-1-1")
  Sys.sleep(1)
  js("(() => { $('#nav a[data-value=\"make\"]').tab('show'); return true; })()")
  idle()
  js("(() => { $('#step a[data-value=\"content\"]').tab('show'); return true; })()")
  idle()
  press <- function() js("(() => { $('#trial_run').click(); return true; })()")
  done <- "$('.rp-trial-rtf').length > 0 && $('.rp-trial-busy').length == 0 && $('#builder_preview table').length > 0"
  # (the app gone ends the wait at once)
  over <- paste("(", done, ") || $('#shiny-disconnected-overlay').length > 0")
  press()
  wait_for(over, 240)
  expect_true(app$is_alive(), info = "the app after the press")
  expect_true(js(done))
  if (app$is_alive()) {
    idle()
    # the button is free again: a second press goes through
    press()
    expect_true(wait_for("$('.rp-trial-busy').length > 0", 30))
    wait_for(over, 240)
    expect_true(app$is_alive(), info = "the app after the second press")
    expect_true(js(done))
    expect_identical(js("$('.rp-trial-stopped, .rp-trial-error').length"), 0L)
  }
})
