# A column being made is asked about before its form is left, in the browser:
# Cancel keeps what was typed, going on drops it, a save says that it is not
# in it.  Only when asked: TFLPLANNER_E2E=true.

test_that("8-4-2-1: a column typed and not added is asked about; Cancel keeps it, going on drops it", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("TFLPLANNER_E2E"), "true"), "TFLPLANNER_E2E is not true")
  skip_if_not_installed("chromote")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)), "no Chrome")
  base <- normalizePath(withr::local_tempdir("unfinished"), "/")
  port <- httpuv::randomPort()
  code <- sprintf(paste(
    "Sys.setenv(R_USER_CONFIG_DIR = '%1$s/config', R_USER_DATA_DIR = '%1$s/data',",
    "R_USER_CACHE_DIR = '%1$s/cache', TFLPLANNER_HOME = '%1$s/home');",
    "options(tflplanner.home = '%1$s/home');",
    "suppressMessages(tflplanner::setup_tflplanner(studies_root = '%1$s/studies', language = 'en'));",
    "suppressMessages(tflplanner:::.create_sample01(run = FALSE));",
    "tflplanner::run_app('SAMPLE-01', port = %2$dL, launch.browser = FALSE)"), base, port)
  code <- paste(.e2e_guard_code(), code)
  app <- processx::process$new(file.path(R.home("bin"), "Rscript"), c("-e", code),
                               env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)))
  withr::defer(app$kill())
  url <- sprintf("http://127.0.0.1:%d", port)
  up <- FALSE
  for (i in 1:120) {
    up <- tryCatch({
      close(url(url, "r"))
      TRUE
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (up || !app$is_alive()) break
    Sys.sleep(1)
  }
  skip_if_not(up, "the app did not start")
  b <- chromote::ChromoteSession$new(width = 1500, height = 950)
  withr::defer(try(b$close(), silent = TRUE))
  js <- function(x, secs = 100) {
    r <- b$Runtime$evaluate(x, awaitPromise = TRUE, returnByValue = TRUE, timeout_ = secs)
    if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description)
    r$result$value
  }
  wait_for <- function(cond, secs = 60) {
    isTRUE(js(sprintf("(async () => { for (let i = 0; i < %d; i++) { if (%s) return true;
      await new Promise(r => setTimeout(r, 50)); } return false; })()", secs * 20, cond), secs + 30))
  }
  idle <- function(ms = 2000) {
    js(sprintf("(async () => { let q = 0; for (let i = 0; i < 1600 && q < %d; i++) {
      q = document.documentElement.classList.contains('shiny-busy') ? 0 : q + 50;
      await new Promise(r => setTimeout(r, 50)); } return true; })()", ms))
  }
  # (as a person does: what is not drawn yet is waited for, one that never comes is named)
  press <- function(sel) {
    if (!wait_for(sprintf("$('%s').length > 0", sel))) stop("Not on the page: ", sel)
    js(sprintf("$('%s')[0].click(); true", sel))
    Sys.sleep(0.7)
    idle()
  }
  put <- function(sel, text) {
    js(sprintf("(() => { const e = $('%s')[0]; e.scrollIntoView({block: 'center'}); e.focus(); e.select(); return true; })()", sel))
    b$Input$insertText(text = text)
    Sys.sleep(0.5)
    idle()
  }
  pick <- function(id) press(sprintf(".rp-picker .rp-item[data-id=\"%s\"]", id))
  now <- function() js("rpForm.subject().report.replace(/^.*[|]/, '')")
  typed <- function() js("$('#drv_editor input[type=text]:visible').map((i, e) => e.value).get().join('|')")
  modal <- function() js("$('.modal.show').text().replace(/\\s+/g, ' ')")
  spec <- file.path(base, "studies", "SAMPLE-01", "spec")
  in_files <- function(x) any(grepl(x, unlist(lapply(list.files(spec, recursive = TRUE, full.names = TRUE), readLines, warn = FALSE))))

  invisible(b$Page$navigate(url, timeout_ = 90))
  expect_true(wait_for("window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected() && window.rpForm"))
  idle(3000)
  js("$('#nav a[data-value=make]').tab('show'); true")
  expect_true(wait_for("$('.rp-picker .rp-item').length > 3"))
  idle(3000)
  pick("T-14-1-1")
  expect_true(wait_for("rpForm.subject().report.endsWith('|T-14-1-1')"))
  press("#step a[data-value=data]")
  press("#ard_adata_new")
  js("$('#adata_id').closest('.rp-b-card').find('details').attr('open', true); true")
  press("#drv_new")
  put("#drv_editor input[type=text]:visible", "ZQ")
  press("#drv_editor input[type=radio][value=r]")
  put("#drv_kind_ui input[type=text]:visible", "AGE * 2")
  expect_match(typed(), "ZQ", fixed = TRUE)

  # another data: asked; Cancel keeps the name and the rule
  press("#ard_adata_new")
  expect_match(modal(), "The column ZQ is not added yet. If you go on, what you typed there is gone.", fixed = TRUE)
  press(".modal.show .modal-footer button:first")
  expect_match(typed(), "ZQ", fixed = TRUE)
  expect_identical(js("$('#drv_kind_ui input[type=text]:visible')[0].value"), "AGE * 2")
  # the save goes on, and says it
  # (the words stand a few seconds only: read when they come, not when the app is quiet again)
  js("$('#save')[0].click(); true")
  expect_true(wait_for("$('.shiny-notification').text().includes('It is not in what was saved.')"))
  idle()
  expect_match(typed(), "ZQ", fixed = TRUE)
  # another report: asked; going on opens it, and the column is nowhere
  put("#adata_id", "adzq")
  # (the data's new name draws the rule's field again: the rule is still there)
  expect_identical(js("$('#drv_kind_ui input[type=text]:visible')[0].value"), "AGE * 2")
  pick("T-14-1-3")
  expect_identical(now(), "T-14-1-1")
  expect_match(modal(), "Even if you save, what you typed there is gone when you go on.", fixed = TRUE)
  press("#switch_save")
  expect_identical(now(), "T-14-1-3")
  expect_true(in_files("adzq"))
  expect_false(in_files("ZQ"))
  # back: nothing is asked, no column is being made
  pick("T-14-1-1")
  expect_identical(now(), "T-14-1-1")
  expect_identical(typed(), "")
})
