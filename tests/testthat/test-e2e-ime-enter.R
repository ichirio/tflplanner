# The keys that convert a Japanese (Chinese, Korean) input do nothing else: in
# the report chooser (R/report_picker.R) and in the AI tab's path field
# (R/ai_draft_ui.R).  A page of the two scripts alone, in headless Chrome; the
# keys are events of the page, as a browser tells them while it composes.
# Only when asked: TFLPLANNER_E2E=true.

test_that("the Enter and the arrows of a conversion open no report and send no path", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("TFLPLANNER_E2E"), "true"), "TFLPLANNER_E2E is not true")
  skip_if_not_installed("chromote")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)), "no Chrome")
  jq <- list.files(system.file("www", "shared", package = "shiny"), "^jquery[.]min[.]js$",
                   full.names = TRUE, recursive = TRUE)[1L]
  skip_if(is.na(jq), "no jQuery")
  page <- tempfile(fileext = ".html")
  on.exit(unlink(page), add = TRUE)
  writeLines(c(
    "<!doctype html><meta charset='utf-8'><script>", readLines(jq, warn = FALSE), "</script>",
    "<script>window.SENT = []; window.CLICKED = [];",
    "window.Shiny = {setInputValue: function(n, v) { SENT.push(n + '=' + (v.value || '')); }, addCustomMessageHandler: function() {}};",
    "</script><script>", .report_picker_js, "</script><script>", .ai_draft_js, "</script>",
    "<div class='rp-picker'><input id='q'><div class='rp-list'>",
    "<div class='rp-item' data-id='A' onclick='CLICKED.push(\"A\")'>A</div>",
    "<div class='rp-item' data-id='B' onclick='CLICKED.push(\"B\")'>B</div></div></div>",
    "<input id='path' class='ai-commit' data-commit='ref'>"), page)
  b <- chromote::ChromoteSession$new(width = 800, height = 600)
  on.exit(try(b$close(), silent = TRUE), add = TRUE, after = FALSE)
  js <- function(x) b$Runtime$evaluate(x, awaitPromise = TRUE, returnByValue = TRUE)$result$value
  invisible(b$Page$navigate(paste0("file://", if (.Platform$OS.type == "windows") "/", normalizePath(page, "/")), timeout_ = 60))
  expect_true(js("(async () => { for (let i = 0; i < 100; i++) { if (document.getElementById('path') && window.$) return true;
    await new Promise(r => setTimeout(r, 100)); } return false; })()"))
  key <- function(id, key, more = "") {
    js(sprintf("document.getElementById('%s').dispatchEvent(new KeyboardEvent('keydown', {key: '%s', bubbles: true, cancelable: true%s}))",
               id, key, more))
  }
  marked <- function() js("$('.rp-focus').map(function() { return this.dataset.id; }).get().join()")
  js("document.getElementById('path').value = 'C:/x'")
  # while it composes (Chrome, Firefox), and just after (Safari: the code 229)
  for (more in c(", isComposing: true", ", keyCode: 229, which: 229")) {
    for (k in c("ArrowDown", "Enter")) key("q", k, more)
    key("path", "Enter", more)
    expect_identical(c(marked(), js("CLICKED.join()"), js("SENT.join()")), c("", "", ""))
    expect_identical(js("document.getElementById('path').value"), "C:/x")
  }
  # the same keys of their own
  key("q", "ArrowDown")
  expect_identical(marked(), "A")
  key("q", "Enter")
  key("path", "Enter")
  expect_identical(js("CLICKED.join()"), "A")
  expect_identical(js("SENT.filter(x => x.indexOf('ref') === 0).join()"), "ref=C:/x")
})
