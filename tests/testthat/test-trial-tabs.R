test_that("two sets of one number: what a press shows", {
  for (same in c(TRUE, FALSE)) {
    n <- 5000L
    testthat::local_mocked_bindings(p_randomInt = function(...) { if (!same) n <<- n + 1L; n }, .package = "shiny")
    set <- function(id) bslib::navset_pill(id = id, bslib::nav_panel("1", value = "data", paste(id, "one")),
      bslib::nav_panel("2", value = "ard", paste(id, "two")), bslib::nav_panel("3", value = "content", paste(id, "three")))
    ui <- bslib::page_fluid(shiny::div(id = "first", set("other")), shiny::div(id = "second", set("step")))
    port <- httpuv::randomPort()
    srv <- shiny::shinyApp(ui, function(input, output, session) NULL)
    f <- withr::local_tempfile(fileext = ".rds"); saveRDS(as.character(ui), f)
    dir <- withr::local_tempdir(); htmltools::save_html(ui, file.path(dir, "index.html"))
    s <- httpuv::startServer("127.0.0.1", port, list(staticPaths = list("/" = dir)))
    b <- chromote::ChromoteSession$new(width = 800, height = 600)
    b$Page$navigate(sprintf("http://127.0.0.1:%d/index.html", port)); later::run_now(2); Sys.sleep(2)
    js <- function(x) b$Runtime$evaluate(x, returnByValue = TRUE)$result$value
    at <- "[document.querySelector('#step a.active').dataset.value, document.querySelector('#second .tab-pane.active').textContent.trim(), document.querySelector('#first .tab-pane.active').textContent.trim()].join(' | ')"
    before <- js(at)
    js("document.querySelector('#step a[data-value=content]').click()"); later::run_now(1); Sys.sleep(1)
    fail(paste("SAY same number:", same, "before:", before, "after:", js(at)))
    b$close(); s$stop()
  }
})
