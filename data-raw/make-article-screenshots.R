# Screenshots for vignettes/articles/ja-figures.Rmd: a template figure
# (F-14-2-5, tflspec_v1/f_km) on its step 3 content, the preview beside it.
# Run from the package folder with headless Chrome (chromote), e.g.
#   Rscript data-raw/make-article-screenshots.R vignettes/articles/figures
# args: [1] output folder, [2] optional library (the tflplanner to show).
# Another Chromium: CHROMOTE_CHROME=/path/to/chrome.
a <- commandArgs(TRUE)
out <- normalizePath(a[1], "/", mustWork = FALSE)
if (length(a) > 1) .libPaths(c(a[2], .libPaths()))
suppressWarnings(suppressPackageStartupMessages(library(tflplanner)))
`%||%` <- function(x, y) if (is.null(x)) y else x
dir.create(out, showWarnings = FALSE, recursive = TRUE)
base <- normalizePath(file.path(tempdir(), "shots"), "/", mustWork = FALSE)
home <- file.path(base, "home")
root <- file.path(base, "studies")
unlink(base, recursive = TRUE)
dir.create(root, recursive = TRUE)
# the user's own settings (tools::R_user_dir(): the home tflplanner opens,
# the launcher) are not this script's: it keeps its own
env <- c(R_USER_CONFIG_DIR = file.path(base, "config"),
         R_USER_DATA_DIR = file.path(base, "data"),
         R_USER_CACHE_DIR = file.path(base, "cache"))
do.call(Sys.setenv, as.list(env))
options(tflplanner.home = home)
suppressMessages(setup_tflplanner(home = home, studies_root = root, language = "ja"))
s <- suppressMessages(create_sample_study(root = root, run = FALSE, home = home))

# the article's figure: KM curves from the series' f_km, its arguments only
s$planner <- add_output(
  s$planner, "F-14-2-5", type = "figure",
  description = "KM curves of the time to first skin disorder",
  template = list(name = "tflspec_v1/f_km", from = "ADTTE", param = "TTSKIN",
                  by = "TRT01A", time_unit = "days", median_line = TRUE),
  population = "SAF", params = "minimal")
s <- save_study(s, home = home)

# the app in its own R, on a free port
port <- httpuv::randomPort()
code <- sprintf(paste(
  "options(tflplanner.home = '%s');",
  "tflplanner::run_app('SAMPLE-01', port = %dL, launch.browser = FALSE)"), home, port)
app <- processx::process$new(
  file.path(R.home("bin"), "Rscript"), c("-e", code),
  env = c("current", env, R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
  stdout = "|", stderr = "2>&1")
on.exit(app$kill(), add = TRUE)
url <- sprintf("http://127.0.0.1:%d", port)
up <- FALSE
for (i in 1:120) {
  if (!app$is_alive()) break
  up <- tryCatch({
    con <- url(url)
    tryCatch(readLines(con, n = 1L, warn = FALSE), finally = close(con))
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (up) break
  Sys.sleep(1)
}
if (!up) stop("the app did not start:\n", paste(app$read_output_lines(), collapse = "\n"))

b <- chromote::ChromoteSession$new(width = 1600, height = 1150)
js <- function(code, timeout = 60) {
  r <- b$Runtime$evaluate(code, awaitPromise = TRUE, returnByValue = TRUE, timeout_ = timeout)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% "error")
  r$result$value
}
wait_for <- function(cond, secs = 60) {
  ok <- js(sprintf(paste(
    "(async () => { const t0 = Date.now(); while (Date.now() - t0 < %d) {",
    "try { if (%s) return true; } catch (e) {} await new Promise(r => setTimeout(r, 250)); }",
    "return false; })()"), secs * 1000, cond), timeout = secs + 10)
  if (!isTRUE(ok)) stop("timed out waiting for: ", cond)
  invisible(TRUE)
}
# the temporary folders shown on the page, as a reader's would be
mask <- function() {
  js(sprintf(paste(
    "(function(ps){var w=document.createTreeWalker(document.body,NodeFilter.SHOW_TEXT);var n;",
    "while(n=w.nextNode()){ps.forEach(function(p){if(n.nodeValue.indexOf(p)>=0)",
    "n.nodeValue=n.nodeValue.split(p).join('C:/studies');});}return true;})(%s)"),
    jsonlite::toJSON(unique(c(normalizePath(root, "/", mustWork = FALSE), root)))))
}
shot <- function(name, selector = "html") {
  Sys.sleep(1)
  mask()
  f <- file.path(out, paste0(name, ".png"))
  unlink(f)
  b$screenshot(f, selector = selector, show = FALSE)
  message("wrote ", f)
}

invisible(b$Page$navigate(url, wait_ = FALSE))
wait_for("window.Shiny && Shiny.setInputValue && $('#nav').length > 0", 90)
Sys.sleep(3)
# (a dialog at the start: closed)
js("(() => { $('.modal.show .btn-close, .modal.show [data-bs-dismiss=modal]').first().click(); return true; })()")
Sys.sleep(1)

# ---- step 3 content of F-14-2-5, its preview drawn
js("(() => { $('#nav a[data-value=make]').tab('show'); return true; })()")
Sys.sleep(2)
wait_for("$('.rp-picker .rp-item[data-id=\"F-14-2-5\"]:visible').length > 0", 60)
js("(() => { $('.rp-picker .rp-item[data-id=\"F-14-2-5\"]:visible').first().click(); return true; })()")
wait_for("$('#tpl_head').text().indexOf('f_km') >= 0", 90)
js("(() => { $('#step a[data-value=content]').tab('show'); return true; })()")
wait_for("$('#tpl_fig_preview').is(':visible')", 60)
Sys.sleep(2)
js("(() => { $('#tpl_fig_preview').click(); return true; })()")
wait_for("$('#tpl_fig_out img').length > 0 && $('#tpl_fig_out img')[0].complete", 180)
js("(() => { window.scrollTo(0, 0); return true; })()")
shot("fig-template")

b$close()
