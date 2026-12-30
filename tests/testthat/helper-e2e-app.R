# The browser tests start the app in an R of its own.  If the test's R is
# killed from outside, its on.exit() does not run and that app stays (0.8 GB
# each).  This code, put in front of the app's, ends the app when the test's R
# is gone, checked every 5 s.  ps, not tools::pskill(pid, 0L): on Windows pskill
# ends the process whatever the signal.
.e2e_guard_code <- function(pid = Sys.getpid()) {
  sprintf(paste("w <- function() {",
                "if (!isTRUE(tryCatch(ps::ps_is_running(ps::ps_handle(%dL)), error = function(e) FALSE))) quit('no');",
                "later::later(w, 5) }; w();"), as.integer(pid))
}

# The app on the sample study in headless Chrome, pressed with a real mouse: not
# on CRAN, not without Chrome and chromote, only with TFLPLANNER_E2E=true.
# `prepare(path)` makes the study ready before the app starts; `before`: code of
# the app's R, run before the app.
e2e_spec_app <- function(prepare, before = "", env = parent.frame()) {
  `%||%` <- function(a, b) if (is.null(a)) b else a
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("TFLPLANNER_E2E"), "true"), "TFLPLANNER_E2E is not true")
  skip_if_not_installed("chromote")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)), "no Chrome")
  base <- tempfile("tflplanner-e2e-spec")
  dir.create(base)
  home <- file.path(base, "home")
  # (the home is made here, in the test's R, to break its files; the app's R reads the same home)
  old <- options(tflplanner.home = home)
  old_env <- Sys.getenv(c("R_USER_CONFIG_DIR", "R_USER_DATA_DIR", "R_USER_CACHE_DIR", "TFLPLANNER_HOME"), unset = NA)
  Sys.setenv(R_USER_CONFIG_DIR = file.path(base, "config"), R_USER_DATA_DIR = file.path(base, "data"),
             R_USER_CACHE_DIR = file.path(base, "cache"), TFLPLANNER_HOME = home)
  withr_cleanup <- function() {
    options(old)
    for (k in names(old_env)) if (is.na(old_env[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, stats::setNames(list(old_env[[k]]), k))
    unlink(base, recursive = TRUE)
  }
  do.call(on.exit, list(quote(withr_cleanup()), add = TRUE), envir = env)
  assign("withr_cleanup", withr_cleanup, envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(base, "studies"), language = "en"))
  s <- suppressMessages(create_sample_study(run = FALSE))
  prepare(s$path)
  port <- httpuv::randomPort()
  code <- sprintf(paste(
    "Sys.setenv(R_USER_CONFIG_DIR = '%1$s/config', R_USER_DATA_DIR = '%1$s/data',",
    "R_USER_CACHE_DIR = '%1$s/cache', TFLPLANNER_HOME = '%1$s/home');",
    "options(tflplanner.home = '%1$s/home');",
    "tflplanner::run_app(port = %2$dL, launch.browser = FALSE)"),
    normalizePath(base, "/"), port)
  code <- paste(.e2e_guard_code(), before, code)
  app <- processx::process$new(file.path(R.home("bin"), "Rscript"), c("-e", code),
                               env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
                               stdout = "|", stderr = "2>&1")
  do.call(on.exit, list(quote(app$kill()), add = TRUE), envir = env)
  assign("app", app, envir = env)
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
  assign("b", b, envir = env)
  do.call(on.exit, list(quote(try(b$close(), silent = TRUE)), add = TRUE), envir = env)
  js <- function(code, timeout = 60) {
    r <- b$Runtime$evaluate(code, awaitPromise = TRUE, returnByValue = TRUE, timeout_ = timeout)
    if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% "error")
    r$result$value
  }
  wait_for <- function(cond, secs = 60) {
    js(sprintf("(async () => { const t0 = Date.now(); while (Date.now() - t0 < %d) { try { if (%s) return true; } catch (e) {} await new Promise(r => setTimeout(r, 200)); } return false; })()",
               secs * 1000, cond), timeout = secs + 10)
  }
  invisible(b$Page$navigate(url, timeout_ = 60))
  stopifnot(wait_for("window.Shiny && Shiny.setInputValue && document.querySelector('.navbar, .nav')"))
  # a guard for any test here: a second dialog (or a second wrapper) standing beside one for a whole second
  # is told in the console of the page and noted; the tests ask for none
  js("window.__twice = []; (() => { let t = null; const look = () => { const n = document.querySelectorAll('.modal.show').length, w = document.querySelectorAll('#shiny-modal-wrapper').length;
      if (n > 1 || w > 1) { if (!t) t = setTimeout(() => { t = null; const n2 = document.querySelectorAll('.modal.show').length, w2 = document.querySelectorAll('#shiny-modal-wrapper').length;
        if (n2 > 1 || w2 > 1) { window.__twice.push(n2 + ' dialogs, ' + w2 + ' wrappers'); console.warn('two dialogs at once: ' + n2 + ' open, ' + w2 + ' wrappers'); } }, 1000); } };
    new MutationObserver(look).observe(document.body, {subtree: true, childList: true, attributes: true, attributeFilter: ['class']}); })(); true")
  js("window.__ev = []; $(document).on('shiny:inputchanged', function(e) { if (!/^[.]clientdata/.test(e.name)) window.__ev.push(e.name); }); true")
  # the press of a button by a real mouse: where it lies on the screen; what is there must be the button.
  # The page is covered on purpose while the app is busy (the ring, the cover: row 8-7-7), and a dialog that
  # is still sliding in or out is not pressable: so the press waits for the app to be idle and for the button
  # to be what lies at its place, then measures (no smooth scrolling before the place is known)
  quiet <- paste("!document.documentElement.classList.contains('shiny-busy')",
                 "!document.documentElement.classList.contains('rp-ring')",
                 "!document.documentElement.classList.contains('rp-user-busy')", sep = " && ")
  where <- function(selector) js(sprintf("(() => { const b = document.querySelector(%s); if (!b) return null; b.scrollIntoView({block: 'center', behavior: 'instant'});
      const r = b.getBoundingClientRect(); const x = r.x + r.width / 2, y = r.y + r.height / 2;
      const e = document.elementFromPoint(x, y); return {x: x, y: y, ok: !!(e && (e === b || b.contains(e))), over: e ? (e.id || e.className || e.tagName) + ' in ' + ((e.closest('.modal,.shiny-notification') || {}).className || '-') : 'nothing'}; })()",
                                  jsonlite::toJSON(selector, auto_unbox = TRUE)))
  shot <- function(name) {
    dir.create(shots <- file.path(Sys.getenv("TFLPLANNER_E2E_SHOTS", tempdir())), FALSE, TRUE)
    writeBin(jsonlite::base64_dec(b$Page$captureScreenshot(format = "png")$data), file.path(shots, paste0(gsub("[^A-Za-z0-9]+", "-", name), ".png")))
  }
  press <- function(selector) {
    # (the app may begin on something between the two: both are asked until the button is free)
    pos <- NULL
    until <- Sys.time() + 120
    repeat {
      # (measured until it lies where it lay 0.1 s before: a dialog slides in after it is on the page, and a
      # press measured on its way down falls beside the button)
      was <- pos
      if (wait_for(quiet, secs = 120)) pos <- where(selector)   # (at once when quiet)
      if ((isTRUE(pos$ok) && identical(pos, was)) || Sys.time() > until) break
      Sys.sleep(0.1)
    }
    expect_false(is.null(pos), info = paste("no button", selector))
    if (!isTRUE(pos$ok)) {
      # (what lies there is told, and shown in a picture next to the test's log)
      shot(paste0("over-", selector))
    }
    expect_true(isTRUE(pos$ok), info = paste("something else lies over", selector, ":", pos$over))
    js("window.__ev = []; true")
    b$Input$dispatchMouseEvent(type = "mouseMoved", x = pos$x, y = pos$y)
    Sys.sleep(0.1)
    b$Input$dispatchMouseEvent(type = "mousePressed", x = pos$x, y = pos$y, button = "left", clickCount = 1L)
    Sys.sleep(0.08)
    b$Input$dispatchMouseEvent(type = "mouseReleased", x = pos$x, y = pos$y, button = "left", clickCount = 1L)
    invisible(pos)
  }
  heard <- function(id) isTRUE(wait_for(sprintf("window.__ev.indexOf('%s') >= 0", id), secs = 10))
  # (idle for a second and a half on end: right after a press the app may not have begun on it yet, and what
  # the test does next -- a file mended -- would be seen by the press before)
  idle <- function() {
    js("window.__idle = null; true")   # (counted from now, not from an earlier call)
    wait_for(sprintf("(() => { if (!(%s)) { window.__idle = null; return false; } window.__idle = window.__idle || Date.now(); return Date.now() - window.__idle > 1500; })()", quiet), secs = 120)
  }
  titles <- function() unlist(js("Array.from(document.querySelectorAll('.modal.show .modal-title')).map(e => e.innerText)"))
  dialog_ready <- function(title) {
    ok <- wait_for(sprintf("(() => { const m = Array.from(document.querySelectorAll('.modal.show')); return m.length === 1 && m[0].querySelector('.modal-title').innerText === %s && m[0].classList.contains('show'); })()",
                           jsonlite::toJSON(title, auto_unbox = TRUE)))
    Sys.sleep(1)   # (the fade of the one before has ended)
    ok
  }
  # the press of a button that draws its dialog again: over when a new dialog stands there, not when the app
  # looks quiet (on a slow machine it may not have begun yet, and the file mended next would be read by it)
  press_again <- function(selector, title) {
    js("document.querySelectorAll('.modal').forEach(m => { m.__before = true; }); true")
    press(selector)
    new <- wait_for("Array.from(document.querySelectorAll('.modal.show')).some(m => !m.__before)", secs = 120)
    new && idle() && dialog_ready(title)
  }
  # one wrapper, one open dialog, the dialog's buttons known to the server's side (Shiny's input binding)
  # (a dialog is on the page a moment before Shiny binds what is in it)
  bound <- function(ids) vapply(ids, function(i) isTRUE(wait_for(sprintf("(() => { const e = document.getElementById('%s'); return !!(e && $(e).data('shiny-input-binding')); })()", i), secs = 10)), NA)
  list(base = base, path = s$path, b = b, js = js, wait_for = wait_for, shot = shot, press = press, press_again = press_again, heard = heard, idle = idle,
       titles = titles, dialog_ready = dialog_ready, bound = bound, app = app,
       twice = function() length(js("window.__twice")),
       wrappers = function() js("document.querySelectorAll('#shiny-modal-wrapper').length"),
       open_dialogs = function() js("document.querySelectorAll('.modal.show').length"))
}

# The study saved as a user does, and the save over: the button that said
# "Saving..." is gone and a new one can be pressed, as after every press, with
# files written or none.  `js`, `wait_for`: the test's own.
.e2e_save <- function(js, wait_for) {
  js("(() => { const b = document.querySelector('#save'); b.dataset.pressed = '1'; b.click(); return true; })()")
  testthat::expect_true(wait_for("$('#save').length && !$('#save')[0].dataset.pressed && !$('#save').prop('disabled')", 60),
                        info = "the save ended")
}
