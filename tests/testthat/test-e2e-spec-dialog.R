# The dialog "The definition files do not read": every button of it, pressed with
# a real mouse (Input.dispatchMouseEvent at the button's place, as a person
# does), alone and after a renewal of the study's copy of the series.  A
# dialog's button that the page shows but the server never hears is the fault
# looked for (two dialogs put in one turn left the top one's buttons unbound).
# Headless Chrome (chromote) on the app started here, a home of its own.  Not
# on CRAN, not without Chrome and chromote, and only when asked:
# TFLPLANNER_E2E=true.

e2e_spec_app <- function(prepare, env = parent.frame()) {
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
  code <- paste(.e2e_guard_code(), code)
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
      if (wait_for(quiet, secs = 120)) pos <- where(selector)   # (at once when quiet)
      if (isTRUE(pos$ok) || Sys.time() > until) break
      Sys.sleep(0.2)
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
  # (counted from this call on: a calm noted by the one before says nothing about the press since)
  idle <- function() {
    js("window.__idle = null; true")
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

spec_title <- "The definition files do not read"

# a line YAML cannot read, in a report's file; the mend takes it out again
break_report <- function(path, id = "T-14-1-2") {
  f <- file.path(path, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(readLines(f, warn = FALSE), "bad: [unclosed"), f)
}
mend_report <- function(path, id = "T-14-1-2") {
  f <- file.path(path, "spec", "outputs", paste0(id, ".yml"))
  l <- readLines(f, warn = FALSE)
  writeLines(l[l != "bad: [unclosed"], f)
}

test_that("the dialog 'The definition files do not read', alone: every button works by mouse", {
  e <- e2e_spec_app(function(path) break_report(path))
  expect_true(e$dialog_ready(spec_title))
  expect_identical(e$wrappers(), 1L)
  expect_true(all(e$bound(c("spec_reload_m", "spec_writeback_m"))))
  # [Read the fixed files again] with the file still broken: the dialog stays, and is drawn bound again
  expect_true(e$press_again("#spec_reload_m", spec_title))
  expect_true(e$heard("spec_reload_m"))
  expect_true(all(e$bound(c("spec_reload_m", "spec_writeback_m"))))
  # [Close]: the dialog goes, the card on the page keeps both ways out
  e$press(".modal.show .modal-footer button[data-bs-dismiss='modal']")
  expect_true(e$wait_for("document.querySelectorAll('.modal.show').length === 0"))
  expect_true(all(e$bound(c("spec_reload", "spec_writeback"))))
  # the card's own [Read the fixed files again], the file mended: the study is read again and savable
  mend_report(e$path)
  e$press("#spec_reload")
  expect_true(e$heard("spec_reload"))
  expect_true(e$idle())
  expect_true(e$wait_for("!document.getElementById('spec_reload')"))
  expect_identical(e$open_dialogs(), 0L)
  expect_false(isTRUE(e$js("document.getElementById('save').disabled")))
  expect_identical(e$twice(), 0L)
})

test_that("the dialog 'The definition files do not read': the red button overwrites and keeps what it replaced", {
  e <- e2e_spec_app(function(path) break_report(path))
  expect_true(e$dialog_ready(spec_title))
  f <- file.path(e$path, "spec", "outputs", "T-14-1-3.yml")
  writeLines(c(readLines(f, warn = FALSE), "# a hand-made change in another report's file"), f)
  e$press("#spec_writeback_m")
  expect_true(e$heard("spec_writeback_m"))
  expect_true(e$idle())
  expect_true(e$wait_for("document.querySelectorAll('.modal.show').length === 0"))
  # (the dialog goes at once, the writing comes after: wait for what the press does)
  for (i in 1:300) {
    rej <- list.files(file.path(e$path, "spec", ".rejected"))
    if (any(grepl("^T-14-1-2_", rej))) break
    Sys.sleep(0.2)
  }
  expect_true(e$idle())
  expect_true(any(grepl("^T-14-1-2_", rej)))   # (what was replaced is kept)
  expect_false(any(grepl("bad:", readLines(file.path(e$path, "spec", "outputs", "T-14-1-2.yml")), fixed = TRUE)))
  expect_identical(e$twice(), 0L)
})

test_that("after a renewal: the lines come first, then the dialog, whose every button works by mouse", {
  old_study <- function(path) {
    root <- file.path(path, "spec", "series")
    tpl <- file.path(root, "tflspec_v1", "templates")
    ent <- .copied_read(root, "tflspec_v1")
    ff <- file.path(tpl, "f_forest_hr.yml")
    ln <- readLines(ff, warn = FALSE)
    writeLines(base::append(ln, "figure: forest_hr", after = 4L), ff)
    ent[["templates/f_forest_hr.yml"]]$md5 <- .copy_md5(ff)
    .copied_write(root, "tflspec_v1", ent)
    rf <- file.path(path, "spec", "outputs", "F-14-2-4.yml")
    writeLines(sub("^  ref_group:", "  ref:", readLines(rf, warn = FALSE)), rf)
    # a study saved by older packages (what the testers have): its record names them, and the files are as recorded
    sf <- .state_file(basename(path))
    st <- jsonlite::fromJSON(sf, simplifyVector = FALSE)
    st$files <- `attr<-`(.spec_fingerprints(path), "root", NULL)
    st$made_by$tflplanner <- "0.0.2.9100 R 4.6.1; ; 2026-11-01 10:00:00 UTC; unix"
    writeLines(jsonlite::toJSON(st, auto_unbox = TRUE, pretty = TRUE, null = "null"), sf)
  }
  e <- e2e_spec_app(old_study)
  expect_true(e$dialog_ready(spec_title))
  # an older form of the files: the overwrite with the last save (of the older form too) is not offered
  expect_false(isTRUE(e$js("!!document.getElementById('spec_writeback_m')")))
  e$press("#spec_renew_m")
  expect_true(e$heard("spec_renew_m"))
  expect_true(e$idle())
  expect_true(e$dialog_ready("The copy of the series in this study is of an earlier version"))
  e$press("#renew_ok")
  expect_true(e$heard("renew_ok"))
  expect_true(e$idle())
  # one dialog: the lines to change (F-14-2-4 still writes `ref:`)
  expect_true(e$dialog_ready("Reports that still write something this version no longer reads"))
  expect_identical(e$wrappers(), 1L)
  e$press(".modal.show button[data-copy]")
  expect_true(e$wait_for("true"))
  e$press(".modal.show .modal-footer button[data-bs-dismiss='modal']")
  # then the dialog that the files do not read, alone, bound, without the red button
  expect_true(e$dialog_ready(spec_title))
  expect_identical(e$wrappers(), 1L)
  expect_true(e$bound("spec_reload_m"))
  expect_false(isTRUE(e$js("!!document.getElementById('spec_writeback_m')")))
  # [Read the fixed files again] with the line not mended: the dialog stays, bound
  expect_true(e$press_again("#spec_reload_m", spec_title))
  expect_true(e$heard("spec_reload_m"))
  expect_true(e$bound("spec_reload_m"))
  # the line mended by hand, then [Read the fixed files again]: the study is read
  rf <- file.path(e$path, "spec", "outputs", "F-14-2-4.yml")
  writeLines(sub("^  ref:", "  ref_group:", readLines(rf, warn = FALSE)), rf)
  e$press("#spec_reload_m")
  expect_true(e$heard("spec_reload_m"))
  expect_true(e$idle())
  expect_true(e$wait_for("document.querySelectorAll('.modal.show').length === 0"))
  expect_true(e$wait_for("!document.getElementById('spec_reload')"))
  expect_identical(e$twice(), 0L)
})

for (wide in c(1100, 1600)) test_that(paste("started with no study: the first report opened shows its first step, at", wide), {
  e <- e2e_spec_app(function(path) .set_config("last_study", NULL))
  e$b$Emulation$setDeviceMetricsOverride(width = wide, height = 900, deviceScaleFactor = 1, mobile = FALSE)
  expect_true(e$idle())
  expect_true(e$wait_for("$('#studies tbody tr td').length > 1"))
  e$js("$('#studies tbody tr').first().find('td').last().trigger('dblclick'); true")
  # (the opening ends on the report list: a tab pressed before that would be left again)
  expect_true(e$wait_for("$('#nav a[data-value=outputs]').is('.active:visible')", secs = 120))
  expect_true(e$idle())
  e$shot(paste0("first-report-1-study-open-", wide))
  e$press("#nav a[data-value=make]")
  # (the first report of the list is the one open, with nothing chosen; the
  # step's own pane is on the page: its link says which)
  shown <- e$wait_for("$($('#step a.active').attr('href')).is(':visible')", secs = 30)
  expect_true(e$idle())
  e$shot(paste0("first-report-2-make-", wide))
  expect_true(shown)
  # (as the server's head says it: the chooser lists every report)
  expect_match(e$js("document.getElementById('report_head').innerText"), "T-14-0-1", fixed = TRUE)
  expect_identical(e$js("$('#step a.active').attr('data-value')"), "data")
  expect_true(e$js("document.querySelector($('#step a.active').attr('href')).innerText.trim().length > 0"))
})
