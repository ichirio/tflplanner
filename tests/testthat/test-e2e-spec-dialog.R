# The dialog "The definition files do not read": every button of it, pressed with
# a real mouse (Input.dispatchMouseEvent at the button's place, as a person
# does), alone and after a renewal of the study's copy of the series.  A
# dialog's button that the page shows but the server never hears is the fault
# looked for (two dialogs put in one turn left the top one's buttons unbound).
# Headless Chrome (chromote) on the app started here, a home of its own.  Not
# on CRAN, not without Chrome and chromote, and only when asked:
# TFLPLANNER_E2E=true (e2e_spec_app(), helper-e2e-app.R).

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

# (R held at work behind the page for longer than the page waits for any answer:
# the same on a fast machine and on a slow one)
test_that("R at work behind the page when Make a report is opened: the busy mark stays till the report's head is there", {
  hold <- tempfile("hold")
  on.exit(unlink(hold), add = TRUE)
  e <- e2e_spec_app(function(path) .set_config("last_study", NULL), before = sprintf(
    "hold <- function() { if (file.exists('%s')) { unlink('%s'); Sys.sleep(12) }; later::later(hold, 0.1) }; later::later(hold, 0.1);",
    normalizePath(hold, "/", FALSE), normalizePath(hold, "/", FALSE)))
  expect_true(e$idle())
  expect_true(e$wait_for("$('#studies tbody tr td').length > 1"))
  e$js("$('#studies tbody tr').first().find('td').last().trigger('dblclick'); true")
  expect_true(e$wait_for("$('#nav a[data-value=outputs]').is('.active:visible')", secs = 120))
  expect_true(e$idle())
  # every 50 ms from the tab's opening: the head not there and no mark
  e$js("window.__bare = 0; window.__from = window.__till = 0; $(document).on('shown.bs.tab', () => { if (window.__look) return; window.__look = setInterval(() => {
      if (!$('#step').is(':visible') || $('#report_head [data-rp-head]').length) return;
      window.__till = Date.now(); window.__from = window.__from || window.__till; if (!document.documentElement.classList.contains('rp-ring')) window.__bare++; }, 50); }); true")
  file.create(hold)
  e$press("#nav a[data-value=make]")
  expect_true(e$wait_for("$('#report_head [data-rp-head]').length === 1", secs = 60))
  expect_gt(e$js("window.__till - window.__from"), 5000)
  expect_identical(as.integer(e$js("window.__bare")), 0L)
  # and it goes when all is there
  expect_true(e$idle())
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
