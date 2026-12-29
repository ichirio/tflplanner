# A form's value counts only for the subject its form was shown for (8-7-8),
# in the browser: text and presses on the form of the report before, both
# ways, and what must still pass.  Only when asked: TFLPLANNER_E2E=true.

test_that("the old form changes no report, a text typed just before the choice reaches its own (8-7-8-1 to -3)", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("TFLPLANNER_E2E"), "true"), "TFLPLANNER_E2E is not true")
  skip_if_not_installed("chromote")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)), "no Chrome")
  base <- normalizePath(withr::local_tempdir("form-subject"), "/")
  refused <- file.path(base, "refused.txt")
  port <- httpuv::randomPort()
  code <- sprintf(paste(
    "Sys.setenv(R_USER_CONFIG_DIR = '%1$s/config', R_USER_DATA_DIR = '%1$s/data',",
    "R_USER_CACHE_DIR = '%1$s/cache', TFLPLANNER_HOME = '%1$s/home');",
    "options(tflplanner.home = '%1$s/home', tflplanner.form_refused_file = '%3$s');",
    "suppressMessages(tflplanner::setup_tflplanner(studies_root = '%1$s/studies', language = 'en'));",
    "suppressMessages(tflplanner:::.create_sample01(run = FALSE));",
    # (a table without analyses: one report the check has something to say of)
    "s <- suppressMessages(tflplanner::open_study('%1$s/studies/SAMPLE-01'));",
    "s$planner <- tflplanner::add_output(s$planner, 'T-99-1', type = 'table', description = 'None', at = 'end');",
    "suppressMessages(tflplanner::save_study(s));",
    "suppressMessages(tflplanner::create_study('OTHER', series = 'tflspec_v1'));",
    "tflplanner::run_app('SAMPLE-01', port = %2$dL, launch.browser = FALSE)"), base, port, refused)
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
  item <- function(id) sprintf(".rp-picker .rp-item[data-id=\"%s\"]", id)
  open <- function(id, step) {
    js(sprintf("document.querySelector('%s').click(); true", item(id)))
    expect_true(wait_for(sprintf("rpForm.subject().report.endsWith('|%s')", id)))
    idle()
    js(sprintf("$('#step a[data-value=%s]').tab('show'); true", step))
    idle()
  }
  save <- function() {
    .e2e_save(js, wait_for)
    idle()
  }
  spec <- file.path(base, "studies", "SAMPLE-01", "spec")
  files <- function() tools::md5sum(list.files(spec, recursive = TRUE, full.names = TRUE))
  label <- function(id) yaml::read_yaml(file.path(spec, "outputs", paste0(id, ".yml")))$label
  n_refused <- function() if (file.exists(refused)) length(readLines(refused)) else 0L

  # the list of studies that comes once its tab is left (a slow start), and one
  # drawn again while another tab is open: whole when the tab is opened
  invisible(b$Page$navigate(url, timeout_ = 90))
  expect_true(wait_for("window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected() && window.rpForm && $('#studies').hasClass('shiny-bound-output')"))
  app$suspend()
  js("$('#nav a[data-value=make]').tab('show'); true")
  Sys.sleep(0.5)
  app$resume()
  expect_true(wait_for("rpForm.subject().study === 'SAMPLE-01'"))
  idle(3000)
  js("$('#nav a[data-value=study]').tab('show'); true")
  expect_true(wait_for("/OTHER/.test($('#studies tbody').text())", 10))
  js("$('#studies tbody tr').attr('data-old', 1); $('#nav a[data-value=make]').tab('show'); true")
  idle()
  js("Shiny.setInputValue('refresh_studies', 1, {priority: 'event'}); true")
  expect_true(wait_for("HTMLWidgets.getInstance(document.getElementById('studies')).data", 20))
  # (each frame from the press on: the list of before is never in sight; with
  # none put aside a tab opened draws no table)
  js("window.saw = []; window.draws = []; $(document).on('preInit.dt', (e) => { draws.push($(e.target).closest('.datatables').attr('id')); });
    $('#nav a[data-value=study]').tab('show');
    (function f() { const o = $('#studies tbody tr:visible'); saw.push(o.length + (o.is('[data-old]') ? ' old' : ' new')); if (saw.length < 60) requestAnimationFrame(f); })(); true")
  expect_true(wait_for("saw.length === 60", 20))
  # (its rows are asked of the server: none for a frame or two)
  expect_identical(setdiff(unlist(js("saw")), "0 new"), "2 new")
  idle()
  drawn <- unlist(js("draws"))
  expect_identical(sum(drawn == "studies"), 1L, info = paste(drawn, collapse = " "))
  for (tab in c("make", "study", "make")) {
    js(sprintf("$('#nav a[data-value=%s]').tab('show'); true", tab))
    idle()
  }
  expect_identical(unlist(js("draws")), drawn)
  js("$('#nav a[data-value=make]').tab('show'); true")
  expect_true(wait_for("$('.rp-picker .rp-item').length > 3"))
  # (nothing checked: a dash in each; a check asked for: its counts come into
  # these rows, a click on one is not lost to a new one)
  expect_true(js("$('#rp-list .rp-item[data-id^=\"T-\"]').toArray().every(function(x) { return $(x).children('.rp-review-n').text() === '\u2013'; })"))
  js("$('#rp-list .rp-item').each(function() { this.wasThere = true; }); true")
  js("document.querySelector('#review-light').click(); true")
  expect_true(wait_for("/^[0-9]+[/][0-9]+[/][0-9]+$/.test($('#rp-list .rp-item[data-id=\"T-99-1\"] .rp-review-n').text().replace(/\\s/g, ''))"))
  idle(3000)
  expect_true(js("$('#rp-list .rp-item').toArray().every(function(x) { return x.wasThere; })"))
  expect_true(js("$('#rp-list .rp-item').toArray().every(function(x) { return $(x).children('.rp-review-n').length < 2; })"))
  reports <- c("T-14-1-1", "T-14-1-3")

  # the busy mark: a row of the report list pressed covers the form, which is
  # out of sight: no mark for that.  "Make a report" opened while it is
  # covered: the mark at once
  js("(() => { const h = document.documentElement.classList, b = document.body.classList, W = window.marks = []; let on = false;
    new MutationObserver(() => { const c = b.contains('rp-choosing'); if (c && !on) W.push(h.contains('rp-ring')); on = c; })
      .observe(document.body, {attributes: true}); return true; })()")
  js("$('#nav a[data-value=outputs]').tab('show'); true")
  expect_true(wait_for("$('#outputs tbody tr').length > 3 && $('#outputs tbody tr').is(':visible')"))
  idle()
  row <- "(() => { const r = $('#outputs tbody tr:not(.selected)')[0]; r.dispatchEvent(new MouseEvent('mousedown', {bubbles: true}));
    $(r).children()[1].click(); return true; })()"
  js(row)
  expect_true(wait_for("window.marks.length"))
  expect_identical(unlist(js("window.marks")), FALSE)
  idle()
  ring <- "document.documentElement.classList.contains('rp-ring')"
  # a row pressed and "Make a report" at once: the steps are never there covered
  # or without the report's head and no mark on (the longest such time, in ms)
  js("$('#nav a[data-value=outputs]').tab('show'); true")
  idle()
  bare <- js(sprintf("(async () => { const W = ms => new Promise(r => setTimeout(r, ms)), was = rpForm.subject().report;
    %s;
    $('#nav a[data-value=make]').tab('show');
    let from = null, most = 0, still = 0;
    for (const t0 = performance.now(); performance.now() - t0 < 30000 && still < 50; await W(10)) {
      const now = performance.now(), b = document.body.classList, seen = document.getElementById('step').offsetParent !== null;
      const open = b.contains('rp-choosing') || b.contains('rp-switching') || !$('#report_head [data-rp-head]').length;
      if (seen && open && !%s) { from = from === null ? now : from; most = Math.max(most, now - from); } else from = null;
      still = rpForm.subject().report !== was && !open ? still + 1 : 0;
    }
    return still < 50 ? 'not open' : most; })()", row, ring))
  expect_true(is.numeric(bare) && bare < 200, info = paste("bare:", bare))
  idle()

  # what the screen says of the report open: the field, the list's row, the
  # page form (its titles ...); as read from the files, for each
  screen <- function(id) {
    js(sprintf("JSON.stringify([document.getElementById('description').value, $('%s').text(),
      $('#page_form input, #page_form textarea').map((i, e) => e.value).get()])", item(id)))
  }
  fresh <- list()
  page_of <- function(id) wait_for(sprintf("$('#page_form input').first().val() === '%s' && !$('#page_form.recalculating').length", id))
  for (id in reports) {
    open(id, "page")
    expect_true(page_of(id))
    fresh[[id]] <- screen(id)
    expect_identical(js("document.getElementById('description').value"), label(id))
  }

  # the form still the old one's, typed in after the choice: before the server
  # has the other report, and when it has and the field still holds the old text
  for (ms in c(15, 300, 600)) for (r in list(reports, rev(reports))) {
    js("$('.shiny-notification-close').click(); true")
    open(r[1L], "page")
    was <- files()
    n <- n_refused()
    # (on a quick computer the new form may be there after 600 ms)
    held <- js(sprintf("(async () => { document.querySelector('%s').click(); await new Promise(r => setTimeout(r, %d));
      const e = document.getElementById('description');
      if (!e.closest('[inert]')) return false;
      e.value += ' OLD FORM';
      for (const ev of ['input', 'change']) e.dispatchEvent(new Event(ev, {bubbles: true})); return true;
    })()", item(r[2L]), ms))
    if (ms == 15) expect_true(held)
    if (held) expect_true(wait_for("/What you typed: .*OLD FORM/.test($('.shiny-notification').text())"))
    idle()
    save()
    expect_identical(files(), was)
    expect_identical(n_refused(), n + held)
    # (the screen shows what the files have: they are as they were)
    expect_true(page_of(r[2L]))
    expect_identical(screen(r[2L]), fresh[[r[2L]]])
  }
  # a press on the old form's card, twice; on its own form the same press works
  open(reports[1L], "content")
  was <- files()
  n <- n_refused()
  js(sprintf("(async () => { const x = document.createElement('button');
    x.setAttribute('onclick', \"Shiny.setInputValue('b_card_remove', {path: 'plan_labels', t: 1}, {priority: 'event'})\");
    document.querySelector('#builder_form').appendChild(x);
    document.querySelector('%s').click(); await new Promise(r => setTimeout(r, 15));
    x.click(); x.click(); return true; })()", item(reports[2L])))
  Sys.sleep(1)
  idle()
  save()
  expect_identical(files(), was)
  expect_identical(n_refused(), n + 2L)

  # a cell of a grid (the grid sends it by a script of its own): refused on
  # the old form, and said; taken on its own
  open(reports[1L], "page")
  js("$('#page_sheets_box').attr('open', true); true")
  idle()
  cell <- "const g = $('#page_form_box .html-widget-output').filter((i, e) => e.offsetParent)[0],
    h = HTMLWidgets.getInstance(g).hot, c = h.countCols() - 1;
    g.dispatchEvent(new PointerEvent('pointerdown', {bubbles: true}));"
  was <- files()
  n <- n_refused()
  js("$('.shiny-notification-close').click(); true")
  js(sprintf("(async () => { %s document.querySelector('%s').click(); await new Promise(r => setTimeout(r, 15));
    h.setDataAtCell(0, c, 'OLD GRID'); return true; })()", cell, item(reports[2L])))
  expect_true(wait_for("/screen of report T-14-1-1/.test($('.shiny-notification').text())"))
  idle()
  save()
  expect_identical(files(), was)
  expect_identical(n_refused(), n + 1L)
  open(reports[1L], "page")
  js(sprintf("(() => { %s h.setDataAtCell(0, c, 'OWN GRID'); return true; })()", cell))
  idle()
  expect_identical(n_refused(), n + 1L)
  js(sprintf("(() => { %s h.setDataAtCell(0, c, ''); return true; })()", cell))
  idle()

  # typed in one report, another chosen at once: the text is the first one's
  n <- n_refused()
  press <- function(sel) {
    at <- js(sprintf("(() => { const e = document.querySelector('%s'); e.scrollIntoView({block: 'center'});
      const r = e.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; })()", sel))
    for (ty in c("mousePressed", "mouseReleased")) {
      b$Input$dispatchMouseEvent(type = ty, x = at[[1L]], y = at[[2L]], button = "left", clickCount = 1)
    }
  }
  choose <- list(
    mouse = function(id) press(item(id)),
    script = function(id) js(sprintf("document.querySelector('%s').click(); true", item(id))),
    keys = function(id) {
      js(sprintf("$('.rp-picker .rp-item').removeClass('rp-focus'); $('%s').addClass('rp-focus');
        document.querySelector('.rp-picker').focus(); true", item(id)))
      for (ty in c("keyDown", "keyUp")) {
        b$Input$dispatchKeyEvent(type = ty, key = "Enter", code = "Enter", windowsVirtualKeyCode = 13)
      }
    })
  for (how in names(choose)) for (r in list(reports, rev(reports))) {
    open(r[1L], "page")
    mark <- paste("typed by", how, "in", r[1L])
    js("document.getElementById('description').focus(); true")
    b$Input$insertText(text = mark)
    # (a Japanese input method's text, not yet confirmed when the mouse leaves)
    if (how == "mouse") b$Input$imeSetComposition(text = "\u306b\u307b\u3093", selectionStart = 3L, selectionEnd = 3L)
    choose[[how]](r[2L])
    expect_true(wait_for("$('.modal.show #switch_save').length"))
    js("$('#switch_save').click(); true")
    expect_true(wait_for(sprintf("rpForm.subject().report.endsWith('|%s')", r[2L])))
    idle()
    expect_match(label(r[1L]), paste0(mark, if (how == "mouse") "\u306b\u307b\u3093"), fixed = TRUE)
    expect_no_match(label(r[2L]), mark, fixed = TRUE)
    # (and the screen says what each file has)
    expect_identical(js("document.getElementById('description').value"), label(r[2L]))
    open(r[1L], "page")
    expect_identical(js("document.getElementById('description').value"), label(r[1L]))
  }
  expect_identical(n_refused(), n, info = paste(readLines(refused), collapse = "\n"))
  # the same for a field that is sent when it is left (a template's)
  n <- n_refused()
  field <- "$('#rp_make input[id$=__x_label]')[0]"
  open("F-14-2-3", "content")
  expect_true(wait_for(sprintf("%1$s && %1$s.offsetParent && !%1$s.closest('[inert]')", field)))
  js(sprintf("(() => { const e = %s; e.focus(); e.select(); return true; })()", field))
  b$Input$insertText(text = "Months, typed just before")
  js(sprintf("document.querySelector('%s').click(); true", item(reports[1L])))
  expect_true(wait_for("$('.modal.show #switch_save').length"))
  js("$('#switch_save').click(); true")
  expect_true(wait_for("rpForm.subject().report.endsWith('|T-14-1-1')"))
  idle()
  expect_true(any(grepl("Months, typed just before", readLines(file.path(spec, "outputs", "F-14-2-3.yml")), fixed = TRUE)))
  expect_identical(n_refused(), n)

  # unsaved text in one report, the other chosen: while the app asks, the page
  # form of the other is drawn already and says its values.  They are not
  # dropped (the choice may be followed or not), and afterwards the form, its
  # values and the next edit are those of the report that is open
  page_id <- function() js("$('#page_form input').first().val()")
  for (answer in c("switch_cancel", "switch_discard", "switch_save")) {
    open(reports[2L], "page")
    n <- if (file.exists(refused)) length(readLines(refused)) else 0L
    kept <- label(reports[2L])
    js("document.getElementById('description').focus(); true")
    b$Input$insertText(text = answer)
    js("document.activeElement.blur(); true")
    idle()
    js(sprintf("document.querySelector('%s').click(); true", item(reports[1L])))
    expect_true(wait_for(sprintf("$('.modal.show #%s').length", answer)))
    idle()
    js(sprintf("$('#%s').click(); true", answer))
    stays <- if (answer == "switch_cancel") reports[2L] else reports[1L]
    expect_true(wait_for(sprintf("rpForm.subject().report.endsWith('|%s')", stays)))
    idle()
    expect_identical(page_id(), stays, info = answer)
    expect_true(js("!document.body.classList.contains('rp-choosing') && !$('[inert]').length"), info = answer)
    expect_identical(js("$('.rp-picker .rp-item.rp-now').attr('data-id')"), stays, info = answer)
    got <- if (file.exists(refused)) readLines(refused) else character()
    got <- got[seq_along(got) > n]
    expect_identical(grep("pgf_", got, value = TRUE), character(), info = answer)
    expect_identical(label(reports[2L]) != kept, answer == "switch_save", info = answer)
    js("document.getElementById('description').focus(); true")
    b$Input$insertText(text = " after")
    js("document.activeElement.blur(); true")
    idle()
    save()
    expect_match(label(stays), " after", fixed = TRUE)
    expect_identical(js("document.getElementById('description').value"), label(stays), info = answer)
  }
  # the cover comes off in every way: the open report chosen again (never put
  # on), one choice after another at once (one cover, off once, the last one
  # open), the folded chooser by the keys
  open(reports[1L], "page")
  js("(() => { window.covers = []; new MutationObserver(() => { const on = document.body.classList.contains('rp-choosing');
    if (on !== !!window.covers.at(-1)) window.covers.push(on); }).observe(document.body, {attributes: true}); return true; })()")
  covers <- function() unlist(js("window.covers.splice(0)"))
  uncovered <- "!document.body.classList.contains('rp-choosing') && !$('[inert]').length"
  marked <- function() js("$('.rp-picker .rp-item.rp-now').map((i, e) => e.getAttribute('data-id')).get().join()")
  js(sprintf("document.querySelector('%s').click(); true", item(reports[1L])))
  Sys.sleep(1)
  idle()
  expect_null(covers())
  was <- files()
  js(sprintf("(async () => { for (const s of ['%s', '%s', '%s']) { document.querySelector(s).click();
    await new Promise(r => setTimeout(r, 40)); } return true; })()", item(reports[2L]), item(reports[1L]), item("F-14-2-3")))
  expect_true(wait_for("rpForm.subject().report.endsWith('|F-14-2-3')"))
  expect_true(wait_for(uncovered))
  idle()
  expect_identical(covers(), c(TRUE, FALSE))
  expect_identical(marked(), "F-14-2-3")
  expect_identical(js("document.getElementById('description').value"), label("F-14-2-3"))
  # (no edit: nothing to save, no file changed.  The fields the server fills
  # say each report's text back, late: none may be taken for an edit)
  save()
  expect_identical(files(), was)
  js("$('.bslib-sidebar-layout:has(.rp-picker) > .collapse-toggle').click(); true")
  expect_true(wait_for("$('.rp-compact .selectize-input').is(':visible')"))
  idle()
  press <- function(key, code) {
    for (ty in c("keyDown", "keyUp")) b$Input$dispatchKeyEvent(type = ty, key = key, code = key, windowsVirtualKeyCode = code)
  }
  # (the list just opened is drawn once more, by a timer of selectize's own, and
  # that puts the arrow's place back: the arrow comes after that timer)
  js("$('.rp-compact select')[0].selectize.focus(); true")
  expect_true(wait_for("$('.rp-compact .selectize-dropdown .active').is(':visible')"))
  js("new Promise(r => setTimeout(() => r(true), 300))")
  press("ArrowDown", 40)
  expect_true(wait_for("$('.rp-compact .selectize-dropdown .active:visible').filter((i, e) => e.getAttribute('data-value') !== 'F-14-2-3').length"))
  press("Enter", 13)
  expect_true(wait_for("$('.rp-compact select').val() && rpForm.subject().report.endsWith('|' + $('.rp-compact select').val()) &&
    !rpForm.subject().report.endsWith('|F-14-2-3')"))
  expect_true(wait_for(uncovered))
  idle()

  # two choices there, one by a click and the next by the keys, while the server
  # does nothing (a slow one): the last one is open, no report again after
  # it, and a text not saved is asked about once and kept
  js("(() => { window.dlg = []; const t0 = performance.now(); let was = '';
    const say = (k, x) => window.dlg.push(Math.round(performance.now() - t0) + ' ' + k + ' ' + (x || ''));
    window.dlgsay = say;
    setInterval(() => { const m = $('.modal'); const s = m.length + '/' + $('.modal.show').length + '/' + $('.modal-backdrop').length + ' ' +
      m.map((i, e) => e.innerText.replace(/\\s+/g, ' ').slice(0, 110)).get().join(' || ') + ' <' + rpForm.subject().report + '> sel=' + $('.rp-compact select').val();
      if (s !== was) { was = s; say('see', s); } }, 10);
    for (const e of ['show', 'shown', 'hide', 'hidden']) $(document).on(e + '.bs.modal', () => say(e));
    document.addEventListener('click', (e) => say('click', e.target.id || e.target.className), true);
    $(document).on('shiny:inputchanged', (e) => { if (/^(target|switch_|dirty)/.test(e.name)) say('input', e.name + '=' + JSON.stringify(e.value)); });
    $(document).on('shiny:message', (e) => { const c = e.message && e.message.modal; if (c) say('server modal', c.type); });
    return true; })()")
  js("(() => { window.went = []; setInterval(() => { const v = rpForm.subject().report.split('|')[1];
    if (v !== window.went.at(-1)) window.went.push(v); }, 10); return true; })()")
  for (unsaved in c(FALSE, TRUE)) {
    from <- js("rpForm.subject().report.split('|')[1]")
    if (unsaved) {
      js("document.getElementById('description').focus(); true")
      b$Input$insertText(text = " kept words")
      js("document.activeElement.blur(); true")
      idle()
    }
    js("window.went = []; window.dlgsay('ROUND'); true")
    app$suspend()
    js(sprintf("(async () => { const s = $('.rp-compact select')[0].selectize; s.focus(); await new Promise(r => setTimeout(r, 300));
      $('.rp-compact .selectize-dropdown .option[data-value=\"%s\"]').trigger('click'); s.blur(); return true; })()",
               if (unsaved) "T-14-1-3" else "T-14-1-1"))
    js("$('.rp-compact select')[0].selectize.focus(); new Promise(r => setTimeout(() => r(true), 300))")
    press("ArrowDown", 40)
    press("Enter", 13)
    Sys.sleep(1.5)
    to <- js("$('.rp-compact select').val()")
    expect_false(to %in% c(from, "T-14-1-1", "T-14-1-3"))
    app$resume()
    if (unsaved) {
      expect_true(wait_for(sprintf("$('.modal.show #switch_save').length && $('.modal.show').text().includes('%s')", to)))
      idle()
      js("$('#switch_save').click(); true")
    }
    expect_true(wait_for(sprintf("rpForm.subject().report.endsWith('|%s')", to)))
    idle(3000)
    went <- unlist(js("window.went"))
    expect_identical(which(went %in% to), length(went), info = paste(went, collapse = " "))
    expect_identical(js("$('.rp-compact select').val()"), to)
    expect_identical(js("$('.modal.show').length"), 0L, info = paste("round unsaved =", unsaved, "from", from, "to", to, "::",
                                                                     paste(unlist(js("window.dlg")), collapse = " ;; ")))
    cat("DLG", unsaved, js("$('.modal.show').length"), "\n")
    expect_true(js(uncovered))
    if (unsaved) expect_match(label(from), "kept words", fixed = TRUE)
  }
  js("$('.bslib-sidebar-layout:has(.rp-picker) > .collapse-toggle').click(); true")
  idle()

  # Shiny's own words (which outputs are in sight) are no part of a form: an
  # output hidden during the choice is drawn when it is shown
  js(sprintf("(async () => { $('#step a[data-value=data]').tab('show'); document.querySelector('%s').click();
    await new Promise(r => setTimeout(r, 100)); $('#step a[data-value=page]').tab('show'); return true; })()",
             item(reports[2L])))
  expect_true(wait_for("$('#page_form input').filter((i, e) => e.value === 'T-14-1-3').length &&
    !$('#page_form').hasClass('recalculating')"))
  idle()
  expect_false(any(grepl("clientdata", if (file.exists(refused)) readLines(refused))))
  # another study opened with unsaved text: asked, the text saved in its own,
  # the cover off
  open(reports[1L], "page")
  js("document.getElementById('description').focus(); true")
  cat("FOCUS", js("(document.activeElement.id || document.activeElement.className) + ' dialogs ' + $('.modal.show').length"), "\n")
  b$Input$insertText(text = " before OTHER")
  js("document.activeElement.blur(); $('#nav a[data-value=study]').tab('show'); true")
  idle()
  other <- "$('#studies tbody tr').filter((i, e) => /OTHER/.test(e.textContent))[0]"
  expect_true(wait_for(other), info = js("'the list: ' + $('#studies').text() + ' | a dialog: ' + $('.modal.show').text() + ' | a note: ' + $('.shiny-notification').text()"))
  js(sprintf("%s.dispatchEvent(new MouseEvent('dblclick', {bubbles: true})); true", other))
  expect_true(wait_for("$('.modal.show .btn-primary').length"))
  js("$('.modal.show .btn-primary').click(); true")
  expect_true(wait_for("rpForm.subject().study === 'OTHER'"))
  expect_true(wait_for(uncovered))
  expect_match(label(reports[1L]), "before OTHER", fixed = TRUE)
  js(sprintf("%s.dispatchEvent(new MouseEvent('dblclick', {bubbles: true})); true", sub("OTHER", "SAMPLE-01", other)))
  expect_true(wait_for("rpForm.subject().study === 'SAMPLE-01'"))
  expect_true(wait_for(uncovered))
  js("$('#nav a[data-value=make]').tab('show'); true")
  idle()

  # at rest no part in sight is held
  for (st in c("data", "ard", "content", "page")) {
    js(sprintf("$('#step a[data-value=%s]').tab('show'); true", st))
    idle(2500)
    expect_identical(js("$('[inert]').filter((i, e) => e.offsetParent).length"), 0L)
  }
})

# A page of the class: an output inside one that is drawn again (Shiny fills
# the inner one from what the page has, without an event), a table in it, a
# field put in by a script, an output shown later.
fs_page <- function(refused, taken, port) {
  options(tflplanner.form_refused_file = refused)
  ns <- asNamespace("tflplanner")
  ui <- shiny::fluidPage(
    shiny::tags$script(shiny::HTML(ns$.updating_js)), shiny::tags$script(shiny::HTML(ns$.form_subject_js)), shiny::tags$script(shiny::HTML(ns$.keep_typing_js)),
    shiny::actionButton("b", "B"), shiny::actionButton("c", "C"), shiny::actionButton("z", "Z"), shiny::actionButton("i", "I"),
    shiny::actionButton("e", "E"), shiny::checkboxInput("p", "P", FALSE),
    shiny::selectInput("target", "T", c("A", "W"), selectize = FALSE),
    shiny::tags$button(id = "rp_choosing_show", "Show"),
    shiny::div(`data-rp-forms` = "report", shiny::uiOutput("outer"), shiny::div(id = "here"),
               shiny::conditionalPanel("input.p", shiny::uiOutput("later"))))
  server <- function(input, output, session) {
    now <- shiny::reactiveVal("S|A")
    shiny::observeEvent(input$b, now("S|B"))
    shiny::observeEvent(input$c, now("S|C"))
    shiny::observeEvent(input$e, now("S|E"))
    shiny::observeEvent(input$target, {
      now("S|W")
      Sys.sleep(4)
    }, ignoreInit = TRUE)
    ns$.form_subject_server(session, list(report = function() now()), identity)
    ns$.settle_server(session)
    output$outer <- shiny::renderUI({
      input$z
      if (now() == "S|E") stop("made up")
      shiny::tagList(shiny::h4(id = "of", now()), shiny::uiOutput("inner"), DT::DTOutput("tab"))
    })
    output$inner <- shiny::renderUI(shiny::textInput("x", "X", "x0"))
    output$tab <- DT::renderDT(data.frame(a = 1:2))
    output$later <- shiny::renderUI(shiny::h5(id = "late", now()))
    shiny::observeEvent(input$i, shiny::insertUI("#here", ui = shiny::textInput("y", "Y", "y0")))
    for (n in c("x", "y", "tab_rows_selected")) local({
      name <- n
      shiny::observeEvent(input[[name]], cat(name, input[[name]], "\n", file = taken, append = TRUE))
    })
  }
  shiny::runApp(shiny::shinyApp(ui, server), port = port, launch.browser = FALSE)
}

test_that("what comes into a part without a word is the part's: edited at once it is taken, a stale one is not (8-7-8)", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("TFLPLANNER_E2E"), "true"), "TFLPLANNER_E2E is not true")
  skip_if_not_installed("chromote")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)), "no Chrome")
  base <- normalizePath(withr::local_tempdir("form-subject"), "/")
  refused <- file.path(base, "refused.txt")
  taken <- file.path(base, "taken.txt")
  port <- httpuv::randomPort()
  dump("fs_page", file.path(base, "page.R"))
  code <- paste(.e2e_guard_code(), sprintf("source('%1$s/page.R'); fs_page('%2$s', '%3$s', %4$dL)",
                                           base, refused, taken, port))
  app <- processx::process$new(file.path(R.home("bin"), "Rscript"), c("-e", code),
                               env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)))
  withr::defer(app$kill())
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
  withr::defer(try(b$close(), silent = TRUE))
  js <- function(x) {
    r <- b$Runtime$evaluate(x, awaitPromise = TRUE, returnByValue = TRUE, timeout_ = 60)
    if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description)
    r$result$value
  }
  wait_for <- function(cond) {
    isTRUE(js(sprintf("(async () => { for (let i = 0; i < 600; i++) { if (%s) return true;
      await new Promise(r => setTimeout(r, 50)); } return false; })()", cond)))
  }
  lines <- function(f) if (file.exists(f)) readLines(f) else character()
  said <- function() length(lines(refused))
  # typed into the field at the very moment it is another one than before
  type_new <- function(id, press, text) {
    js(sprintf("(async () => { const was = document.getElementById('%1$s'); document.getElementById('%2$s').click();
      let e; do { await new Promise(r => setTimeout(r, 1)); e = document.getElementById('%1$s'); }
      while (!e || e === was || !$(e).hasClass('shiny-bound-input'));
      e.value = '%3$s'; for (const v of ['input', 'change']) e.dispatchEvent(new Event(v, {bubbles: true}));
      return true; })()", id, press, text))
    Sys.sleep(1.5)
  }
  invisible(b$Page$navigate(url, timeout_ = 60))
  expect_true(wait_for("window.rpForm && rpForm.subject().report === 'S|A' && $('#x').length && $('#tab tbody tr').length"))
  Sys.sleep(1.5)
  type_new("x", "z", "inner")
  type_new("y", "i", "inserted")
  js("$('#tab tbody tr')[1].dispatchEvent(new MouseEvent('mousedown', {bubbles: true})); true")
  js("$('#tab tbody td')[1].click(); true")
  Sys.sleep(1.5)
  expect_true(all(c("x inner ", "y inserted ") %in% lines(taken)))
  expect_true(any(grepl("^tab_rows_selected [0-9]", lines(taken))))
  expect_identical(said(), 0L)
  # other ways of text: a Japanese input method, the browser's undo (no key,
  # an input event)
  now <- function() js("document.getElementById('x').value")
  js("(() => { const e = document.getElementById('x'); e.focus(); e.select(); return true; })()")
  b$Input$imeSetComposition(text = "\u306b\u307b\u3093", selectionStart = 3L, selectionEnd = 3L)
  b$Input$insertText(text = "\u65e5\u672c")
  Sys.sleep(1.5)
  expect_identical(now(), "\u65e5\u672c")
  js("document.execCommand('undo'); true")
  Sys.sleep(1.5)
  got <- readLines(taken, encoding = "UTF-8")
  expect_true("x \u65e5\u672c " %in% got)
  expect_identical(trimws(utils::tail(grep("^x ", got, value = TRUE), 1L)), trimws(paste("x", now())))
  expect_identical(said(), 0L)
  # another subject: the field is not drawn again for it here, so its part is
  # held until the page has asked; a script's edit before that is refused
  n <- length(lines(taken))
  js("(async () => { const e = document.getElementById('x'); document.getElementById('b').click();
    while (rpForm.subject().report !== 'S|B') await new Promise(r => setTimeout(r, 1));
    e.value = 'stale'; for (const v of ['input', 'change']) e.dispatchEvent(new Event(v, {bubbles: true}));
    return true; })()")
  Sys.sleep(2)
  expect_false(any(grepl("stale", lines(taken))))
  expect_identical(said(), 1L)
  # then the new one's edits are taken, and what was hidden is drawn for it
  expect_true(wait_for("!$('[inert]').length"))
  js("(() => { const e = document.getElementById('x'); e.value = 'fresh';
    for (const v of ['input', 'change']) e.dispatchEvent(new Event(v, {bubbles: true})); return true; })()")
  js("document.getElementById('p').click(); true")
  expect_true(wait_for("$('#late').text() === 'S|B'"))
  Sys.sleep(1)
  expect_true("x fresh " %in% lines(taken))
  expect_identical(said(), 1L)
  # a text the app fills by itself (.text_unless_typed()) is no one's typing:
  # taken also then, before the page has asked (the AI tab's folder at a start)
  js("(async () => { const e = document.getElementById('x'); document.getElementById('c').click();
    while (rpForm.subject().report !== 'S|C') await new Promise(r => setTimeout(r, 1));
    Shiny.shinyapp.dispatchMessage(JSON.stringify({custom: {'tfl-text-unless-typed': {id: 'x', was: e.value, value: 'filled'}}}));
    return true; })()")
  Sys.sleep(2)
  expect_true("x filled " %in% lines(taken))
  expect_identical(said(), 1L)
  # the cover comes off when a part ends with an error; while the server works
  # long it says so; without an answer it offers the way out
  # (the busy mark: with the choice itself, before the server has said a word;
  # off with the cover, also after a choice that fails, one refused, and none)
  state <- function() js("['rp-choosing', 'rp-choosing-long', 'rp-choosing-lost'].filter(c => document.body.classList.contains(c)).join()")
  js("document.getElementById('e').click(); true")
  expect_true(wait_for("rpForm.subject().report === 'S|E' && $('#outer').hasClass('shiny-output-error')"))
  expect_true(wait_for("!document.body.classList.contains('rp-choosing') && !$('[inert]').length"))
  expect_true(wait_for("!document.documentElement.classList.contains('rp-ring')"))
  # (it goes soon after the last thing drawn in sight: no fixed wait, 0.6 s once)
  js("(() => { window.drawn = window.off = 0; const h = document.documentElement;
    $(document).on('shiny:value', e => { if (e.target.offsetParent) window.drawn = Date.now(); });
    new MutationObserver(() => { if (!h.classList.contains('rp-ring')) window.off = Date.now(); }).observe(h, {attributes: true, attributeFilter: ['class']});
    return true; })()")
  # (the steps, in sight as on "Make a report")
  js("$('body').append('<div id=step>1 data</div>'); true")
  js("rpForm.patience = 500; document.getElementById('b').click(); true")
  expect_true(wait_for("rpForm.subject().report === 'S|B' && !document.body.classList.contains('rp-choosing')"))
  expect_true(wait_for("!document.documentElement.classList.contains('rp-ring')"))
  expect_lt(js("window.off - window.drawn"), 500)
  expect_true(js("(() => { const e = document.getElementById('target'); e.value = 'W';
    e.dispatchEvent(new Event('change', {bubbles: true}));
    return document.documentElement.classList.contains('rp-ring'); })()"))
  expect_match(state(), "^rp-choosing")
  expect_true(wait_for("document.body.classList.contains('rp-choosing-long')"))
  expect_true(wait_for("rpForm.subject().report === 'S|W' && !document.body.classList.contains('rp-choosing')"))
  expect_true(wait_for("!document.documentElement.classList.contains('rp-ring')"))
  js("(() => { const s = Shiny.setInputValue; Shiny.setInputValue = (n, ...a) => n === 'rp_form_ask' ? 0 : s(n, ...a);
    document.getElementById('b').click(); return true; })()")
  expect_true(wait_for("document.body.classList.contains('rp-choosing-lost')"))
  expect_identical(js("$('[data-rp-forms]').prop('inert')"), TRUE)
  expect_true(wait_for("!document.documentElement.classList.contains('rp-ring')"))
  js("document.getElementById('rp_choosing_show').click(); true")
  expect_identical(state(), "")
  expect_identical(js("$('[inert]').length"), 0L)
  # a tab opened with a report open whose head is still to come: the mark with
  # the tab, off once the head is there -- and by itself when none ever comes;
  # none where no head is due (every row, a study without reports, a head that failed)
  tab <- function(id, class = "") js(sprintf("(() => { $('#step, #report_head').remove();
    $('body').append('<div id=step>1 data</div><div id=report_head class=%s></div>').attr('data-rp-id', %s);
    $(document).trigger('shown.bs.tab'); window.at = Date.now();
    return document.documentElement.classList.contains('rp-ring'); })()", shQuote(class, "cmd"), id))
  off <- function() wait_for("!document.documentElement.classList.contains('rp-ring')")
  expect_false(tab("'none such'"))
  expect_false(tab("$('#target').val()", "shiny-output-error"))
  expect_true(tab("$('#target').val()"))
  js("$('#report_head').html('<b data-rp-head=B>B</b>'); true")
  expect_true(off())
  expect_lt(js("window.off - window.at"), 4000)
  expect_true(tab("$('#target').val()"))
  expect_true(off())
  expect_gt(js("window.off - window.at"), 4500)
  js("$('#step, #report_head').remove(); true")
  # the form covered while its steps are out of sight (the report list's tab):
  # no mark; their tab opened while it is covered: the mark with the tab
  ring <- "document.documentElement.classList.contains('rp-ring')"
  js("$('body').append('<div id=step style=display:none>1 data</div>').removeAttr('data-rp-id').addClass('rp-choosing'); true")
  expect_false(js(sprintf("(() => { window.rpRingNow(); return %s; })()", ring)))
  expect_true(js(sprintf("(() => { $('#step').show(); $(document).trigger('shown.bs.tab'); return %s; })()", ring)))
  js("$('body').removeClass('rp-choosing'); true")
  expect_true(off())
  # short answers one after another are no work of 0.4 s; one of 0.4 s is
  turns <- function(ms) {
    js(sprintf("(async () => { const W = ms => new Promise(r => setTimeout(r, ms)), d = $(document); let on = false;
      for (const m of %s) { d.trigger('shiny:busy'); await W(m); on = on || %s; d.trigger('shiny:idle'); await W(20); }
      return on; })()", jsonlite::toJSON(ms), ring))
  }
  expect_false(turns(rep(150, 8)))
  expect_true(turns(c(50, 900)))
  expect_true(off())
})
