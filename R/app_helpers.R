# ---------------------------------------------------------------- server

.target_value <- function(target) {
  if (is.null(target) || identical(target, .all_rows)) return("")
  if (identical(target, .default_rows)) return(NA_character_)
  target
}

.na_blank <- function(d) {
  d[] <- lapply(d, function(v) ifelse(is.na(v), "", v))
  d
}

# as tall as its rows (and the spare one), up to a screenful; the viewer
# can drag it taller or shorter (.split_js)
# While the study has unsaved changes, leaving the page (reload, closing the
# tab) asks first; the server says when (message "tflplanner-dirty").
# The builder's preview says "Updating" from the moment the builder writes a
# change to the sheets (the server says so) until the new table arrives.
# a DataTable drawn while its tab was hidden measured its columns 0 px wide
# (headers one letter a line): when a tab, pill or sidebar shows, the tables
# in sight measure again
# the fields of a data greyed while its code (R) is written
.adata_code_js <- "
$(document).on('input change', '#adata_code', function() {
  $('#adata_gui').toggleClass('rp-greyed', $(this).val().trim() !== '');
});
"

# the runs table's "Reading ..." line: shown while the table is (re)made,
# gone once it is drawn
.status_loading_js <- "
$(document).on('shiny:recalculating', function(e) {
  if (e.target && e.target.id === 'status') $('#status_loading').show();
});
$(document).on('shiny:value shiny:error', function(e) {
  if (e.name === 'status') $('#status_loading').hide();
});
"

# A table drawn while hidden has its header columns out of line: fitted
# again when it shows.  Only the tables inside what was shown (a tab, a
# folded part opened, an output drawn), once for all that showed at the same
# time: fitting every table of the app on each of these (a form opens with
# several folded parts, each a toggle) measured thousands of cells and took
# seconds.
# The top bar's height as --rp-top on the page (it wraps on a narrow
# window): the sticky panes start under it
.sticky_top_js <- "
(function() {
  function put() {
    var n = document.querySelector('nav.navbar.navbar-static-top');
    if (!n) return;
    document.documentElement.style.setProperty('--rp-top', n.offsetHeight + 'px');
  }
  $(function() {
    put();
    var n = document.querySelector('nav.navbar.navbar-static-top');
    if (n && window.ResizeObserver) new ResizeObserver(put).observe(n);
    $(window).on('resize', put);
  });
})();
"

# Update preview's (i): what it does, and what it does not (#428)
.preview_tip <- "Makes this report's ARD in an R of its own, only when it is needed. The saved ARD files are not changed."

.dt_adjust_js <- "
(function() {
  var roots = [], timer = null;
  function fit() {
    timer = null;
    var rs = roots; roots = [];
    if (!(window.jQuery && jQuery.fn.dataTable)) return;
    var all = rs.indexOf(document) >= 0;
    jQuery.fn.dataTable.tables({visible: true}).forEach(function(tb) {
      if (all || rs.some(function(r) { return r.contains(tb); })) {
        jQuery(tb).DataTable().columns.adjust();
      }
    });
  }
  // a table that came while its place was hidden: DT keeps it for the next
  // resize, and Shiny tells of none when the place is as large as before.
  // Drawn at once, before the page is painted with the table of before.
  function draw(root) {
    if (!(window.jQuery && window.HTMLWidgets)) return;
    jQuery(root).find('.datatables.shiny-bound-output').addBack('.datatables.shiny-bound-output').each(function() {
      var w = HTMLWidgets.getInstance(this);
      if (!w || !w.data || !this.offsetWidth) return;
      w.data.lazyRender = false;
      jQuery(this).data('shiny-output-binding').binding.resize(this, this.offsetWidth, this.offsetHeight);
    });
  }
  function adjust(root) {
    if (!root) return;
    draw(root);
    roots.push(root);
    if (!timer) timer = setTimeout(fit, 0);
  }
  function pane(e) {
    var sel = e.target && e.target.getAttribute &&
      (e.target.getAttribute('data-bs-target') || e.target.getAttribute('href'));
    var p = sel && sel.charAt(0) === '#' ? document.querySelector(sel) : null;
    return p || document;
  }
  document.addEventListener('shown.bs.tab', function(e) { adjust(pane(e)); });
  document.addEventListener('shown.bs.collapse', function(e) { adjust(e.target); });
  document.addEventListener('toggle', function(e) {
    if (e.target && e.target.open) adjust(e.target);
  }, true);
  if (window.jQuery) jQuery(document).on('shiny:visualchange', function(e) { adjust(e.target); });
})();
"

# The Runs tab's list of reports of a run (or a report set): the filter hides
# the reports whose ID or description does not hold the words typed; "Tick
# the shown" / "Untick the shown" then tick or untick just those, so a set is
# made from the reports a filter picks.
.batch_filter_js <- "
function rpBatchBoxes() {
  return Array.prototype.slice.call(document.querySelectorAll('#batch_reports .checkbox'));
}
function rpBatchFilter() {
  var q = (document.getElementById('batch_q').value || '').toLowerCase().split(/ +/).filter(Boolean);
  rpBatchBoxes().forEach(function(b) {
    var s = (b.textContent || '').toLowerCase();
    b.style.display = q.every(function(w) { return s.indexOf(w) >= 0; }) ? '' : 'none';
  });
}
function rpBatchShown(mode) {
  var ids = rpBatchBoxes().filter(function(b) { return b.style.display !== 'none'; })
    .map(function(b) { return b.querySelector('input').value; });
  Shiny.setInputValue('batch_shown', {mode: mode, ids: ids, n: Math.random()}, {priority: 'event'});
}
"

# A report's own select (its population, its page pattern, the data its
# code reads) is drawn again for each report, and sends a value when it is
# drawn too.  That value can reach the server after another report is
# chosen, and was written to that one (#418).  So the select is drawn in
# .for_report(), and only the user's change is written: it comes as
# <id>_by = {report, value}, the report the select was drawn for, and is
# written only when that report is the one chosen now (.report_pick()).
.report_pick_js <- "
$(document).on('change', '[data-tfl-report] select', function() {
  var w = $(this).closest('[data-tfl-report]');
  var v = $(this).val();
  if (v === null || v === undefined) v = [];
  Shiny.setInputValue(this.id + '_by',
    {report: w.attr('data-tfl-report'), value: v, n: Math.random()},
    {priority: 'event'});
});
"
.for_report <- function(tag, id) shiny::div(`data-tfl-report` = id, tag)
# the value of a change sent for `id`: NULL when it was sent for another
# report (or none); character(0) when nothing is chosen
.report_pick <- function(ev, id) {
  if (!is.list(ev) || is.null(id) || !identical(ev$report, id)) return(NULL)
  as.character(unlist(ev$value))
}

# One press, one act: a button pressed is grey, and a second press on it does
# nothing, from its click until the server has done what it asked (idle),
# for every action button of the app.  A button that starts nothing on the
# server is free again after 0.4 s; one drawn again meanwhile is a new one.
# `data-rp-again` on a button: it may be pressed again while the server works.
.one_press_js <- "
(function() {
  var held = [], begun = false, t = null;
  function free() {
    clearTimeout(t); t = null; begun = false;
    held.forEach(function(b) { b.classList.remove('rp-pressed'); b.removeAttribute('aria-disabled'); });
    held = [];
  }
  document.addEventListener('click', function(e) {
    var b = e.target && e.target.closest ? e.target.closest('button.action-button') : null;
    if (!b || b.hasAttribute('data-rp-again')) return;
    if (held.indexOf(b) >= 0) {
      e.preventDefault();
      e.stopImmediatePropagation();
      return;
    }
    held.push(b);
    b.classList.add('rp-pressed');
    b.setAttribute('aria-disabled', 'true');
    if (!begun) { clearTimeout(t); t = setTimeout(free, 400); }
  }, true);
  // (work in several turns, or a poll's moment before the press is taken:
  // free once the server stays idle for 0.1 s)
  $(document).on('shiny:busy', function() { if (held.length) { begun = true; clearTimeout(t); t = null; } });
  $(document).on('shiny:idle', function() {
    if (held.length && begun) { clearTimeout(t); t = setTimeout(free, 100); }
  });
  $(document).on('shiny:disconnected', free);
})();
"

.updating_js <- "
// The veil (the page's busy state, CSS rp-user-busy) only for work the
// user started: a busy state that begins within 1.5 s of a click, a key or
// a changed field.  A run in the background followed by the poll is not.
// Editing a field (text, text area, select) and Save do not veil either: the
// page stays as it is while the server takes the value in and saves (#51).
(function() {
  var last = 0;
  var quiet = 'input:not([type=button]):not([type=submit]):not([type=radio]):not([type=checkbox]), textarea, select, .selectize-control, .form-control, #save';
  ['mousedown', 'keydown', 'change'].forEach(function(ev) {
    document.addEventListener(ev, function(e) {
      if (e.target && e.target.closest && e.target.closest(quiet)) return;
      last = Date.now();
    }, true);
  });
  $(document).on('shiny:busy', function() {
    // (a template report: only its right pane shows it is busy, #440)
    var b = document.body.classList;
    if (b.contains('rp-tpl') && !b.contains('rp-switching')) return;
    if (Date.now() - last < 1500) document.documentElement.classList.add('rp-user-busy');
  });
  $(document).on('shiny:idle', function() {
    document.documentElement.classList.remove('rp-user-busy');
  });
  // The busy mark (CSS rp-ring): on when the server has been busy for 0.4 s
  // without a break, off once the server, asked when it is idle, says that
  // nothing in sight is still to come (.settle_server()) -- so work in
  // several turns shows one steady mark, and a background poll (busy a
  // moment now and then) shows none.  Something drawn in sight since the
  // question: asked again
  var ring = document.documentElement.classList, busyNow = false, onT = null, offT = null;
  var asks = 0, askT = null, drew = false;
  function onSoon() {
    if (!busyNow || onT || window.rpLate || ring.contains('rp-ring')) return;
    onT = setTimeout(function() { onT = null; if (busyNow && !window.rpLate) ring.add('rp-ring'); }, 400);
  }
  $(document).on('shiny:busy', function() { busyNow = true; onSoon(); });
  // (window.rpLate: the server draws a step the user does not wait for,
  // .tpl_js -- no mark, till the user does something: then as ever.  Only what
  // the user does: the page's own words to the server, a drawn step's fields
  // among them, are no act)
  function rpNotLate() {
    if (!window.rpLate) return;
    window.rpLate = false;
    onSoon();
  }
  document.addEventListener('pointerdown', rpNotLate, true);
  document.addEventListener('keydown', rpNotLate, true);
  ['input', 'drop'].forEach(function(k) {
    document.addEventListener(k, function(e) { if (e.isTrusted) rpNotLate(); }, true);
  });
  // (another report chosen: on from the choice, not from the server's word --
  // it may still be at work --, and on while the page covers the report's
  // form or its step is not drawn yet, where the steps are on the screen (a row
  // of the report list pressed: no mark for the form out of sight): a
  // report open before its steps were ever shown among them, its head to come
  // -- for 5 s: a head that never comes holds nothing)
  var tabAt = 0;
  function headDue() {
    var id = document.body.getAttribute('data-rp-id'), h = $('#report_head');
    return Date.now() - tabAt < 5000 && !!id && $('#target').val() === id &&
      !h.hasClass('shiny-output-error') && h.find('[data-rp-head]').attr('data-rp-head') !== id;
  }
  function opening() {
    var b = document.body.classList, s = document.getElementById('step');
    return !!s && s.offsetParent !== null && (b.contains('rp-switching') || headDue() ||
      (b.contains('rp-choosing') && !b.contains('rp-choosing-lost')));
  }
  // (asked after the page's own word for the outputs drawn, rpKick; an idle
  // server that does not answer in 5 s holds nothing)
  function offSoon() {
    if (offT || askT || !ring.contains('rp-ring')) return;
    offT = setTimeout(function() {
      offT = null;
      if (opening() || window.rpKick) return offSoon();
      drew = false;
      askT = setTimeout(function late() {
        if (busyNow) askT = setTimeout(late, 5000); else answered(true);
      }, 5000);
      Shiny.setInputValue('rp_settle', ++asks, {priority: 'event'});
    }, 20);
  }
  function answered(lost) {
    clearTimeout(askT);
    askT = null;
    if (opening() || (!lost && (drew || window.rpKick))) return offSoon();
    ring.remove('rp-ring');
    onSoon();
  }
  $(document).on('shiny:value shiny:error', function(e) {
    if (e.target && e.target.offsetParent) drew = true;
  });
  $(document).on('shiny:connected', function() {
    Shiny.addCustomMessageHandler('rp-settled', function(x) { if (askT && x.n === asks) answered(); });
  });
  window.rpRingNow = function() {
    if (!opening()) return;
    ring.add('rp-ring');
    offSoon();
  };
  $(document).on('shown.bs.tab', function() { tabAt = Date.now(); window.rpRingNow(); });
  $(document).on('shiny:idle', function() {
    busyNow = false;
    clearTimeout(onT);
    onT = null;
    offSoon();
  });
  $(document).on('shiny:disconnected', function() { busyNow = false; ring.remove('rp-ring'); });
  // (the session's start is the user's too: the page veiled from its load
  // till the server has been idle for a second -- the start's later steps,
  // the study opened, drawn too: the first screen usable -- or the
  // connection is lost, its own notice then shown.  The background poll,
  // busy a moment every few seconds, does not hold it)
  var h = document.documentElement.classList, done = null;
  h.add('rp-starting');
  $(document).on('shiny:busy', function() { clearTimeout(done); });
  $(document).on('shiny:idle', function() {
    if (!h.contains('rp-starting') || !(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected())) return;
    clearTimeout(done);
    done = setTimeout(function() { h.remove('rp-starting'); }, 1000);
  });
  $(document).on('shiny:disconnected', function() { clearTimeout(done); h.remove('rp-starting'); });
  // (a study being opened: from the server's first answer, which names the
  // tab to show, till that tab's list has its rows.  The server is idle for a
  // moment between the two.  Idle for 3 s with no list drawn: let go)
  var openT = null;
  function opened() { clearTimeout(openT); h.remove('rp-opening'); }
  $(document).on('shiny:connected', function() {
    Shiny.addCustomMessageHandler('rp-opening', function(x) { h.add('rp-opening'); });
    // (the Runs tab waits for its states: CSS rp-runs-wait)
    Shiny.addCustomMessageHandler('rp-runs-wait', function(on) { h.toggle('rp-runs-wait', on === true); });
  });
  $(document).on('shiny:busy', function() { clearTimeout(openT); });
  $(document).on('shiny:idle', function() {
    clearTimeout(openT);
    if (h.contains('rp-opening')) openT = setTimeout(opened, 3000);
  });
  $(document).on('draw.dt', '#outputs', function() { if (h.contains('rp-opening')) setTimeout(opened, 0); });
  $(document).on('shiny:disconnected', opened);
})();
$(document).on('shiny:connected', function() {
  Shiny.addCustomMessageHandler('builder-updating', function(x) {
    $('#builder_updating').removeClass('d-none');
    $('#builder_preview').css('opacity', 0.4);
    clearTimeout(window.rpUpd);
    window.rpUpd = setTimeout(function() {
      $('#builder_updating').addClass('d-none');
      $('#builder_preview').css('opacity', 1);
    }, 30000);
  });
});
$(document).on('shiny:value', function(e) {
  if (e.name === 'builder_preview') {
    $('#builder_updating').addClass('d-none');
    $('#builder_preview').css('opacity', 1);
    // in part scope the preview opens on the page the part's rows start on
    // (the pages are one under the other, in the Result tab's own scroll)
    setTimeout(function() {
      var pre = document.getElementById('builder_preview');
      var m = pre && pre.querySelector('[data-part-page]');
      var right = pre && pre.closest('.tab-pane');
      if (!right) return;
      var pg = m ? pre.querySelectorAll('.rp-pv-page')[parseInt(m.getAttribute('data-part-page'), 10) - 1] : null;
      // (the table again: back to the first page)
      if (!m) {
        if (right.getAttribute('data-rp-part-at')) { right.scrollTop = 0; right.removeAttribute('data-rp-part-at'); }
        return;
      }
      if (!pg) { right.scrollTop = 0; return; }
      right.setAttribute('data-rp-part-at', m.getAttribute('data-part-page'));
      right.scrollTop += pg.getBoundingClientRect().top - right.getBoundingClientRect().top - m.offsetHeight - 4;
    }, 60);
  }
});
// \"Open in cards\" on a part's card: the cards of the part are drawn again,
// and the bar over them (Editing: ...) is brought into view, below the
// page's sticky bar
(function() {
  var want = 0;
  $(document).on('click', '[data-rp-scope-jump]', function() { want = Date.now(); });
  $(document).on('shiny:value', function(e) {
    if (e.name !== 'builder_form' || !want || Date.now() - want > 8000) return;
    want = 0;
    setTimeout(function() {
      var el = document.querySelector('.rp-part-scope');
      if (!el) return;
      rpScrollToEl(el, 12);
    }, 300);
  });
})();
// The builder's form is drawn again after an edit that changes its
// shape (a heading or the order in the code list of variable, a row of
// one's own): the page keeps its place instead of jumping to the top.
(function() {
  var y = null;
  // A part card's Apply / Start: the cards come back shorter (the ones above
  // are drawn again, their lazy parts not yet there), so the same scroll
  // offset would leave the card off screen.  The card keeps its place on
  // the screen instead, while the rest of the form fills in.
  var keep = null;
  $(document).on('click', '.rp-part button[data-path]', function() {
    var c = $(this).closest('.rp-card')[0];
    keep = c ? {path: c.getAttribute('data-path'), top: c.getBoundingClientRect().top, t: Date.now()} : null;
  });
  $(document).on('shiny:outputinvalidated', function(e) {
    if (e.name === 'builder_form') y = rpScrollY();
  });
  $(document).on('shiny:value', function(e) {
    if (e.name !== 'builder_form' || y === null) return;
    var at = y;
    y = null;
    if (keep && Date.now() - keep.t < 30000) {
      var k = keep;
      keep = null;
      [0, 150, 600, 1500, 3000].forEach(function(ms) {
        setTimeout(function() {
          var c = $('.rp-card').filter(function() { return this.getAttribute('data-path') === k.path; })[0];
          if (c) rpScrollBy(c.getBoundingClientRect().top - k.top);
        }, ms);
      });
      return;
    }
    setTimeout(function() { rpScrollTo(at); }, 0);
    setTimeout(function() { rpScrollTo(at); }, 150);
  });
})();
// No update with nothing in it.  shiny's batch of inputs (InputBatchSender,
// since its task queue of 2022: 1.11, the oldest DESCRIPTION allows, to
// 1.16 and its main) queues a send for every input set -- it never marks
// one as queued -- though the first sends them all: a form drawn again (its
// inputs bound anew, ~200) sent ~200 empty updates on 1.14, each a round
// trip and a flush on the server.  Only for those versions (a newer one is
// left as it is till checked).  The fault is rstudio/shiny#4436, its fix
// rstudio/shiny#4438: remove this once a shiny with that fix is released.
// The updates with inputs are sent as they were, in order.
$(document).on('shiny:connected', function() {
  var app = Shiny.shinyapp;
  var v = String(Shiny.version || '');
  if (!/^1[.]1[1-6][.]/.test(v)) return;
  if (app.rpNoEmpty) return;
  app.rpNoEmpty = true;
  var send = app.sendInput;
  app.sendInput = function(values) {
    if (values && typeof values === 'object' && !Object.keys(values).length) return;
    return send.call(this, values);
  };
});
// Outputs shown just now (a part drawn, a panel opened): shiny resumes a
// hidden output after the update that shows it and schedules none, so it
// waited for some unrelated timer (seconds).  A word to the server once
// they are bound starts that update.
(function() {
  $(document).on('shiny:bound', function(e) {
    if (e.bindingType !== 'output') return;
    clearTimeout(window.rpKick);
    window.rpKick = setTimeout(function() {
      window.rpKick = null;
      Shiny.setInputValue('rp_kick', Date.now(), {priority: 'event'});
    }, 30);
  });
})();
// An analysis opened in step 1 (a click, a new one, a copy): its form, below
// the list and often below the window's edge, is brought into view -- when
// another analysis is drawn, not when the same one is drawn again
(function() {
  var last = null;
  $(document).on('shiny:value', function(e) {
    if (e.name !== 'ard_stat_ui') return;
    setTimeout(function() {
      var out = document.getElementById('ard_stat_ui');
      var h = out && out.querySelector('[data-an]');
      var id = h ? h.getAttribute('data-an') : null;
      if (!id || id === last) { last = id; return; }
      last = id;
      var el = out;
      // an output with no box of its own (display: contents): its frame
      while (el && !el.getClientRects().length) el = el.parentElement;
      if (!el || !el.offsetParent) return;
      var top = el.getBoundingClientRect().top;
      if (top < 0 || top > window.innerHeight * 0.55) {
        el.scrollIntoView({behavior: 'smooth', block: 'start'});
      }
    }, 80);
  });
})();
// The top tabs the chosen report's kind has nothing on: faded
$(document).on('shiny:connected', function() {
  // an element brought into view (the runs' list once a run starts, #1203
  // G15), when it is drawn: tried for a few seconds
  Shiny.addCustomMessageHandler('rp-into-view', function(id) {
    var n = 0, go = function() {
      // (a field: its row -- a pick list's own element is never shown)
      var e = document.getElementById(id);
      e = e && (e.closest('.rp-tpl-arg-row') || e.closest('.form-group') || e);
      if (e && e.offsetParent) e.scrollIntoView({block: 'center', behavior: 'smooth'});
      else if (n++ < 20) setTimeout(go, 250);
    };
    go();
  });
  Shiny.addCustomMessageHandler('rp-idle-tabs', function(x) {
    $('#nav a[data-value], #step a[data-value]').each(function() {
      $(this).toggleClass('rp-idle', x.indexOf($(this).attr('data-value')) >= 0);
    });
  });
  // a step the chosen report's kind has none of (a listing's ARD): shut,
  // with its reason as the tab's title; open on the first step when it was
  // the one shown
  Shiny.addCustomMessageHandler('rp-step-disable', function(x) {
    var a = $('#step a[data-value=' + x.step + ']');
    a.toggleClass('disabled', !!x.disabled);
    if (x.disabled) a.attr({'aria-disabled': 'true', title: x.title}); else a.removeAttr('aria-disabled title');
    // the step's body, but its note (a listing's ARD step: the message only)
    if (x.step === 'ard') $('#step_ard').children().not('#ard_kind_note').toggleClass('d-none', !!x.disabled);
    if (x.disabled && a.hasClass('active')) {
      var first = $('#step a[data-value]').first();
      first.tab('show');
      Shiny.setInputValue('step', first.attr('data-value'));
    }
  });
  // a field greyed (`on`) or not, what is typed in it kept
  Shiny.addCustomMessageHandler('rp-disable', function(x) {
    var el = document.getElementById(x.id);
    if (el) el.disabled = !!x.on;
  });
  // the ARD definition of the chosen report: hidden for a figure that has
  // none of its own (it reads none, or a table's)
  Shiny.addCustomMessageHandler('rp-ard-def', function(x) {
    // (a class, not display: the row is d-flex !important)
    $('#ard_split').toggleClass('d-none', !x);
    $('#ard_layout').parent().toggleClass('d-none', !x);
  });
});
// The study ARD's list: a double click on a row opens that report's ARD
$(document).on('dblclick', '#ard_state tbody tr', function() {
  var id = $(this).find('td').first().text();
  if (id) Shiny.setInputValue('ard_state_dbl', id, {priority: 'event'});
});
// Save: says \"Saving...\" at once and cannot be pressed again until the
// server has finished (it then draws the button and the state anew).
$(document).on('click', '#save', function() {
  var b = $(this), saving = b.attr('data-saving');
  setTimeout(function() { b.prop('disabled', true).text(saving); }, 0);
  $('#save_state').html('<span class=\"text-muted me-2\">' + saving + '</span>');
});
"

# A dialog shown over another takes the page's
# locked scroll as the page's own and puts it back on closing: the page would
# never scroll again.  When the last dialog has gone, the lock goes.
.modal_scroll_js <- "
// a selectize list opened in a dialog is drawn in <body>: the dialog's body
// scrolls and would clip it under the footer
(function() {
  var st = document.createElement('style');
  st.textContent = 'body > .selectize-dropdown { z-index: 2000 !important; } ' +
    'body > .selectize-dropdown .selectize-dropdown-content { max-height: 22vh; }';
  document.head.appendChild(st);
  function wrap() {
    var f = jQuery.fn.selectize;
    if (!f || f.tflBody) return;
    jQuery.fn.selectize = function(opts) {
      if (opts && typeof opts === 'object' && this.closest('.modal').length && !opts.dropdownParent)
        opts.dropdownParent = 'body';
      return f.apply(this, arguments);
    };
    jQuery.fn.selectize.tflBody = true;
    for (var k in f) if (f.hasOwnProperty(k)) jQuery.fn.selectize[k] = f[k];
  }
  wrap();
  jQuery(wrap);
})();
// One dialog at a time, the last one asked for.  Shiny puts it into the page
// in the place of the one before, which knows nothing of it: one still waiting
// for its backdrop then came up beside it, out of every button's reach; one
// just closing gave the page its scroll back.  (Those emptied are Bootstrap 5's
// own steps, taken when a transition ends)
(function() {
  var up = null;
  $(document).on('show.bs.modal', function(e) {
    if (e.target.id !== 'shiny-modal') return;
    var M = window.bootstrap && bootstrap.Modal;
    var old = up && up !== e.target && M && M.getInstance(up);
    up = e.target;
    if (!old) return;
    old._showElement = old._hideModal = old._focustrap.activate = old._scrollBar.reset = function() {};
    old._focustrap.deactivate();
    old._backdrop.dispose();
    old._element.remove();
  });
  $(document).on('hidden.bs.modal', function(e) { if (up === e.target) up = null; });
})();
$(document).on('hidden.bs.modal', function() {
  if (!document.querySelector('.modal.show')) {
    document.body.style.removeProperty('overflow');
    document.body.style.removeProperty('padding-right');
  }
});
// (its list being in <body>, a dialog closed with a list open left the list
// floating on the page, #869.)  Esc with a list open closes the list, not
// the dialog, as anywhere else; a dialog closing closes its lists.
(function() {
  function sel(el) {
    var c = el && el.closest ? el.closest('.modal .selectize-control') : null;
    var s = c ? jQuery(c).siblings('.selectized')[0] : null;
    return s && s.selectize;
  }
  document.addEventListener('keydown', function(e) {
    if (e.key !== 'Escape') return;
    var s = sel(e.target);
    if (s && s.isOpen) { s.close(); e.preventDefault(); e.stopPropagation(); }
  }, true);
  $(document).on('hide.bs.modal', function(e) {
    jQuery(e.target).find('.selectized').each(function() {
      if (this.selectize) this.selectize.close();
    });
  });
})();
"

.unsaved_js <- "
(function() {
  var dirty = false;
  $(document).on('shiny:connected', function() {
    Shiny.addCustomMessageHandler('tflplanner-dirty', function(x) { dirty = !!x; });
  });
  // RStudio's Shiny window and Viewer show no dialog: they only refuse to
  // close.  There, nothing is held (the Close button asks instead).
  var inRStudio = /RStudio/i.test(navigator.userAgent);
  window.addEventListener('beforeunload', function(e) {
    if (dirty && !inRStudio) { e.preventDefault(); e.returnValue = ''; }
  });
  // the app has stopped (Close): say so, and close the window if allowed
  $(document).on('shiny:connected', function() {
    Shiny.addCustomMessageHandler('tflplanner-closed', function(x) {
      dirty = false;
      var d = document.createElement('div');
      d.style.padding = '3rem';
      d.style.fontSize = '1.1rem';
      d.textContent = x;
      document.body.innerHTML = '';
      document.body.appendChild(d);
      window.close();
    });
  });
})();
"

.grid_height <- function(n) {
  as.integer(min(max(28 + 23 * (n + 1L) + 20, 100), 420))
}

# A sheet as an editable grid.  `choices` offers values in a dropdown;
# the columns named in `closed` accept nothing else (a typo is refused in
# the cell rather than saved), the others take free text too.
# The catalog's datasets as choices ("ADSL (ADaM)"), and any of `have` it
# does not list, as they are: a value the choices lack is not replaced
.ds_choices <- function(cat_ds, have = character()) {
  ch <- if (length(cat_ds$dataset)) stats::setNames(
    cat_ds$dataset, paste0(cat_ds$dataset, " (", cat_ds$level, ")")) else character()
  gone <- setdiff(have[!is.na(have) & nzchar(have)], ch)
  c(ch, stats::setNames(gone, gone))
}

.grid <- function(d, sheet, key, choices, closed = character(),
                  select = FALSE, read_only = character(), spare = 1L,
                  read_only_rows = integer(), locked_rows = NULL) {
  d <- .na_blank(d)
  if (!nrow(d)) d[1L, ] <- ""
  h <- rhandsontable::rhandsontable(
    d, rowHeaders = TRUE, useTypes = FALSE, stretchH = "all",
    height = .grid_height(nrow(d)), minSpareRows = spare, planner_key = key,
    selectCallback = select)
  # (a grid with every column read only has no rows to insert or remove)
  all_ro <- length(d) > 0L && all(names(d) %in% read_only)
  h <- rhandsontable::hot_context_menu(h, allowRowEdit = !all_ro,
                                       allowColEdit = FALSE)
  for (cn in names(choices)) {
    if (cn %in% names(d) && length(choices[[cn]])) {
      shut <- cn %in% closed
      h <- suppressWarnings(rhandsontable::hot_col(
        h, cn, type = "dropdown", source = c("", choices[[cn]]),
        strict = shut, allowInvalid = !shut))
    }
  }
  # (a report's ID on one line)
  if ("output_id" %in% names(d)) {
    n <- max(9L, nchar(as.character(d$output_id)), na.rm = TRUE)
    h <- suppressWarnings(rhandsontable::hot_col(h, "output_id", width = 28L + 8L * n))
  }
  # (columns kept as they are: shown, not typed into)
  for (cn in intersect(read_only, names(d))) {
    h <- suppressWarnings(rhandsontable::hot_col(h, cn, readOnly = TRUE))
  }
  # (rows kept as they are -- a code list that is one of the study's)
  rows <- read_only_rows[read_only_rows >= 1L & read_only_rows <= nrow(d)]
  # (cell by cell: hot_row() of rhandsontable 0.3.6, the oldest version
  # allowed, takes one row at a time and counts the rows for the columns)
  for (r in rows) {
    for (cc in seq_along(d)) h <- rhandsontable::hot_cell(h, r, cc, readOnly = TRUE)
  }
  # (many rows shown only -- the template reports' among every report's: by one
  # function of the page, not a setting a cell; given for no row too, as the
  # grid drawn again keeps the last one)
  if (!is.null(locked_rows)) {
    h$x$cells <- DT::JS(sprintf(
      "function(row) { return [%s].indexOf(row) < 0 ? {} : {readOnly: true}; }",
      paste(locked_rows - 1L, collapse = ",")))
  }
  h
}

# The rows a grid sends back, each as long as the grid is wide.  A row
# typed into the spare row starting from a dropdown column arrives with
# fewer cells than columns, and hot_to_r() -- which lays the cells out row
# by row -- then cannot rebuild the table: that is a new row, not an error.
.grid_rows_full <- function(rows, width) {
  if (!length(width) || width < 1L || !is.list(rows)) return(rows)
  lapply(rows, function(r) {
    r <- as.list(r)
    r <- r[seq_len(min(length(r), width))]
    if (length(r) < width) r[(length(r) + 1L):width] <- list(NULL)
    lapply(r, function(x) if (is.null(x)) NA else x)
  })
}

# ARD columns whose values can only be one of their choices (the study's
# datasets, populations and analysis data).  `method` stays open: besides
# the keywords it takes any pkg::function.
.ard_closed_columns <- c("data", "dataset", "population_id", "denominator",
                         "from", "subjects_in")

# The choices of an analyses row's `from` (tflspec B-5): the objects an item
# can read -- the analysis data, the items given a `name`, the datasets
.ard_from_choices <- function(ard) {
  nm <- ard$analyses[["name"]]
  nm <- nm[!is.na(nm) & nzchar(nm)]
  unique(c(ard$analysis_data$data_id, nm, ard$datasets$dataset))
}

# tflspec's column help is English; the app shows it in its language
.help_table <- function(sheet) {
  rd <- tflspec::tfl_spec_columns(sheet)
  rd$sheet <- NULL
  rd$description <- tr(rd$description)
  rd
}

# A folder opened in the system's file manager (Explorer, Finder,
# xdg-open): the app runs on this computer (the button is not shown on a
# server)
.open_folder <- function(path) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  # (the tests put their own opener here: no window)
  opener <- getOption("tflplanner.open_folder", .external_browser)
  opener(normalizePath(path))
  invisible(TRUE)
}

.dt <- function(d, ..., selection = "single", escape = TRUE) {
  DT::datatable(d, rownames = FALSE, selection = selection, escape = escape,
                options = list(dom = "t", paging = FALSE, ordering = FALSE,
                               scrollX = TRUE, ...))
}

# several reports' metadata as one: what any of them offers
.merge_meta <- function(ms) {
  ms <- Filter(Negate(is.null), ms)
  if (!length(ms)) return(NULL)
  if (length(ms) == 1L) return(ms[[1L]])
  keys <- list()
  for (m in ms) for (k in names(m$keys)) keys[[k]] <- unique(c(keys[[k]],
                                                               m$keys[[k]]))
  v <- do.call(rbind, lapply(ms, `[[`, "variables"))
  list(keys = keys, by = unique(unlist(lapply(ms, `[[`, "by"))),
       hierarchy = unique(unlist(lapply(ms, `[[`, "hierarchy"))),
       variables = v[!duplicated(v$variable), , drop = FALSE],
       contexts = unique(unlist(lapply(ms, `[[`, "contexts"))),
       stats = unique(unlist(lapply(ms, `[[`, "stats"))),
       columns = unique(unlist(lapply(ms, `[[`, "columns"))))
}
