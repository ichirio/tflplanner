# The right of each step of making a report: three tabs, SPEC | Code |
# Result -- the step's rows of the definition (edited there, what the form
# on the left cannot say too), the program written from them (to read: a
# program is written, never edited here), what running it makes (to look
# at).  The form on the left, then these: form => SPEC => code => result,
# left to right.  The tabs take what they show as UI: the grids, code
# and previews the app already draws (shiny draws none of a hidden tab,
# so a result is made only while its tab is open).

# not a card: a card around the sheets' own card makes the inner one a fill
# item of a box with no height, and every grid in it 0 px high
#' @noRd
result_tabs_ui <- function(id, spec, code, result, lang = "en", selected = "spec", ard = NULL,
                           ard_code = NULL, data = NULL) {
  # a template report's tabs are named for what they are (Template SPEC,
  # Report code, Report result), shown while body.rp-tpl; a code report's
  # keep SPEC | Code | Result
  lab <- function(plain, tpl) if (is.null(ard)) plain else shiny::tagList(
    shiny::span(class = "rp-lab-plain", plain), shiny::span(class = "rp-lab-tpl", tr(tpl, lang)))
  shiny::div(
    class = paste("rp-tabs border rounded p-2", if (!is.null(ard)) "rp-tabs-ard"),
    bslib::navset_underline(
      id = id, selected = selected,
      bslib::nav_panel(lab("SPEC", "Template SPEC"), value = "spec", shiny::div(class = "pt-2", spec)),
      # (a template report's data: the data part of its program, the
      # datasets it leaves -- the first thing the program makes)
      if (!is.null(data)) bslib::nav_panel(tr("Data", lang), value = "data", shiny::div(class = "pt-2", data)),
      # (a template report's ARD is made in steps of its own, code => result,
      # after its SPEC and before the report's -- tabs shown only for such a report)
      # (the analysis step's: the object chosen above the tabs, the ARD or
      # another the analysis program makes -- #1290)
      if (!is.null(ard_code)) bslib::nav_panel(tr("Analysis code", lang), value = "ard_code", shiny::div(class = "pt-2", ard_code)),
      if (!is.null(ard)) bslib::nav_panel(tr("Analysis result", lang), value = "ard", shiny::div(class = "pt-2", ard)),
      bslib::nav_panel(lab(tr("Code", lang), "Report code"), value = "code", shiny::div(class = "pt-2", code)),
      bslib::nav_panel(lab(tr("Result", lang), "Report result"), value = "result", shiny::div(class = "pt-2", result))))
}

# Code to read: its lines numbered, a button to copy it.  No field to edit:
# a program is written from the definition.
#' @noRd
code_view <- function(output_id, lang = "en") {
  shiny::div(
    class = "rp-code rp-code-view",
    shiny::div(class = "rp-code-tools",
               shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary py-0",
                                  `data-copy` = output_id, tr("Copy", lang))),
    shiny::verbatimTextOutput(output_id))
}

.result_tabs_css <- "
@media (min-width: 992px) {
  /* the page scrolls, not the sidebar layout's main: its overflow (auto)
     would make it the box a sticky pane sticks in, and it never scrolls */
  .bslib-sidebar-layout > .main { overflow-x: clip; overflow-y: visible; }
  /* beside the form, SPEC | Code | Result stays in view as the form scrolls:
     the table as it prints beside the row being changed */
  .rp-tabs { position: sticky; top: calc(var(--rp-top, 0px) + .5rem); align-self: start;
    max-height: calc(100vh - var(--rp-top, 0px) - 1rem); overflow-y: auto; }
  /* in the table's pane (a flex column) the tabs fill its width, as the ARD card above does */
  .rp-b-right > .rp-tabs { align-self: stretch; }
  .rp-split.rp-lay-stack > .rp-tabs, .rp-split.rp-lay-one > .rp-tabs {
    position: static; max-height: none; overflow-y: visible; }
}
/* the two ARD tabs belong to a template report (body.rp-tpl): shown for
   it, greyed out and not selectable (.disabled) when it makes no ARD; a
   code report has neither.  Five short tabs in one row */
body:not(.rp-tpl) :is(#table_right, #fig_right, #lf_right) > .nav-item:has(> a[data-value^=\"ard\"]) { display: none; }
body:not(.rp-tpl) :is(#table_right, #fig_right, #lf_right) > .nav-item:has(> a[data-value=\"data\"]) { display: none; }
/* a template report's tabs, each step its own (#1290, 4-1-2-3): data its
   Data, analysis the code and result of the object chosen above the tabs,
   content the report's code and result.  Its SPEC is the template frame's,
   in any step (4-1-2-4).  A report that makes no ARD shows the report's
   result in its analysis step */
body.rp-tpl :is(#table_right, #fig_right, #lf_right) > .nav-item:has(> a[data-value=\"spec\"]) { display: none; }
body.rp-tpl .rp-make[data-step=\"data\"] :is(#table_right, #fig_right, #lf_right) > .nav-item:not(:has(> a[data-value=\"data\"])) { display: none; }
body.rp-tpl.rp-ard .rp-make[data-step=\"ard\"] :is(#table_right, #fig_right, #lf_right) > .nav-item:not(:has(> a[data-value^=\"ard\"])) { display: none; }
body.rp-tpl:not(.rp-ard) .rp-make[data-step=\"ard\"] :is(#table_right, #fig_right, #lf_right) > .nav-item:not(:has(> a[data-value=\"result\"])) { display: none; }
body.rp-tpl .rp-make[data-step=\"content\"] :is(#table_right, #fig_right, #lf_right) > .nav-item:not(:has(> a:is([data-value=\"code\"], [data-value=\"result\"]))) { display: none; }
/* (the ARD's line above the tabs is the analysis step's: not in the
   other steps of a template report -- Update preview stays) */
body.rp-tpl .rp-make:not([data-step=\"ard\"]) .rp-ard-card { display: none; }
.rp-step-ard-only { display: none; }
.rp-tpl-obj .form-group { margin-bottom: 0; }
.rp-tpl-obj select { font-size: .85rem; padding-top: .15rem; padding-bottom: .15rem; }
body.rp-tpl.rp-ard .rp-make[data-step=\"ard\"] .rp-step-ard-only { display: block; }
body:not(.rp-tpl) :is(#table_right, #fig_right, #lf_right) .rp-lab-tpl,
body.rp-tpl :is(#table_right, #fig_right, #lf_right) .rp-lab-plain { display: none; }
/* (six tabs in a narrow column: the row scrolls sideways, not onto two lines) */
:is(#table_right, #fig_right, #lf_right) { flex-wrap: nowrap; white-space: nowrap;
  overflow-x: auto; overflow-y: hidden; scrollbar-width: thin; }
:is(#table_right, #fig_right, #lf_right) .nav-link.disabled { opacity: .4; }
.rp-tpl-right { min-width: 0; max-width: 100%; }
/* a template figure's and listing's pane: Update preview above the tabs,
   both in view as the card beside them scrolls; in it only the tab shown
   scrolls, so the tab row stays in view.  (No align-self: start: the grid
   item is a flex column, and it would shrink the pane to its content --
   the table's pane, .rp-b-right, fills its column) */
@media (min-width: 992px) {
  .rp-tpl-right { position: sticky; top: calc(var(--rp-top, 0px) + .5rem); }
  .rp-tpl-right > .rp-tabs { position: static; max-height: calc(100vh - var(--rp-top, 0px) - 4rem);
    display: flex; flex-direction: column; overflow: hidden; }
  .rp-tpl-right > .rp-tabs > .tabbable { display: flex; flex-direction: column; flex: 1 1 auto; min-height: 0; }
  .rp-tpl-right > .rp-tabs > .tabbable > .tab-content { flex: 1 1 auto; min-height: 0; overflow-y: auto; }
}
/* the ARD result's wide grid must not widen the pane past its column */
.rp-tabs-ard, .rp-tabs-ard .tabbable,
.rp-tabs-ard .tab-content, .rp-tabs-ard .tab-pane { min-width: 0; max-width: 100%; }
:is(#table_right, #fig_right, #lf_right) .nav-link { padding-left: .6rem; padding-right: .6rem; }
.rp-code-view { position: relative; }
.rp-code-view .rp-code-tools { position: absolute; right: .5rem; top: .35rem; z-index: 2; }
.rp-code-view pre { counter-reset: rp-line; padding-top: 1.8rem; }
.rp-code-view pre .rp-ln { counter-increment: rp-line; display: block; }
/* a data step's code: a long line wraps in the pane (its column clips
   what is wider, so a scrollbar would not show) */
#adata_code_view { white-space: pre-wrap; overflow-wrap: anywhere; }
.rp-code-view pre .rp-ln::before { content: counter(rp-line); display: inline-block;
  width: 3em; margin-right: .75em; text-align: right; color: #9ca3af;
  -webkit-user-select: none; user-select: none; }
"

# the lines of a code view numbered once its text is in; the copy button
# copies the text without the numbers; a grid drawn while its tab was hidden
# draws again when the tab shows
.result_tabs_js <- "
$(document).on('shiny:value', function(e) {
  var pre = document.getElementById(e.name);
  if (!pre || !$(pre).closest('.rp-code-view').length) return;
  // (the text the value brings: two values in a row would else read the
  // first one's numbered lines back as one line)
  var sent = typeof e.value === 'string' ? e.value : null;
  setTimeout(function() {
    var text = sent !== null ? sent : pre.textContent;
    pre.dataset.text = text;
    pre.innerHTML = '';
    text.split('\\n').forEach(function(l) {
      var s = document.createElement('span');
      s.className = 'rp-ln';
      s.textContent = l.length ? l : ' ';
      pre.appendChild(s);
    });
  }, 0);
});
$(document).on('shown.bs.tab', '.rp-tabs', function() {
  setTimeout(function() {
    $('.rp-tabs .rhandsontable:visible').each(function() {
      var w = window.HTMLWidgets && HTMLWidgets.find('#' + this.id);
      if (w && w.hot) w.hot.render();
    });
  }, 0);
});
// the first page (step 3): fit to the pane's width by default; actual
// size (100%) when asked, remembered in this browser
function rpPageFitOn() {
  try { return window.localStorage.getItem('rp-page-fit') !== '0'; } catch (e) { return true; }
}
function rpPageFitApply() {
  var on = rpPageFitOn();
  $('.rp-page-wrap').each(function() {
    var page = $(this).find('.rp-page')[0];
    if (!page) return;
    page.style.zoom = 1;
    if (on && page.scrollWidth > 0) {
      page.style.zoom = Math.min(1, this.clientWidth / page.scrollWidth);
    }
  });
  $('#page_fit').toggleClass('active', on);
}
function rpPageFit(on) {
  try { window.localStorage.setItem('rp-page-fit', on ? '1' : '0'); } catch (e) {}
  rpPageFitApply();
}
$(document).on('shiny:value', function(e) {
  if (e.name === 'page_sample') setTimeout(rpPageFitApply, 0);
});
$(window).on('resize', function() { rpPageFitApply(); });
$(document).on('shown.bs.tab', '.rp-tabs', function() { setTimeout(rpPageFitApply, 0); });
// a read-only text's copy button (the SPEC dialog, #1290): its words say
// it was copied for a moment
$(document).on('click', '[data-copy-pre]', function() {
  var pre = document.getElementById($(this).attr('data-copy-pre'));
  if (!pre || !navigator.clipboard) return;
  var b = $(this), was = b.text();
  navigator.clipboard.writeText(pre.textContent).then(function() {
    b.text(b.attr('data-copied'));
    setTimeout(function() { b.text(was); }, 1500);
  }, function() {});
});
$(document).on('click', '.rp-code-view [data-copy]', function() {
  var pre = document.getElementById($(this).data('copy'));
  if (!pre) return;
  var text = pre.dataset.text || pre.textContent;
  var b = $(this), was = b.text();
  var done = function() { b.text('\\u2713'); setTimeout(function() { b.text(was); }, 1200); };
  if (navigator.clipboard) navigator.clipboard.writeText(text).then(done, function() {});
});
"

# The column beside the steps of making a report (app_ui()'s preview_col,
# #1234): the steps on the left, what they make on the right.  Wide
# (lg): side by side, the column sticky, its width the one dragged at its
# left edge (kept in this browser), folded to a strip by its button (open
# by default); narrow: the column under the cards.  A code report's data
# and analysis steps have panes of their own, and a code figure's content
# is its designer: the column is not shown there (#rp_make's data-step,
# data-kind, data-code: .preview_col_js).
.preview_col_css <- "
.rp-make-left { min-width: 0; }
/* the steps' pills on one line at any width: tighter when narrow, the
   row scrolls sideways before it wraps */
#step { flex-wrap: nowrap; white-space: nowrap; overflow-x: auto; overflow-y: hidden; scrollbar-width: none; }
@media (max-width: 1279.98px) {
  #step > .nav-item > .nav-link { padding: .35rem .6rem; font-size: .95rem; }
}
.rp-preview-col { position: relative; min-width: 0; }
.rp-preview-body, .rp-page-right, .rp-page-right > .rp-tabs { min-width: 0; max-width: 100%; }
.rp-preview-bar { display: flex; justify-content: flex-end; }
.rp-preview-fold { font-size: .8rem; padding: 0 .25rem; }
.rp-preview-grip { display: none; }
.rp-make:is([data-kind=''], :not([data-kind])) > .rp-preview-col { display: none; }
body:not(.rp-tpl) .rp-make:is([data-step='data'], [data-step='ard']) > .rp-preview-col { display: none; }
body:not(.rp-tpl) .rp-make[data-step='content']:is([data-kind='figure'], [data-code='yes']) > .rp-preview-col { display: none; }
@media (min-width: 992px) {
  .rp-make { display: flex; align-items: flex-start; gap: 0; }
  .rp-make-left { flex: 1 1 0; padding-right: .75rem; }
  .rp-preview-col { flex: 0 0 var(--rp-preview-w, 50%); max-width: calc(100% - 22rem);
    position: sticky; top: calc(var(--rp-top, 0px) + .5rem); padding-left: .75rem; }
  .rp-preview-grip { display: block; position: absolute; left: 0; top: 0; bottom: 0; width: .5rem;
    cursor: col-resize; border-left: 1px solid #dee2e6; z-index: 6; }
  .rp-preview-grip:hover, .rp-make.rp-dragging .rp-preview-grip { border-left: 3px solid var(--bs-primary, #0d6efd); }
  .rp-make.rp-dragging { user-select: none; cursor: col-resize; }
  .rp-make.rp-preview-closed > .rp-preview-col { flex: 0 0 auto; max-width: none; }
  .rp-make.rp-preview-closed .rp-preview-grip { display: none; }
  /* every step's pane, one rule: fitted to the window; its head (Update
     preview, the ARD's line, the tab row) stays in view and only the tab
     shown scrolls.  The boxes around it clip (overflow: clip, not hidden:
     a box that hides can still be scrolled -- by a scrollIntoView, a
     focus -- and would take the tab row out of view) */
  .rp-preview-col :is(.rp-b-right, .rp-tpl-right, .rp-page-right) {
    height: calc(100vh - var(--rp-top, 0px) - 2.75rem); max-height: none; position: static;
    display: flex; flex-direction: column; min-height: 0; overflow: clip !important; }
  .rp-preview-col :is(.rp-b-right, .rp-tpl-right, .rp-page-right) > :not(.rp-tabs) { flex: 0 0 auto; }
  .rp-preview-col :is(.rp-b-right, .rp-tpl-right, .rp-page-right) > .rp-tabs {
    position: static; max-height: none; flex: 1 1 auto; min-height: 0; align-self: stretch;
    display: flex; flex-direction: column; overflow: clip !important; }
  .rp-preview-col :is(.rp-b-right, .rp-tpl-right, .rp-page-right) > .rp-tabs > .tabbable {
    display: flex; flex-direction: column; flex: 1 1 auto; min-height: 0; overflow: clip; }
  .rp-preview-col :is(.rp-b-right, .rp-tpl-right, .rp-page-right) > .rp-tabs > .tabbable > .nav {
    flex: 0 0 auto; }
  .rp-preview-col :is(.rp-b-right, .rp-tpl-right, .rp-page-right) > .rp-tabs > .tabbable > .tab-content {
    flex: 1 1 auto; min-height: 0; overflow: clip; }
  .rp-preview-col :is(.rp-b-right, .rp-tpl-right, .rp-page-right) > .rp-tabs > .tabbable > .tab-content > .tab-pane.active {
    height: 100%; overflow-y: auto; overflow-x: hidden; }
}
/* (the tab row in the column: six tabs in one row at its usual width) */
.rp-preview-col :is(#table_right, #fig_right, #lf_right) .nav-link { font-size: 13.5px;
  padding-left: .45rem; padding-right: .45rem; }
/* the ARD result, the datasets' first rows: the compact table of the
   other previews (small text, low rows), wide ones scroll sideways in it */
.rp-preview-col .rp-tabs table.dataTable, .rp-preview-col .rp-data-head table { font-size: 12.5px; }
.rp-preview-col .rp-tabs table.dataTable > :is(thead, tbody) > tr > :is(th, td) {
  padding: 2px 6px; line-height: 1.35; white-space: nowrap; }
.rp-preview-col .rp-tabs .dataTables_wrapper { font-size: 12.5px; }
.rp-preview-col .rp-tabs table.dataTable thead :is(input, select) { font-size: 11.5px; padding: 1px 4px;
  height: auto; min-height: 0; }
.rp-preview-col .rp-data-head { overflow-x: auto; }
.rp-preview-col .rp-data-head td, .rp-preview-col .rp-data-head th { white-space: nowrap; padding: 2px 6px; }
.rp-preview-col .rp-data-note { border-left: 3px solid #d1d5db; padding-left: .5rem; }
/* the code of the data rows: about 12 lines, the rest scrolls in it, so
   the datasets below are in view */
.rp-tabs .tab-pane .rp-data-code pre { max-height: calc(12 * 1.5em + 2.4rem); overflow-y: auto; }
.rp-make.rp-preview-closed .rp-preview-body { display: none; }
@media (max-width: 991.98px) {
  .rp-preview-col { margin-top: 1rem; }
}
"

.preview_col_js <- "
(function() {
  var KEY_W = 'tflplanner.preview_w', KEY_OPEN = 'tflplanner.preview_open';
  function make() { return document.getElementById('rp_make'); }
  function store(k, v) { try { localStorage.setItem(k, v); } catch (e) {} }
  function read(k) { try { return localStorage.getItem(k); } catch (e) { return null; } }
  function relayout() {
    setTimeout(function() {
      window.dispatchEvent(new Event('resize'));
      if (window.jQuery && jQuery.fn.dataTable) {
        jQuery.fn.dataTable.tables({visible: true, api: true}).columns.adjust();
      }
    }, 50);
  }
  // the step shown, the report's kind, a content of its own code: on #rp_make
  function step() {
    var m = make();
    if (!m) return;
    var a = document.querySelector('#step .nav-link.active');
    m.setAttribute('data-step', (a && a.getAttribute('data-value')) || 'data');
  }
  // a step opened: its own view in front (a template report's) -- data
  // its Data, analysis its object's result (the report's result when it
  // makes no ARD: the tab shown there, #1290), content the report's
  // result, page the page
  var VIEW = {data: 'data', ard: 'ard', content: 'result', page: 'result'};
  function view() {
    var m = make();
    if (!m || !document.body.classList.contains('rp-tpl')) return;
    var st = m.getAttribute('data-step'), v = VIEW[st];
    if (!v) return;
    var ids = st === 'page' ? ['page_right'] : ['table_right', 'lf_right', 'fig_right'];
    ids.forEach(function(id) {
      var a = $('#' + id + ' a[data-value=' + v + ']');
      if (!a.length || a.hasClass('disabled')) a = $('#' + id + ' a[data-value=result]');
      a.tab('show');
    });
  }
  $(document).on('shown.bs.tab', '#step', function() { step(); view(); });
  // ... and another report opened (body's data-rp-id: .tpl_js); the same
  // report's messages (an Update preview) leave the tab shown as it is
  var shownId = null;
  new MutationObserver(function() {
    var id = document.body.getAttribute('data-rp-id');
    if (id === shownId) return;
    shownId = id;
    setTimeout(function() { step(); view(); }, 0);
  }).observe(document.body, {attributes: true, attributeFilter: ['data-rp-id']});
  $(document).on('shiny:value', function(e) {
    var m = make();
    if (!m) return;
    if (e.name === 'report_kind') m.setAttribute('data-kind', e.value || '');
    if (e.name === 'content_is_code') m.setAttribute('data-code', e.value || '');
  });
  // folded or open (open by default), kept in this browser
  function fold(open) {
    var m = make(), b = document.getElementById('rp_preview_fold');
    if (!m || !b) return;
    m.classList.toggle('rp-preview-closed', !open);
    b.textContent = open ? b.getAttribute('data-open') : b.getAttribute('data-closed');
    b.setAttribute('aria-expanded', open ? 'true' : 'false');
    store(KEY_OPEN, open ? '1' : '0');
    relayout();
  }
  $(document).on('click', '#rp_preview_fold', function() {
    fold(make().classList.contains('rp-preview-closed'));
  });
  // its width: the divider dragged (the cards keep 22rem at least)
  function width(px) {
    var m = make();
    if (!m) return;
    var w = m.getBoundingClientRect().width;
    if (!(w > 0)) return;
    var f = Math.min(0.75, Math.max(0.3, px / w));
    m.style.setProperty('--rp-preview-w', (f * 100).toFixed(1) + '%');
    store(KEY_W, f.toFixed(3));
  }
  var drag = false;
  $(document).on('mousedown', '.rp-preview-grip', function(e) {
    drag = true;
    make().classList.add('rp-dragging');
    e.preventDefault();
  });
  $(document).on('mousemove', function(e) {
    if (!drag) return;
    width(make().getBoundingClientRect().right - e.clientX);
  });
  $(document).on('mouseup', function() {
    if (!drag) return;
    drag = false;
    make().classList.remove('rp-dragging');
    relayout();
  });
  $(function() {
    var m = make();
    if (!m) return;
    var f = parseFloat(read(KEY_W));
    if (f >= 0.3 && f <= 0.75) m.style.setProperty('--rp-preview-w', (f * 100).toFixed(1) + '%');
    fold(read(KEY_OPEN) !== '0');
    step();
  });
  // the report list beside the steps (sidebar #side): narrower than 1280
  // px it starts folded, so the cards and the preview have the room; the
  // user's own open or fold is kept in this browser and wins after
  var KEY_SIDE = 'tflplanner.side_open';
  function side() {
    var s = document.getElementById('side');
    return s && s.closest('.bslib-sidebar-layout');
  }
  function sideStart() {
    var l = side(), S = window.bslib && window.bslib.Sidebar;
    var sb = l && S && S.getInstance(l);
    if (!sb) return false;
    var mine = read(KEY_SIDE);
    var open = mine === '1' ? true : mine === '0' ? false : window.innerWidth >= 1280;
    sb.toggle(open ? 'open' : 'close', true);
    return true;
  }
  $(document).on('shiny:connected', function() {
    var n = 0;
    (function again() { if (!sideStart() && ++n < 20) setTimeout(again, 100); })();
  });
  $(document).on('click', '.bslib-sidebar-layout > .collapse-toggle', function() {
    var l = side();
    if (!l || this.parentElement !== l) return;
    setTimeout(function() { store(KEY_SIDE, l.classList.contains('sidebar-collapsed') ? '0' : '1'); }, 0);
  });
})();
"
