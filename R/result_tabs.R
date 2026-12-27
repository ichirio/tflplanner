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
result_tabs_ui <- function(id, spec, code, result, lang = "en", selected = "spec", tpl = FALSE) {
  # (a template report's code tab is its R code, each step's own: the
  # step's parts in the tabs, .rp-at-*; a code report's keeps "Code")
  code_lab <- if (!tpl) tr("Code", lang) else shiny::tagList(
    shiny::span(class = "rp-lab-plain", tr("Code", lang)),
    shiny::span(class = "rp-lab-tpl", tr("R code", lang)))
  shiny::div(
    class = paste("rp-tabs border rounded p-2", if (tpl) "rp-tabs-ard"),
    bslib::navset_underline(
      id = id, selected = selected,
      bslib::nav_panel("SPEC", value = "spec", shiny::div(class = "pt-2", spec)),
      bslib::nav_panel(code_lab, value = "code", shiny::div(class = "pt-2", code)),
      bslib::nav_panel(tr("Result", lang), value = "result", shiny::div(class = "pt-2", result))))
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
/* a template report's tabs, SPEC | R code | Result in every step (#1290,
   4-1-2-3): each tab holds each step's part (.rp-at-data, .rp-at-ard,
   .rp-at-content), the step shown (.rp-make's data-step) its own.  A code
   report's tabs are its content's (.rp-at-content always).  A template
   report that makes no ARD shows its content's in its analysis step */
.rp-at-data, .rp-at-ard { display: none; }
body.rp-tpl .rp-make[data-step=\"data\"] .rp-at-data { display: block; }
body.rp-tpl.rp-ard .rp-make[data-step=\"ard\"] .rp-at-ard { display: block; }
body.rp-tpl .rp-make[data-step=\"data\"] .rp-at-content,
body.rp-tpl.rp-ard .rp-make[data-step=\"ard\"] .rp-at-content { display: none; }
.rp-objs > .rp-obj-bar .form-select { font-size: .85rem; width: auto; max-width: 16rem;
  padding-top: .15rem; padding-bottom: .15rem; }
body:not(.rp-tpl) :is(#table_right, #fig_right, #lf_right, #page_right) .rp-lab-tpl,
body.rp-tpl :is(#table_right, #fig_right, #lf_right, #page_right) .rp-lab-plain { display: none; }
/* (a narrow column: the row scrolls sideways, not onto two lines) */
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
// a step's objects (.tpl_objs_ui(), #1290): the one picked shown, the
// others hidden -- nothing runs; the pick kept for its list (data-key)
// as the result is drawn again
var rpObjPick = {};
function rpObjShow(box) {
  var sel = box.querySelector('select.rp-obj-pick');
  if (!sel) return;
  var want = rpObjPick[box.getAttribute('data-key')];
  if (want !== undefined && Array.prototype.some.call(sel.options, function(o) { return o.value === want; })) sel.value = want;
  $(box).children('.rp-obj').each(function() {
    var on = this.getAttribute('data-obj') === sel.value;
    this.style.display = on ? '' : 'none';
    if (on) $(this).trigger('shown');
  });
  if (window.jQuery && jQuery.fn.dataTable) jQuery.fn.dataTable.tables({visible: true, api: true}).columns.adjust();
}
$(document).on('change', 'select.rp-obj-pick', function() {
  var box = $(this).closest('.rp-objs')[0];
  rpObjPick[box.getAttribute('data-key')] = this.value;
  rpObjShow(box);
});
$(document).on('shiny:value', function() {
  setTimeout(function() { document.querySelectorAll('.rp-objs').forEach(rpObjShow); }, 0);
});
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
.rp-make.rp-preview-closed .rp-preview-body { display: none; }
@media (max-width: 991.98px) {
  .rp-preview-col { margin-top: 1rem; }
}
"

# How the page scrolls in "Create report" at 992 px and wider:
#   "c": the page does not scroll; the cards on the left scroll in their
#        own box, and the preview column on the right has one scroll bar,
#        for the tab shown, with its head (Update preview, the ARD's line,
#        the tab row) left in place;
#   "a": the page scrolls, with the preview column sticky beside it.
# The mode is the body's class (rp-scroll-c).  To switch to "a", set this
# to "a": .scroll_c_css then matches nothing and the page scrolls.  Narrow
# windows, and the panes one above the other, scroll the page in both.
.rp_scroll_mode <- "c"

# Mode "c" (.rp_scroll_mode): the box #rp_make takes the window's height
# below what is above it (--rp-make-h, .scroll_c_js); in it the cards
# scroll under the box's head (the steps' row, the fold bar), the room
# under the last card only what a jump needs (--rp-cards-room), and the
# preview column fills it.  No scroll bar inside a tab: code
# and tables grow to their height.  The panes of a code report's own steps
# in the left box (SPEC | Code | Result) stick to its top, not the page's.
.scroll_c_css <- "
@media (min-width: 992px) {
  body.rp-scroll-c .rp-make { height: var(--rp-make-h, calc(100vh - 14rem)); align-items: stretch; }
  body.rp-scroll-c .rp-make-left { height: 100%; overflow-y: auto; overflow-x: hidden;
    overscroll-behavior: contain; scroll-padding-top: var(--rp-left-head, 4.5rem); }
  /* the box's head -- the steps' row, then the step's Collapse all /
     Expand all -- stays at its top as the cards scroll (--rp-step-h: the
     row's height, .scroll_c_js) */
  body.rp-scroll-c .rp-make-left #step { position: sticky; top: 0; z-index: 6;
    background: var(--bs-body-bg, #fff); }
  body.rp-scroll-c .rp-make-left .rp-fold-bar { position: sticky; top: var(--rp-step-h, 2.6rem); z-index: 5;
    background: var(--bs-body-bg, #fff); padding: .3rem 0; margin-bottom: .1rem; }
  /* the room under the last card: just enough for a jump to bring it to
     the top, none when the step fits the box (--rp-cards-room, .scroll_c_js) */
  body.rp-scroll-c .rp-make-left .rp-builder-cards { padding-bottom: var(--rp-cards-room, 0px); }
  body.rp-scroll-c .bslib-sidebar-layout:has(#rp_make) > .sidebar > .sidebar-content {
    max-height: var(--rp-side-h, none); overflow-y: auto; }
  body.rp-scroll-c .bslib-sidebar-layout:has(#rp_make) .rp-picker { display: flex; flex-direction: column;
    flex: 1 1 auto; min-height: 12rem; }
  body.rp-scroll-c .bslib-sidebar-layout:has(#rp_make) .rp-picker > .shiny-html-output {
    display: flex; flex-direction: column; flex: 1 1 auto; min-height: 0; }
  body.rp-scroll-c .bslib-sidebar-layout:has(#rp_make) .rp-picker .rp-list { flex: 1 1 auto; min-height: 0;
    max-height: none; }
  body.rp-scroll-c .rp-preview-col { position: relative; top: auto; height: 100%; }
  body.rp-scroll-c .rp-preview-col :is(.rp-b-right, .rp-tpl-right, .rp-page-right) {
    height: calc(var(--rp-make-h, calc(100vh - 14rem)) - var(--rp-bar-h, 1.75rem)); }
  body.rp-scroll-c .rp-preview-col .tab-pane pre { max-height: none; resize: none; }
  body.rp-scroll-c .rp-preview-col .tab-pane .dataTables_scrollBody { max-height: none !important; }
  body.rp-scroll-c .rp-make-left :is(.rp-tabs, .rp-b-right) { top: .5rem;
    max-height: calc(var(--rp-make-h, 100vh) - 1rem); }
  body.rp-scroll-c .rp-make-left .rp-b-right,
  body.rp-scroll-c .rp-make-left .rp-split:not(.rp-lay-stack):not(.rp-lay-one) > .rp-tabs {
    height: calc(var(--rp-make-h, 100vh) - 1rem); }
}
"

# Mode "c": --rp-make-h, the height #rp_make has so that the page fits the
# window (again as the window or what is above it changes), and
# --rp-bar-h, the preview column's bar.  rpScrollY(), rpScrollTo(),
# rpScrollBy(), rpScrollToEl(): the scroll of the cards, whichever box
# scrolls them (the left box in mode \"c\", else the page -- an element
# brought up under the page's sticky bar, --rp-top).  A menu in the left
# box opens over it, not cut at its edge (Popper's fixed strategy).
.scroll_c_js <- "
(function() {
  function wide() { return window.matchMedia('(min-width: 992px)').matches; }
  function on() { return document.body.classList.contains('rp-scroll-c') && wide(); }
  var last = null;
  function size() {
    var m = document.getElementById('rp_make');
    if (!m || !m.offsetParent || !on()) return;
    var root = document.documentElement;
    var top = m.getBoundingClientRect().top + window.scrollY;
    var h = Math.max(320, Math.floor(window.innerHeight - top - 12));
    root.style.setProperty('--rp-make-h', h + 'px');
    side(m, h);
    // (what is below it: the page would scroll by as much)
    var extra = root.scrollHeight - window.innerHeight;
    if (extra > 0 && h - extra >= 320) {
      h -= extra;
      root.style.setProperty('--rp-make-h', h + 'px');
      side(m, h);
    }
    var bar = m.querySelector('.rp-preview-bar');
    if (bar) root.style.setProperty('--rp-bar-h', bar.offsetHeight + 'px');
    var st = document.getElementById('step');
    if (st) root.style.setProperty('--rp-step-h', st.offsetHeight + 'px');
    last = h;
    rooms();
  }
  // the report list beside the box ends where the box does: its own list
  // scrolls in it, so a long one never makes the page scroll (which would
  // then be taken off the box's height)
  function side(m, h) {
    var l = m.closest('.bslib-sidebar-layout');
    var s = l && l.querySelector(':scope > .sidebar > .sidebar-content');
    if (!s) return;
    var sh = m.getBoundingClientRect().top + h - s.getBoundingClientRect().top;
    document.documentElement.style.setProperty('--rp-side-h', Math.floor(sh) + 'px');
  }
  // the left box's head as the cards scroll under it: the steps' row and
  // the shown step's fold bar
  function head() {
    var st = document.getElementById('step'), h = st ? st.offsetHeight : 0;
    var fb = [].filter.call(document.querySelectorAll('.rp-make-left .rp-fold-bar'), function(e) { return e.offsetParent; })[0];
    return h + (fb ? fb.offsetHeight : 0);
  }
  window.rpLeftHead = head;
  // the room under each shown list of cards: what a jump needs to bring
  // its last card under the head; none when the step fits the box
  function rooms() {
    var l = rpLeftScroller();
    if (!l) return;
    var hd = head();
    document.documentElement.style.setProperty('--rp-left-head', (hd + 8) + 'px');
    l.querySelectorAll('.rp-builder-cards').forEach(function(c) {
      if (!c.offsetParent) return;
      var cards = [].filter.call(c.querySelectorAll('.rp-card'), function(e) { return !e.parentElement.closest('.rp-card'); });
      var pad = parseFloat(getComputedStyle(c).paddingBottom) || 0, room = 0;
      if (cards.length && l.scrollHeight - pad > l.clientHeight) {
        var lastTop = cards[cards.length - 1].getBoundingClientRect().top;
        var end = c.getBoundingClientRect().bottom - pad;
        room = Math.max(0, Math.floor(l.clientHeight - hd - (end - lastTop) - 12));
      }
      if (Math.abs(room - pad) > 2) c.style.setProperty('--rp-cards-room', room + 'px');
    });
  }
  // (a card folded or opened: the room again)
  if (window.ResizeObserver) $(function() {
    var ro = new ResizeObserver(function() { clearTimeout(ro.t); ro.t = setTimeout(rooms, 60); });
    var seen = new WeakSet();
    $(document).on('shiny:value shown.bs.tab', function() {
      setTimeout(function() {
        document.querySelectorAll('.rp-make-left .rp-builder-cards').forEach(function(c) {
          if (!seen.has(c)) { seen.add(c); ro.observe(c); }
        });
      }, 0);
    });
  });
  var t = null;
  function later() { clearTimeout(t); t = setTimeout(size, 50); }
  $(window).on('resize', later);
  $(document).on('shown.bs.tab shiny:value', later);
  if (window.ResizeObserver) $(function() {
    new ResizeObserver(later).observe(document.body);
  });
  window.rpLeftScroller = function() {
    var l = document.querySelector('.rp-make-left');
    return l && on() && l.offsetParent && getComputedStyle(l).overflowY === 'auto' ? l : null;
  };
  window.rpScrollY = function() { var s = rpLeftScroller(); return s ? s.scrollTop : window.scrollY; };
  window.rpScrollTo = function(y) { var s = rpLeftScroller(); if (s) s.scrollTop = y; else window.scrollTo(0, y); };
  window.rpScrollBy = function(dy) {
    var s = rpLeftScroller();
    if (s) s.scrollTop += dy; else window.scrollBy({top: dy, behavior: 'instant'});
  };
  window.rpScrollToEl = function(el, pad) {
    var s = rpLeftScroller();
    pad = pad || 12;
    if (s) { s.scrollTop += el.getBoundingClientRect().top - s.getBoundingClientRect().top - head() - pad; return; }
    var bar = parseFloat(getComputedStyle(document.documentElement).getPropertyValue('--rp-top')) || 0;
    window.scrollTo({top: Math.max(0, window.scrollY + el.getBoundingClientRect().top - bar - pad), behavior: 'instant'});
  };
  $(document).on('mousedown keydown', '.rp-make-left [data-bs-toggle=dropdown]', function() {
    if (on() && !this.hasAttribute('data-bs-popper-config')) {
      this.setAttribute('data-bs-popper-config', '{\"strategy\":\"fixed\"}');
    }
  });
  // the menu stays inside the window and scrolls in itself: opened over the
  // button when there is more room there (Popper turns it over once it does
  // not fit below)
  $(document).on('show.bs.dropdown', '.rp-make-left', function(e) {
    var tg = e.target, menu = $(tg).siblings('.dropdown-menu')[0];
    if (!menu || !on()) return;
    var r = tg.getBoundingClientRect();
    var bar = parseFloat(getComputedStyle(document.documentElement).getPropertyValue('--rp-top')) || 0;
    var below = window.innerHeight - r.bottom, above = r.top - bar;
    var room = below >= 320 ? below : Math.max(below, above);
    menu.style.maxHeight = Math.min(Math.round(window.innerHeight * .6), Math.max(120, Math.floor(room) - 12)) + 'px';
    menu.style.overflowY = 'auto';
  });
})();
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
  // a step opened: its result in front (a template report's: each step's
  // SPEC | R code | Result, #1290); its parts shown now are drawn (shown:
  // shiny draws no hidden output)
  function view() {
    var m = make();
    if (!m || !document.body.classList.contains('rp-tpl')) return;
    var ids = m.getAttribute('data-step') === 'page' ? ['page_right'] : ['table_right', 'lf_right', 'fig_right'];
    ids.forEach(function(id) { $('#' + id + ' a[data-value=result]').tab('show'); });
    $(m).trigger('shown');
  }
  // another step opened: its cards from their top (the box that scrolls
  // them; where the page does, up to the steps' row if it is above the
  // window).  The same step drawn again keeps its place
  function top() {
    if (window.rpLeftScroller && rpLeftScroller()) { rpScrollTo(0); return; }
    var m = make();
    if (m && window.rpScrollToEl && m.getBoundingClientRect().top < 0) rpScrollToEl(m);
  }
  $(document).on('shown.bs.tab', '#step', function() { step(); view(); top(); });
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
