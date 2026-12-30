# The combine dialog's two lists (spec 5-7-2, 5-7-3; #1205): left, the
# run's reports not chosen -- with a filter (number, title, section), a
# report set and a section, and those the run did not make well, shown and
# not choosable; right, the chosen ones in their combining order.  At first
# every report the run made well is on the right, in tflspec's order (by
# the report number).  Choosing (a click; Ctrl/Shift for several), moving
# and filtering are the page's own (.combine_js): no round trip to R, so a
# study of 200 reports moves at once.  "Combine" sends the right list's ids
# (input `batch_combine_ids`).

# rows: combine_batch_reports()'s; sets: batch_sets()
.combine_panes <- function(rows, sets = list(), t = identity) {
  item <- function(i) {
    r <- rows[i, ]
    off <- r$state != "ok"
    sec <- if (is.na(r$section)) "" else r$section
    in_sets <- names(sets)[vapply(sets, function(s) r$output_id %in% s, NA)]
    label <- paste(c(r$number, r$title), collapse = "  ")
    shiny::tags$div(
      class = paste("rp-cmb-item", if (off) "disabled"),
      `data-id` = r$output_id, `data-rank` = i, `data-section` = sec,
      `data-sets` = as.character(jsonlite::toJSON(in_sets)),
      `data-text` = tolower(paste(r$output_id, r$number, r$title, sec)),
      title = label,
      shiny::tags$b(r$number), " ", r$title,
      if (off) shiny::tags$span(class = "ms-1",
        sprintf("(%s)", if (r$state == "failed") t("failed in the run") else t("not made in the run"))))
  }
  ok <- which(rows$state == "ok")
  secs <- sort(unique(rows$section[!is.na(rows$section) & nzchar(rows$section)]))
  pick <- function(id, all, choices) {
    shiny::tags$select(id = id, class = "form-select form-select-sm", onchange = "rpCmb.filter()",
                       shiny::tags$option(value = "", all),
                       lapply(choices, function(x) shiny::tags$option(value = x, x)))
  }
  btn <- function(label, js, tip = NULL) {
    shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", title = tip,
                       onclick = sprintf("rpCmb.%s()", js), label)
  }
  shiny::tagList(
    shiny::tags$script(shiny::HTML(.combine_js)),
    shiny::div(
      class = "rp-cmb",
      shiny::div(
        class = "rp-cmb-pane",
        shiny::div(class = "fw-semibold small mb-1", t("Not combined")),
        shiny::div(
          class = "d-flex gap-1 mb-1",
          shiny::tags$input(id = "cmb_q", type = "search", class = "form-control form-control-sm",
                            placeholder = t("Filter: number, title, section"), oninput = "rpCmb.filter()"),
          if (length(sets)) pick("cmb_set", t("Report set: all"), names(sets)),
          if (length(secs)) pick("cmb_sec", t("Section: all"), secs)),
        shiny::div(id = "cmb_left", class = "rp-cmb-list", onclick = "rpCmb.click(event)",
                   lapply(setdiff(seq_len(nrow(rows)), ok), item)),
        shiny::div(class = "d-flex gap-1 mt-1 justify-content-end",
                   btn(t("Add all shown \u2192"), "addShown"), btn(t("Add \u2192"), "add"))),
      shiny::div(
        class = "rp-cmb-pane",
        shiny::div(class = "fw-semibold small mb-1",
                   t("Combined, in this order"), " ",
                   shiny::tags$span(id = "cmb_count", class = "badge text-bg-secondary",
                                    `data-fmt` = t("%d reports"), sprintf(t("%d reports"), length(ok)))),
        shiny::div(
          class = "d-flex gap-1 mb-1",
          shiny::tags$input(id = "cmb_rq", type = "search", class = "form-control form-control-sm",
                            placeholder = t("Filter: number, title, section"), oninput = "rpCmb.filter()")),
        shiny::div(id = "cmb_right", class = "rp-cmb-list", onclick = "rpCmb.click(event)",
                   title = t("Click to choose; Ctrl or Shift for several."),
                   lapply(ok, item)),
        shiny::div(class = "d-flex gap-1 mt-1",
                   btn(t("\u2190 Remove"), "remove"), btn(t("\u2190 Remove all shown"), "removeAll"),
                   shiny::div(class = "ms-auto d-flex gap-1",
                              btn("\u2912", "top", t("To the top")), btn("\u2191", "up", t("Up")),
                              btn("\u2193", "down", t("Down")), btn("\u2913", "bottom", t("To the bottom")))))))
}

# A text field with its label on its left, in one line (the combine
# dialog's options)
.combine_field <- function(id, label, value, width) {
  shiny::div(
    class = "d-flex align-items-center gap-1",
    shiny::tags$label(`for` = id, class = "small text-nowrap mb-0", label),
    shiny::textInput(id, NULL, value, width = width))
}

.combine_css <- "
/* the lists' room: as high while they are waited for, so nothing under it moves */
.rp-cmb-room { height: calc(27vh + 6rem); min-height: 15rem; display: flex; flex-direction: column; }
.rp-cmb { display: flex; gap: .75rem; flex: 1 1 0; min-height: 0; }
.rp-cmb-pane { flex: 1 1 0; min-width: 0; display: flex; flex-direction: column; }
.rp-cmb-list { flex: 1 1 0; min-height: 0; overflow-y: auto; border: 1px solid var(--bs-border-color);
  border-radius: .25rem; }
.rp-cmb-item { padding: .15rem .4rem; cursor: pointer; white-space: nowrap; overflow: hidden;
  text-overflow: ellipsis; user-select: none; font-size: .875rem; }
.rp-cmb-item:hover { background: var(--bs-tertiary-bg); }
.rp-cmb-item.active { background: var(--bs-primary-bg-subtle); }
.rp-cmb-item.disabled { cursor: default; color: var(--bs-secondary-color); }
.rp-cmb-opts .form-group { margin-bottom: 0; }
.rp-cmb-opts .shiny-input-container:not([style*=width]) { width: auto; }
/* the cover's fields: two rows of two (title and subtitle, date and
   version); the lists shorter while they are shown, the footer in sight
   at 800 px */
.rp-cmb-cover { display: grid; grid-template-columns: 3fr 2fr; gap: .25rem 1rem; }
.rp-cmb-cover > div { min-width: 0; }
.rp-cmb-cover .shiny-input-container { flex: 1 1 auto; }
.modal-body:has(#batch_combine_cover:checked) .rp-cmb-room { height: calc(18vh + 6rem); min-height: 13rem; }
/* the options' fields a small control's height (the dialog's rows at 800 px) */
.rp-cmb-opts input.form-control { padding: .15rem .5rem; font-size: .875rem; min-height: 0; }
.rp-cmb-opts .checkbox { margin: 0; }
"

.combine_js <- "
window.rpCmb = (function () {
  var last = {};
  function items(p) { return Array.from(document.querySelectorAll('#cmb_' + p + ' > .rp-cmb-item')); }
  function shown(p) { return items(p).filter(function (e) { return !e.hidden; }); }
  function chosen(p) { return items(p).filter(function (e) { return e.classList.contains('active'); }); }
  function count() {
    var c = document.getElementById('cmb_count');
    if (c) c.textContent = c.dataset.fmt.replace('%d', items('right').length);
  }
  function into(p, e) {
    var l = document.getElementById('cmb_' + p), k = +e.dataset.rank;
    var at = items(p).find(function (x) { return +x.dataset.rank > k; });
    e.classList.remove('active');
    l.insertBefore(e, at || null);
  }
  function seen() {
    var s = chosen('right')[0];
    if (s) s.scrollIntoView({block: 'nearest'});
    count();
  }
  return {
    click: function (ev) {
      var e = ev.target.closest('.rp-cmb-item');
      if (!e || e.classList.contains('disabled')) return;
      var p = e.parentElement.id.replace('cmb_', ''), o = p === 'left' ? 'right' : 'left';
      chosen(o).forEach(function (x) { x.classList.remove('active'); });
      var vis = shown(p), many = ev.ctrlKey || ev.metaKey;
      if (ev.shiftKey && last[p] && vis.indexOf(last[p]) >= 0) {
        var a = vis.indexOf(last[p]), b = vis.indexOf(e);
        if (!many) chosen(p).forEach(function (x) { x.classList.remove('active'); });
        vis.slice(Math.min(a, b), Math.max(a, b) + 1).forEach(function (x) {
          if (!x.classList.contains('disabled')) x.classList.add('active');
        });
        return;
      }
      if (many) e.classList.toggle('active');
      else { chosen(p).forEach(function (x) { x.classList.remove('active'); }); e.classList.add('active'); }
      last[p] = e;
    },
    filter: function () {
      var q = (document.getElementById('cmb_q') || {}).value || '';
      var s = (document.getElementById('cmb_set') || {}).value || '';
      var c = (document.getElementById('cmb_sec') || {}).value || '';
      var r = ((document.getElementById('cmb_rq') || {}).value || '').toLowerCase();
      q = q.toLowerCase();
      items('left').forEach(function (e) {
        var ok = (!q || e.dataset.text.indexOf(q) >= 0) && (!c || e.dataset.section === c) &&
          (!s || JSON.parse(e.dataset.sets).indexOf(s) >= 0);
        e.hidden = !ok;
        if (!ok) e.classList.remove('active');
      });
      // (the right list: its own filter, which hides and never reorders)
      items('right').forEach(function (e) {
        var ok = !r || e.dataset.text.indexOf(r) >= 0;
        e.hidden = !ok;
        if (!ok) e.classList.remove('active');
      });
    },
    add: function () { chosen('left').forEach(function (e) { into('right', e); }); this.filter(); count(); },
    addShown: function () {
      shown('left').filter(function (e) { return !e.classList.contains('disabled'); })
        .forEach(function (e) { into('right', e); });
      this.filter();
      count();
    },
    remove: function () { chosen('right').forEach(function (e) { into('left', e); }); this.filter(); count(); },
    removeAll: function () { shown('right').forEach(function (e) { into('left', e); }); this.filter(); count(); },
    top: function () {
      var l = document.getElementById('cmb_right');
      chosen('right').reverse().forEach(function (e) { l.insertBefore(e, l.firstChild); });
      seen();
    },
    bottom: function () {
      var l = document.getElementById('cmb_right');
      chosen('right').forEach(function (e) { l.appendChild(e); });
      seen();
    },
    // (one place up or down among the reports shown: past a report the
    // filter hides)
    up: function () {
      chosen('right').forEach(function (e) {
        var p = e.previousElementSibling;
        while (p && p.hidden) p = p.previousElementSibling;
        if (p && !p.classList.contains('active')) e.parentNode.insertBefore(e, p);
      });
      seen();
    },
    down: function () {
      chosen('right').reverse().forEach(function (e) {
        var n = e.nextElementSibling;
        while (n && n.hidden) n = n.nextElementSibling;
        if (n && !n.classList.contains('active')) e.parentNode.insertBefore(e, n.nextSibling);
      });
      seen();
    },
    ids: function () { return items('right').map(function (e) { return e.dataset.id; }); },
    ok: function () { Shiny.setInputValue('batch_combine_ids', {ids: this.ids()}, {priority: 'event'}); }
  };
})();
"
