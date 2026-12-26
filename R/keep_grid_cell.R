# A grid drawn again while a cell of it is typed in.  An edit of one cell is
# written and the grid comes back with it, seconds later on a large study --
# often while the next cell is open.  The text typed there is not said yet
# (a grid says a cell when it is left), and went with the old drawing.  It is
# opened again in the new one, with the text and the caret.
#   - the cell is the one that is open when the answer comes, in the grid or in
#     the card around it
#   - the row is known by what it holds, not by its place: an edit can reorder
#     the rows (and number them anew: then by its cells that are read only).  No
#     such row, or two of them away from the old place: not opened
#   - the old drawing goes for good: taken off the page with its card, it lived
#     on with the cell open, and said the old text at the next click
#   - left alone once the user is in another field, or in another report
.keep_grid_cell_js <- "
(function() {
  var held = null, all = [];
  function report() { return document.body.getAttribute('data-rp-id'); }
  function hot(el) {
    var w = el && window.HTMLWidgets && el.id ? HTMLWidgets.find('#' + el.id) : null;
    return w && w.hot ? w.hot : null;
  }
  function row(h, r) { return JSON.stringify(h.getDataAtRow(r)); }
  function name(h, r) {
    var d = h.getDataAtRow(r).filter(function(v, c) { return h.getCellMeta(r, c).readOnly && v; });
    return d.length ? JSON.stringify(d) : '';
  }
  function find(h, x) {
    var n = h.countRows(), ways = [[row, x.is], [name, x.name]], i, j, at;
    for (j = 0; j < 2; j++) {
      if (!ways[j][1]) continue;
      if (x.row < n && ways[j][0](h, x.row) === ways[j][1]) return x.row;
      for (i = 0, at = []; i < n; i++) if (ways[j][0](h, i) === ways[j][1]) at.push(i);
      if (at.length) return at.length === 1 ? at[0] : -1;
    }
    return -1;
  }
  // (the drawings no longer on the page)
  function gone() {
    all = all.filter(function(h) {
      if (h.isDestroyed || h.rootElement.isConnected) return !h.isDestroyed;
      h.destroy();
      return false;
    });
  }
  function open(out) {
    var els = $(out).is('.rhandsontable') ? [out] : $(out).find('.rhandsontable').toArray(), x = null;
    for (var i = 0; i < els.length; i++) {
      var h = hot(els[i]), ed = h && !h.isDestroyed && h.getActiveEditor();
      if (h && all.indexOf(h) < 0) all.push(h);
      if (!ed || !ed.isOpened || !ed.isOpened() || !ed.TEXTAREA) continue;
      x = {id: els[i].id, row: ed.row, col: ed.col, is: row(h, ed.row), name: name(h, ed.row),
              text: ed.TEXTAREA.value, from: ed.TEXTAREA.selectionStart,
              to: ed.TEXTAREA.selectionEnd, report: report(), when: Date.now()};
    }
    return x;
  }
  function again() {
    gone();
    var x = held, h = x && hot(document.getElementById(x.id)), r, ed, now;
    if (!h || h.isDestroyed) return;
    // (the old drawing, still there)
    ed = h.getActiveEditor();
    if (ed && ed.isOpened && ed.isOpened()) return;
    now = document.activeElement;
    if (x.report !== report() || Date.now() - x.when > 10000 ||
        (now && now !== document.body && !$(now).closest('.rhandsontable').length &&
         /^(INPUT|TEXTAREA|SELECT)$/.test(now.tagName) &&
         !$(now).hasClass('handsontableInput'))) { held = null; return; }
    r = find(h, x);
    if (r < 0 || x.col >= h.countCols()) return;
    held = null;
    h.selectCell(r, x.col, r, x.col, false);
    ed = h.getActiveEditor();
    if (!ed || !ed.TEXTAREA) return;
    ed.beginEditing(x.text);
    ed.TEXTAREA.value = x.text;
    try { ed.TEXTAREA.setSelectionRange(x.from, x.to); } catch (err) {}
  }
  $(document).on('shiny:value', function(e) {
    var x = open(e.target);
    if (x) held = x;
    if (held) setTimeout(again, 0);
  });
  // (the user went on elsewhere, or said the cell)
  document.addEventListener('mousedown', function() { gone(); held = null; }, true);
  document.addEventListener('keydown', function(e) {
    gone();
    if (e.key === 'Enter' || e.key === 'Tab' || e.key === 'Escape') held = null;
  }, true);
})();
"
