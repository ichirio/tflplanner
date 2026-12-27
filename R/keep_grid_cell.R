# A grid drawn again while a cell of it is typed in.  An edit of one cell is
# written and the grid comes back with it, seconds later on a large study --
# often while the next cell is open.  The text typed there is not said yet
# (a grid says a cell when it is left), and went with the old drawing.  So the
# drawing waits: the grid, or the card around it, is drawn when the cell is
# left, and a second after the last key in the grid (from one cell to the next).
#   - of several drawings the last one counts, and none when an error came
#   - it does not wait once another report is open
#   - a grid taken off the page with its card lived on with its cell open, and
#     said the old text at the next click: it goes for good
.keep_grid_cell_js <- "
(function() {
  var waiting = {}, all = [], timer = null, key = 0, at = null;
  function report() { return document.body.getAttribute('data-rp-id'); }
  function hot(el) {
    var w = el && window.HTMLWidgets && el.id ? HTMLWidgets.find('#' + el.id) : null;
    return w && w.hot ? w.hot : null;
  }
  // (the drawings no longer on the page)
  function gone() {
    all = all.filter(function(h) {
      if (h.isDestroyed || h.rootElement.isConnected) return !h.isDestroyed;
      h.destroy();
      return false;
    });
  }
  // Is a cell typed in, in this output?
  function busy(out) {
    if (at !== report()) return false;
    if (Date.now() - key < 1000 && $(document.activeElement).closest('.rhandsontable').closest(out).length) return true;
    return ($(out).is('.rhandsontable') ? [out] : $(out).find('.rhandsontable').toArray()).some(function(el) {
      var h = hot(el), ed = h && !h.isDestroyed && h.getActiveEditor();
      if (h && all.indexOf(h) < 0) all.push(h);
      return !!(ed && ed.isOpened && ed.isOpened());
    });
  }
  // The drawings that need wait no more: a card before the grids in it (they
  // are new ones then, drawn with their last value)
  function draw() {
    var app = Shiny.shinyapp;
    Object.keys(waiting).map(function(n) { return waiting[n]; }).sort(function(a, b) {
      return a.el.contains(b.el) ? -1 : b.el.contains(a.el) ? 1 : 0;
    }).reduce(function(before, x) {
      return before.then(function() {
        if (waiting[x.name] !== x) return;
        if (app.$bindings[x.name] !== x.binding || app.$values[x.name] !== x.value) { delete waiting[x.name]; return; }
        if (busy(x.el)) return;
        delete waiting[x.name];
        return x.binding.onValueChange(x.value);
      });
    }, Promise.resolve()).catch(function(err) { console.error(err); }).then(function() {
      gone();
      timer = Object.keys(waiting).length ? setTimeout(draw, 100) : null;
    });
  }
  $(document).on('shiny:value', function(e) {
    if (!e.binding || !busy(e.target)) { delete waiting[e.name]; return; }
    e.preventDefault();
    waiting[e.name] = {name: e.name, el: e.target, binding: e.binding, value: e.value};
    if (!timer) timer = setTimeout(draw, 100);
  });
  // (the report the cell was opened in)
  function seen(e) {
    gone();
    if (!$(e.target).closest('.rhandsontable').length) return;
    at = report();
    if (e.type === 'keydown') key = Date.now();
  }
  document.addEventListener('mousedown', seen, true);
  document.addEventListener('keydown', seen, true);
})();
"
