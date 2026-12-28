# The add-report dialog's template field: the list of one kind (.tpl_tree(),
# spec 2-4-7-1) in a searchable select -- a group a heading (the kind,
# "Page and look", "Other"), each line indented by its depth under its
# parent, a mark on a line spec 2-4-7-1-2 marks, its path in its text
# (search, and what a screen reader reads).  While a search is typed the
# lines are flat, each with its path: a hit's parent may be no hit.  The
# styles are shown but not chosen yet (spec 2-4-7).  `desc(name)`: a
# template's one line; `firsts`: of several series, the template each one's
# list is opened with (.tpl_series_input()).
.tpl_tree_input <- function(input_id, label, tree, kind, t, desc, selected = NULL, firsts = character()) {
  # (the templates with processing above, the styles at the bottom, 2-4-7-1)
  heads <- c(stats::setNames(t(.type_labels[[kind]]), kind), other = t("Other"),
             page_look = t("Page and look"))
  warn_of <- function(r) {
    switch(r$warn,
           parents = t("It extends several templates with processing (shown under the first)."),
           missing = sprintf(t("The template it extends (%s) is not found."), r$parent),
           cycle = t("What it extends goes round."))
  }
  ok <- tree$name[tree$selectable]
  if (is.null(selected) || !selected %in% ok) selected <- .tpl_tree_first(ok, kind)
  one <- function(i) {
    r <- tree[i, , drop = FALSE]
    d <- desc(r$name)
    w <- if (is.na(r$warn)) "" else warn_of(r)
    # (the text, searched and read: its path, its line, its mark -- the
    # names without their series, 2-4-7-1-4: the value, "<series>/<name>",
    # is what the SPEC writes)
    short <- sub("^[^/]*/", "", r$name)
    txt <- paste(c(r$path, if (nzchar(d)) d, if (nzchar(w)) w), collapse = " \u2014 ")
    shiny::tags$option(
      value = r$name, txt, selected = if (identical(r$name, selected)) NA,
      `data-data` = jsonlite::toJSON(list(
        value = r$name, text = txt, path = r$path, name = short, desc = d,
        depth = r$depth, warn = w, tip = w, bn = r$by_name, first = r$name %in% firsts,
        style = identical(r$group, "page_look")), auto_unbox = TRUE))
  }
  groups <- lapply(names(heads), function(g) {
    at <- which(tree$group == g)
    if (!length(at)) return(NULL)
    shiny::tags$optgroup(label = heads[[g]], lapply(at, one))
  })
  w <- shiny::selectizeInput(
    input_id, label, choices = NULL, width = "100%", multiple = TRUE,
    options = list(
      # (one or more, in the order picked: a template, or a page style and
      # a look style, 2-4-7; each taken away with its x)
      plugins = list("remove_button"),
      searchField = list("text", "value"),
      # (the headings stay in their order; the lines in either order,
      # .tpl_tree_order_input())
      lockOptgroupOrder = TRUE, sortField = "$order",
      dropdownClass = "selectize-dropdown rp-tpl-tree-dd",
      onInitialize = I(.tpl_tree_init_js),
      render = I(.tpl_tree_render_js)))
  shiny::tagList(
    htmltools::tagQuery(w)$find("select")$empty()$append(groups)$allTags(),
    # (a taller list: the tree in one view; a style's line readable)
    shiny::tags$style(shiny::HTML(
      ".selectize-dropdown.rp-tpl-tree-dd .selectize-dropdown-content { max-height: 26rem; }
       .selectize-dropdown.rp-tpl-tree-dd .option.disabled { opacity: 1; }
       select[id^='modal_tpl_'] + .shiny-input-select .selectize-input > .item > a.remove:not(:first-child) {
         display: inline-block; margin-left: .35em; padding: 0 .3em; color: inherit;
         text-decoration: none; border-left: 1px solid rgba(0, 0, 0, .2); }")))
}

# The series whose templates the lists hold (spec 2-4-7-1-5): a field above
# them when the study has several (`series`), NULL for one.  The lists hold
# every series' lines, and show the chosen one's (.tpl_tree_init_js): the
# page needs nothing of the server.  Another series: what was picked is
# taken away, and its usual template is the pick.
.tpl_series_input <- function(series, selected, t) {
  if (length(series) < 2L) return(NULL)
  shiny::tagList(
    shiny::selectInput("modal_tpl_series", t("Series"), series, selected = selected,
                       selectize = FALSE, width = "100%"),
    shiny::tags$script(shiny::HTML(.tpl_series_js)))
}

.tpl_series_js <- "
$(document).off('change.rptplseries').on('change.rptplseries', '#modal_tpl_series', function() {
  $('select').each(function() { if (this.selectize && this.selectize.rpTplTree) this.selectize.rpSeries(); });
});
"

# The order of the template lists (spec 2-4-7-1-3): the tree of what each
# extends, or the names' order -- one switch for the lists of every kind,
# the lists put in order in the page (the browser keeps the choice)
.tpl_tree_order_input <- function(t) {
  # (a small switch under the list's heading, no field of its own: how the
  # list is shown, not a setting of the report -- its name read aloud only)
  sw <- shiny::radioButtons("modal_tpl_order", NULL,
                            stats::setNames(c("tree", "name"),
                                            c(t("Hierarchy view"), t("A-Z"))),
                            selected = "tree", inline = TRUE)
  sw <- htmltools::tagAppendAttributes(sw, class = "rp-tpl-order small mb-1",
                                       `aria-label` = t("Order of the templates"))
  shiny::tagList(
    sw,
    shiny::tags$style(shiny::HTML(
      ".rp-tpl-order { margin-top: -.25rem; } .rp-tpl-order .form-check-inline { margin-right: .75rem; }")),
    shiny::tags$script(shiny::HTML(.tpl_tree_order_js)))
}

.tpl_tree_order_js <- "
(function() {
  var KEY = 'tflplanner.tplOrder';
  function put(v) { try { window.localStorage.setItem(KEY, v); } catch (e) {} }
  $(document).off('change.rptplorder').on('change.rptplorder', 'input[name=modal_tpl_order]', function() {
    put(this.value);
    $('select').each(function() { if (this.selectize && this.selectize.rpTplTree) this.selectize.rpOrder(this.selectize); });
  });
  setTimeout(function() {
    var v = null; try { v = window.localStorage.getItem(KEY); } catch (e) {}
    if (v === 'name') $('input[name=modal_tpl_order][value=name]').prop('checked', true).trigger('change');
  }, 0);
})();
"

# (a line drawn again while a search is typed or the order changes:
# selectize keeps a drawn line; the order the switch says,
# .tpl_tree_order_input())
.tpl_tree_init_js <- "function() {
  var s = this, draw = s.render;
  s.render = function(name, d) {
    if (name === 'option') s.clearCache('option');
    return draw.call(s, name, d);
  };
  s.rpTplTree = true;
  // the lines of the series chosen (.tpl_series_input()); one series: all
  var find = s.search;
  var mine = function(v) {
    var ser = $('#modal_tpl_series').val();
    return !ser || String(v).indexOf(ser + '/') === 0;
  };
  s.search = function(q) {
    var r = find.call(s, q);
    r.items = r.items.filter(function(i) { return mine(i.id); });
    return r;
  };
  s.rpSeries = function() {
    s.clear(true);
    s.lastQuery = null;
    s.clearCache('option');
    var v = Object.keys(s.options).filter(function(k) { return s.options[k].first && mine(k); });
    if (v.length) s.addItem(v[0]); else s.updateOriginalInput();
  };
  s.rpOrder = function(s) {
    s.rpByName = $('input[name=modal_tpl_order]:checked').val() === 'name';
    s.settings.sortField = s.rpByName ? [{field: 'bn', direction: 'asc'}] : '$order';
    s.clearCache('option');
    // (selectize keeps the last search's result: sorted again only when
    // it is forgotten)
    s.lastQuery = null;
    if (s.isOpen) s.refreshOptions(false);
  };
  s.rpOrder(s);
  // the list stays inside the window and scrolls in itself (26rem where
  // there is room; a field near the bottom is brought up first)
  s.on('dropdown_open', function() {
    var c = s.$control[0], below = function() { return window.innerHeight - c.getBoundingClientRect().bottom - 16; };
    if (below() < 200) c.scrollIntoView({block: 'center'});
    s.$dropdown_content.css('max-height', 'min(26rem, ' + Math.max(120, Math.floor(below())) + 'px)');
  });
}"

# a line: the name (without its series) indented by its depth, its one line
# muted, a mark when marked; while a search is typed, flat with its path.
# The field's value: the name, its line, its mark, on one line.
.tpl_tree_render_js <- "{
  option: function(d, esc) {
    var q = this.lastQuery || '';
    var flat = q || this.rpByName;
    var pad = flat ? 0.5 : 0.5 + 1.25 * (d.depth || 0);
    var nm = q ? d.path : this.rpByName ? d.name : ((d.depth ? '\\u2514 ' : '') + d.name);
    var mark = d.warn ? ' <span class=\"text-warning\" aria-hidden=\"true\">\\u26a0</span>' : '';
    return '<div class=\"option' + (d.disabled ? ' text-muted' : '') + '\" style=\"padding-left:' + pad +
      'em\" title=\"' + esc(d.tip || '') + '\" aria-label=\"' + esc(d.text) + '\">' + esc(nm) +
      (d.desc ? ' <span class=\"small text-muted\">\\u2014 ' + esc(d.desc) + '</span>' : '') + mark + '</div>';
  },
  item: function(d, esc) {
    return '<div class=\"item\" title=\"' + esc(d.text) + '\" style=\"max-width: 100%; white-space: nowrap; ' +
      'overflow: hidden; text-overflow: ellipsis\">' + esc(d.name || d.value) +
      (d.desc ? ' <span class=\"small text-muted\">\\u2014 ' + esc(d.desc) + '</span>' : '') +
      (d.warn ? ' <span class=\"text-warning\">\\u26a0 ' + esc(d.warn) + '</span>' : '') + '</div>';
  }
}"
