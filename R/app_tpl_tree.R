# The add-report dialog's template field: the list of one kind (.tpl_tree(),
# spec 2-4-7-1) in a searchable select -- a group a heading (the kind,
# "Page and look", "Other"), each line indented by its depth under its
# parent, a mark on a line spec 2-4-7-1-2 marks, its path in its text
# (search, and what a screen reader reads).  While a search is typed the
# lines are flat, each with its path: a hit's parent may be no hit.  The
# styles are shown but not chosen yet (spec 2-4-7).  `desc(name)`: a
# template's one line.
.tpl_tree_input <- function(input_id, label, tree, kind, t, desc, selected = NULL) {
  heads <- c(stats::setNames(t(.type_labels[[kind]]), kind), page_look = t("Page and look"),
             other = t("Other"))
  style_tip <- t("A style is chosen with a template once a report takes several templates.")
  warn_of <- function(r) {
    switch(r$warn,
           parents = t("It extends several templates with processing (shown under the first)."),
           missing = sprintf(t("The template it extends (%s) is not found."), r$parent),
           cycle = t("What it extends goes round."))
  }
  ok <- tree$name[tree$selectable]
  if (is.null(selected) || !selected %in% ok) selected <- if (length(ok)) ok[[1L]] else ""
  one <- function(i) {
    r <- tree[i, , drop = FALSE]
    d <- desc(r$name)
    w <- if (is.na(r$warn)) "" else warn_of(r)
    # (the text, searched and read: the full name, its path, its line, its mark)
    full <- if (grepl("/", r$name, fixed = TRUE)) paste0(sub("/.*$", "", r$name), "/", r$path) else r$path
    txt <- paste(c(full, if (nzchar(d)) d, if (nzchar(w)) w), collapse = " \u2014 ")
    shiny::tags$option(
      value = r$name, txt, selected = if (identical(r$name, selected)) NA,
      disabled = if (!r$selectable) NA,
      `data-data` = jsonlite::toJSON(list(
        value = r$name, text = txt, path = full,
        name = if (r$depth) sub("^[^/]*/", "", r$name) else r$name, desc = d,
        depth = r$depth, warn = w, tip = if (r$selectable) w else style_tip,
        disabled = !r$selectable), auto_unbox = TRUE))
  }
  groups <- lapply(names(heads), function(g) {
    at <- which(tree$group == g)
    if (!length(at)) return(NULL)
    shiny::tags$optgroup(label = heads[[g]], lapply(at, one))
  })
  w <- shiny::selectizeInput(
    input_id, label, choices = NULL, width = "100%",
    options = list(
      searchField = list("text", "value"),
      dropdownClass = "selectize-dropdown rp-tpl-tree-dd",
      onInitialize = I(.tpl_tree_init_js),
      render = I(.tpl_tree_render_js)))
  shiny::tagList(
    htmltools::tagQuery(w)$find("select")$empty()$append(groups)$allTags(),
    # (a taller list: the tree in one view; a style's line readable)
    shiny::tags$style(shiny::HTML(
      ".selectize-dropdown.rp-tpl-tree-dd .selectize-dropdown-content { max-height: 26rem; }
       .selectize-dropdown.rp-tpl-tree-dd .option.disabled { opacity: 1; }")))
}

# (a line drawn again while a search is typed: selectize keeps a drawn line)
.tpl_tree_init_js <- "function() {
  var s = this, draw = s.render;
  s.render = function(name, d) {
    if (name === 'option') s.clearCache('option');
    return draw.call(s, name, d);
  };
}"

# a line: the name indented by its depth (a top line's full name, its
# series; a child's its own), its one line muted, a mark when marked; while
# a search is typed, flat with its path.  The field's value: the full name,
# its line, its mark, on one line.
.tpl_tree_render_js <- "{
  option: function(d, esc) {
    var q = this.lastQuery || '';
    var pad = q ? 0.5 : 0.5 + 1.25 * (d.depth || 0);
    var nm = q ? d.path : ((d.depth ? '\\u2514 ' : '') + d.name);
    var mark = d.warn ? ' <span class=\"text-warning\" aria-hidden=\"true\">\\u26a0</span>' : '';
    return '<div class=\"option' + (d.disabled ? ' text-muted' : '') + '\" style=\"padding-left:' + pad +
      'em\" title=\"' + esc(d.tip || '') + '\" aria-label=\"' + esc(d.text) + '\">' + esc(nm) +
      (d.desc ? ' <span class=\"small text-muted\">\\u2014 ' + esc(d.desc) + '</span>' : '') + mark + '</div>';
  },
  item: function(d, esc) {
    return '<div class=\"item\" title=\"' + esc(d.text) + '\" style=\"max-width: 100%; white-space: nowrap; ' +
      'overflow: hidden; text-overflow: ellipsis\">' + esc(d.value) +
      (d.desc ? ' <span class=\"small text-muted\">\\u2014 ' + esc(d.desc) + '</span>' : '') +
      (d.warn ? ' <span class=\"text-warning\">\\u26a0 ' + esc(d.warn) + '</span>' : '') + '</div>';
  }
}"
