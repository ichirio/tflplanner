# The add-report dialog's template field: the list of one kind (.tpl_tree(),
# spec 2-4-7-1) in a searchable select -- a group a heading ("Page and
# look", the kind, "Other"), each line indented by its depth under its
# parent, a mark on a line spec 2-4-7-1-2 marks, its path ("a > b") in its
# text (search, and what a screen reader reads).  The styles are shown but
# not chosen yet (spec 2-4-7).  `desc(name)`: a template's one line.
.tpl_tree_input <- function(input_id, label, tree, kind, t, desc, selected = NULL) {
  heads <- c(page_look = t("Page and look"), stats::setNames(t(.type_labels[[kind]]), kind),
             other = t("Other"))
  warn_text <- c(parents = t("It extends two templates with processing: shown under the first."),
                 missing = t("A template it extends is not found."),
                 cycle = t("The templates it extends go round."))
  ok <- tree$name[tree$selectable]
  if (is.null(selected) || !selected %in% ok) selected <- if (length(ok)) ok[[1L]] else ""
  one <- function(i) {
    r <- tree[i, , drop = FALSE]
    d <- desc(r$name)
    w <- if (is.na(r$warn)) "" else warn_text[[r$warn]]
    # (the text: the path and the line; the page draws the name indented)
    txt <- paste0(r$path, if (nzchar(d)) paste0(" \u2014 ", d), if (nzchar(w)) paste0(" (", w, ")"))
    shiny::tags$option(
      value = r$name, txt, selected = if (identical(r$name, selected)) NA,
      disabled = if (!r$selectable) NA,
      `data-data` = jsonlite::toJSON(list(
        value = r$name, text = txt, name = if (r$depth) sub("^[^/]*/", "", r$name) else r$name, desc = d,
        depth = r$depth, warn = w, disabled = !r$selectable), auto_unbox = TRUE))
  }
  groups <- lapply(names(heads), function(g) {
    at <- which(tree$group == g)
    if (!length(at)) return(NULL)
    shiny::tags$optgroup(label = heads[[g]], lapply(at, one))
  })
  w <- shiny::selectizeInput(
    input_id, label, choices = NULL, width = "100%",
    options = list(
      searchField = list("text"),
      render = I(.tpl_tree_render_js)))
  htmltools::tagQuery(w)$find("select")$empty()$append(groups)$allTags()
}

# a line: the name indented by its depth (a top line's full name, its
# series; a child's its own), its one line muted, a mark when
# marked; the field's chosen value: the name and its line
.tpl_tree_render_js <- "{
  option: function(d, esc) {
    var pad = 0.5 + 1.25 * (d.depth || 0);
    var mark = d.warn ? ' <span class=\"text-warning\" title=\"' + esc(d.warn) + '\">\u26a0</span>' : '';
    return '<div class=\"option' + (d.disabled ? ' text-muted' : '') + '\" style=\"padding-left:' + pad +
      'em\" aria-label=\"' + esc(d.text) + '\">' + (d.depth ? '\u2514 ' : '') + esc(d.name || d.text) +
      (d.desc ? ' <span class=\"small text-muted\">\u2014 ' + esc(d.desc) + '</span>' : '') + mark + '</div>';
  },
  item: function(d, esc) {
    return '<div class=\"item\">' + esc(d.name || d.text) +
      (d.desc ? ' <span class=\"small text-muted\">\u2014 ' + esc(d.desc) + '</span>' : '') + '</div>';
  }
}"
