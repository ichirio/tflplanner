# The cards a report adds to its figure (spec 3-11-6): items of its own
# `content:`, laid after the template's and before the figure is drawn.  The
# report's items by id; what a new one starts with and still needs; the menu
# that adds one.  The server's part is R/srv_fig_cards.R.
# Checked for size and speed: 2027-01-02

# the functions that can be added, by the schema's `figure:`
.fig_kinds <- c("layer", "ggsurvfit_layer", "scale", "coord", "facet", "labs", "theme")
# ... of these, those a second one of takes the place of the first
.fig_replaces <- c("scale", "coord", "facet", "labs", "theme")
# ... those of the menu before anything is searched for
.fig_usual <- c("geom_vline", "geom_hline", "annotate", "geom_point", "scale_y_continuous", "theme")
# ... and what a new card starts with
.fig_starter <- list(geom_vline = list(linetype = "dashed"), geom_hline = list(linetype = "dashed"),
                     annotate = list(geom = "text"))

.fig_kind <- function(fn) as.character(.schema_entry_of(fn)$figure %||% "")[1L]

# The functions that can be added: fn, its name in both languages, and the
# texts a search looks in, each text a line of its own: the function's name,
# its main arguments and its other ones, by name and label
.fig_fns_cache <- new.env(parent = emptyenv())
.fig_fns <- function() {
  if (is.null(.fig_fns_cache$d)) {
    sch <- Filter(function(x) isTRUE(x$figure %in% .fig_kinds), tflspec::tfl_schema())
    one <- function(x, l) as.character(x$label[[l]] %||% "")[1L]
    sch <- sch[order(vapply(sch, function(x) as.numeric(x$rank %||% Inf)[1L], 0))]
    d <- data.frame(fn = names(sch), en = vapply(sch, one, "", "en"), ja = vapply(sch, one, "", "ja"),
                    row.names = NULL, stringsAsFactors = FALSE)
    lines <- function(...) tolower(paste0("\n", paste(c(...), collapse = "\n")))
    args <- function(x, main) {
      a <- x$args[names(x$args) %in% x$visible == main]
      lines(names(a), if (main) names(x$aes), unlist(lapply(a, function(d) d$label), use.names = FALSE))
    }
    d$name <- mapply(lines, d$fn, sub("^(geom|scale|add|facet|coord)_", "", d$fn), d$en, d$ja, USE.NAMES = FALSE)
    d$main <- vapply(sch, args, "", main = TRUE, USE.NAMES = FALSE)
    d$other <- vapply(sch, args, "", main = FALSE, USE.NAMES = FALSE)
    .fig_fns_cache$d <- d
  }
  .fig_fns_cache$d
}

# The functions that have every word of `text`, the nearest first: a name that
# starts with it, a main argument that does, a name with it inside, another
# argument; of the same nearness, in the schema's order
.fig_find <- function(text, fns = .fig_fns()) {
  w <- strsplit(tolower(trimws(text %||% "")), "[[:space:]\u3000]+")[[1L]]
  w <- w[nzchar(w)]
  if (!length(w)) return(character())
  far <- function(x) {
    has <- function(col, x) grepl(x, fns[[col]], fixed = TRUE)
    starts <- paste0("\n", x)
    ifelse(has("name", starts), 1, ifelse(has("main", starts), 2, ifelse(has("name", x), 3,
      ifelse(has("main", x), 4, ifelse(has("other", x), 5, Inf)))))
  }
  at <- Reduce(pmax, lapply(w, far))
  fns$fn[order(at)][seq_len(sum(is.finite(at)))]
}

# ---- the report's own items ------------------------------------------------------

# What the cards of a figure are made from: `plots` the names of the template's
# plots, `plot` the one they are laid on (`part`, else its first one; NULL: a
# figure of one plot without a name), `layout` the template's arrangement of
# its plots (its arguments; NULL: none, or one plot only), `ids` that plot's items' ids, `fns` its functions that one more takes
# the place of, `once` those that are drawn twice or stop the figure when added
# again, `tpl` its items the report's can take the place of (functions, by id),
# `off` those a field of the template has switched off; NULL where a card cannot be added: the report's content is its own R,
# or its template does not give a plot's items (a function that draws it)
.fig_base <- function(o, study, part = NULL) {
  if (inherits(o$content, "tfl_r")) return(NULL)
  o$content <- NULL
  # safe: a template that cannot be read is said by the template's own card, above these
  r <- tryCatch(.resolved_last(o, study), error = function(e) NULL)
  if (is.null(r) || inherits(r$content, "tfl_r")) return(NULL)
  named <- Filter(function(it) inherits(it, "tfl_plot"), r$content)
  plots <- vapply(named, function(it) it$fn, "")
  at <- if (isTRUE(part %in% plots)) match(part, plots) else 1L
  items <- if (length(named)) named[[at]]$items else r$content
  layout <- if (length(plots) > 1L) Find(function(it) identical(it$fn, .fig_layout_fn), r$content)$args
  kinds_of <- function(x) vapply(x, function(it) .fig_kind(it$fn %||% ""), "")
  kinds <- kinds_of(items)
  if (!"rtfplot" %in% vapply(r$content, function(it) it$fn %||% "", "") || !any(kinds %in% "plot") ||
        (!length(named) && any(kinds %in% "compose"))) return(NULL)
  fns <- vapply(items, function(it) it$fn %||% "", "")
  ids <- .fig_ids(items)
  # (a card in the place of one that is switched off is still drawn)
  off <- .fig_tpl_ids(o$template$name, if (length(named)) plots[[at]])
  off <- off[!names(off) %in% ids]
  # (ggplot2's own layers can be laid as often as wanted)
  adds <- kinds %in% "ggsurvfit_layer" |
    kinds %in% "layer" & !vapply(fns, function(f) identical(.schema_entry_of(f)$package, "ggplot2"), NA)
  list(plots = plots, plot = if (length(named)) plots[[at]], layout = layout, ids = c(ids[nzchar(ids)], names(off)),
       fns = unique(fns[kinds %in% .fig_replaces]), once = unique(fns[adds]),
       tpl = stats::setNames(fns, ids)[nzchar(ids) & kinds %in% .fig_kinds], off = off)
}
# The functions, by id, of the items a template has for its figure (`plot`: that
# plot's), whether its fields have them drawn or not
.fig_tpl_ids <- function(name, plot = NULL) {
  # safe: a template that cannot be read is said by the template's own card
  x <- tryCatch(.tflspec_fn(".tpl_def")(name, .tpl_study_dir())$content, error = function(e) NULL)
  fn <- function(x) vapply(x, function(it) as.character(setdiff(names(it), c("id", "when")))[1L], "")
  if (!is.null(plot)) x <- x[[match(plot, fn(x))]][[plot]]
  ids <- vapply(x, function(it) as.character(it$id %||% "")[1L], "")
  fns <- sub("^.*::", "", fn(x))
  stats::setNames(fns, ids)[nzchar(ids) & vapply(fns, .fig_kind, "") %in% .fig_kinds]
}
# The template's own item `id`, its arguments filled in for the report `o`: what
# a card in its place starts with
.fig_tpl_item <- function(o, study, plot, id) {
  o$content <- NULL
  x <- .resolved_last(o, study)$content
  if (!is.null(plot)) x <- Find(function(it) inherits(it, "tfl_plot") && identical(it$fn, plot), x)$items
  Find(function(it) identical(it$id, id), x)
}

# The card that arranges the plots, and what the page calls the whole figure
.fig_layout_fn <- "wrap_plots"
.fig_whole <- ".whole"
# The report's own arguments of it, and its content with them: of `args` (the
# card's) only what is another than the template's, one taken away `!unset` (the
# plots: the template's again, as an arrangement of none stops)
.fig_layout_at <- function(content) which(vapply(content %||% list(), function(it) identical(it$fn, .fig_layout_fn), NA))[1L]
.fig_layout_own <- function(content) {
  k <- .fig_layout_at(content)
  if (!is.na(k)) content[[k]]$args %||% list()
}
.fig_layout_with <- function(content, layout, args) {
  own <- args[!mapply(.same_value, args, layout[names(args)])]
  if (!length(unlist(own$plots))) own$plots <- NULL
  for (a in setdiff(names(layout), c(names(args), "plots"))) own[[a]] <- tflspec::tfl_unset()
  k <- .fig_layout_at(content)
  it <- if (length(own)) tflspec::tfl_item(.fig_layout_fn, own)
  if (is.na(k)) return(c(content, if (length(own)) list(it)))
  # (what the card does not show stays: its `when:` and `id:`)
  for (a in c("when", "id")) if (length(own)) it[[a]] <- content[[k]][[a]]
  append(content[-k], if (length(own)) list(it), k - 1L)
}
# its card: the template's arguments with the report's over them
.fig_layout_item <- function(content, layout) {
  own <- .fig_layout_own(content)
  args <- layout
  for (a in names(own)) args[[a]] <- if (!inherits(own[[a]], "tfl_unset")) own[[a]]
  list(fn = .fig_layout_fn, id = .fig_layout_fn, path = paste0("fig:", .fig_layout_fn), args = args, own_args = own,
       own_word = "This figure", present = length(own) > 0L,
       arg_from = lapply(stats::setNames(nm = names(args)), function(a) if (a %in% names(own)) "own" else "template"))
}

# The report's items on that plot, each with an id, and its content with them
# in place: a plot's own entry goes when it has none left, and the rest of the
# content (another plot's items) stays as it is
.fig_plot_at <- function(content, base) {
  which(vapply(content %||% list(), function(it) inherits(it, "tfl_plot") && identical(it$fn, base$plot), NA))[1L]
}
.fig_items <- function(content, base) {
  if (!is.null(base$plot)) {
    k <- .fig_plot_at(content, base)
    content <- if (!is.na(k)) content[[k]]$items
  }
  .fig_named(content, base)
}
.fig_with <- function(content, base, items) {
  if (is.null(base$plot)) return(items)
  k <- .fig_plot_at(content, base)
  if (is.na(k)) return(c(content, if (length(items)) list(tflspec::tfl_plot(base$plot, items))))
  if (length(items)) content[[k]]$items <- items else content <- content[-k]
  content
}

# The items of the report's content that its template's figure has no place
# for, by their place in it: the cards of a plot it has not (one switched off,
# or another template's), items beside plots with a name, an arrangement it has
# not or of plots it has not.  No card shows them: the page names them
.fig_left <- function(content, base) {
  which(vapply(content %||% list(), function(it) {
    if (inherits(it, "tfl_plot")) return(!it$fn %in% base$plots)
    if (identical(it$fn, .fig_layout_fn)) return(is.null(base$layout) || !all(unlist(it$args$plots) %in% base$plots))
    !is.null(base$plot) && .fig_kind(it$fn) %in% .fig_kinds
  }, NA))
}
# The report `o` after its template changed: the cards laid on the first plot
# of the one before (`was`, by name; NULL: it had none) go to this one's.
# NULL: this template does not say its figure yet (an argument still empty)
.fig_refit <- function(o, study, was = NULL) {
  base <- .fig_base(o, study)
  if (is.null(base)) return(NULL)
  left <- .fig_left(o$content, base)
  move <- left[vapply(o$content[left], function(it) {
    if (inherits(it, "tfl_plot")) identical(it$fn, was) else !identical(it$fn, .fig_layout_fn)
  }, NA)]
  if (length(move)) {
    items <- unlist(lapply(o$content[move], function(it) if (inherits(it, "tfl_plot")) it$items else list(it)), recursive = FALSE)
    content <- o$content[-move]
    o$content <- .fig_with(content, base, c(.fig_items(content, base), items))
  }
  list(o = o, plot = base$plot)
}

# the report's items that are cards of their own, by their place in its
# content: those that change no item of the template's
.fig_added <- function(content, base) {
  which(vapply(content %||% list(), function(it) !isTRUE(it$id %in% base$ids) && .fig_kind(it$fn) %in% .fig_kinds, NA))
}

# ... those in the place of one of the template's: the same id and function
.fig_over <- function(content, base) {
  tpl <- c(base$tpl, base$off)
  which(vapply(content %||% list(), function(it) isTRUE(it$id %in% names(tpl)) && identical(tpl[[it$id]], it$fn), NA))
}

# an id no other item has: geom_vline_1, geom_vline_2 ...
.fig_new_id <- function(fn, taken) {
  k <- 1L
  while (paste0(fn, "_", k) %in% taken) k <- k + 1L
  paste0(fn, "_", k)
}

# The content with the item `id` written (`args`): in its place, a new one at
# `at` (its place among the items when it was there before; the end)
.fig_put <- function(content, id, fn, args, at = Inf, when = NULL) {
  it <- tflspec::tfl_item(fn, args)
  it$id <- id
  k <- match(id, .fig_ids(content))
  if (!is.na(k)) {
    # (what the card does not show stays: its `when:`)
    it$when <- content[[k]]$when
    content[[k]] <- it
    return(content)
  }
  it$when <- when
  append(content %||% list(), list(it), after = min(at - 1, length(content)))
}
.fig_ids <- function(content) vapply(content %||% list(), function(it) it$id %||% "", "")

# The items without an id get one: a card is found by it
.fig_named <- function(content, base) {
  taken <- c(base$ids, .fig_ids(content))
  for (k in which(!nzchar(.fig_ids(content)))) {
    content[[k]]$id <- .fig_new_id(content[[k]]$fn, taken)
    taken <- c(taken, content[[k]]$id)
  }
  content
}

# the item `id` one place up or down among the cards (`by` -1, 1)
.fig_move <- function(content, id, by, base) {
  at <- .fig_added(content, base)
  k <- match(id, .fig_ids(content)[at])
  if (is.na(k) || !(k + by) %in% seq_along(at)) return(content)
  content[at[c(k, k + by)]] <- content[at[c(k + by, k)]]
  content
}

# What a card still needs before it can be written, as the card says it; NULL
# when it can.  A line without its place stops the figure; a scale with no
# value set takes the template's away and gives nothing for it.
.fig_missing <- function(fn, args) {
  has <- names(Filter(function(v) !is.null(v) && !inherits(v, "tfl_unset"), args %||% list()))
  any_of <- function(x) any(x %in% has)
  switch(fn,
    geom_vline = if (!any_of(c("xintercept", "mapping"))) "Not written yet: give the line's place on the x axis (xintercept).",
    geom_hline = if (!any_of(c("yintercept", "mapping"))) "Not written yet: give the line's place on the y axis (yintercept).",
    annotate = if (!any_of(c("x", "xmin", "xmax")) || !any_of(c("y", "ymin", "ymax")) ||
                     (any(args$geom %in% c("text", "label")) && !any_of("label")))
      "Not written yet: give the place (x, y) and the text (label).",
    if (.fig_kind(fn) %in% c("scale", "coord", "labs", "theme") && !length(has) &&
          !grepl("^theme_", fn)) "Not written yet: give at least one value.")
}

# ---- the page ------------------------------------------------------------------------

# The cards and the menu.  `items`: each a list(id, path, fn, args, present);
# `cid`: a card's input id of its path; `bodies`: their forms; `whole`: the one
# card is the arrangement's; `left`: the report's items with no place in it
.fig_cards_ui <- function(items, bodies, cid, base, whole = FALSE, new = NULL, lang = "en", left = NULL) {
  t <- function(x) tr(x, lang)
  cards <- lapply(seq_along(items), function(k) {
    it <- items[[k]]
    builder_card(
      cid(it$path), it$fn, .verb_meaning(it$fn), from = if (whole && !it$present) "template" else "own",
      switchable = FALSE, revert = whole && it$present,
      body = bodies[[k]], summary = .fig_summary(it, lang), path = it$path, lang = lang,
      tools = if (whole) "r" else c(if (!isTRUE(it$over)) c("up", "down"), "r", "remove"),
      own_label = if (isTRUE(it$present)) "This figure", empty = if (!whole && !isTRUE(it$present)) "Not written yet",
      new = identical(it$path, new))
  })
  over <- vapply(items, function(it) isTRUE(it$over), NA)
  off <- Filter(function(it) it$id %in% names(base$off), items[over])
  sep <- function(label, note) shiny::div(
    class = "rp-card-sep", shiny::tags$span(class = "rp-card-sep-label", t(label)),
    shiny::tags$span(class = "rp-card-sep-note", t(note)))
  shiny::div(
    class = "rp-builder-cards rp-fig-cards mt-3",
    if (length(left)) shiny::div(
      class = "alert alert-warning py-2 small", t("The template's figure has no place for these items of the report, and can stop on them:"),
      shiny::tags$ul(class = "mb-1", lapply(left, function(it) shiny::tags$li(
        shiny::tags$code(it$fn), " ", if (inherits(it, "tfl_plot")) paste(vapply(it$items, function(x) x$fn, ""), collapse = ", ") else
          .item_summary(it, lang = lang)))),
      .btn("fig_left_out", t("Take them out"), class = "btn-sm btn-outline-secondary")),
    if (!is.null(base$layout)) .fig_parts_ui(base, whole, lang),
    if (any(over)) list(sep("Cards replaced",
                            "The template's fields do not reach them. Remove: the template's again."),
                        if (length(off)) shiny::p(class = "small text-warning-emphasis mb-1", sprintf(
                          t("Switched off in the template's fields, but still drawn from the card here: %s."),
                          paste(vapply(off, function(it) .label_text(.verb_meaning(it$fn), lang) %||% it$fn, ""), collapse = ", "))),
                        cards[over]),
    if (!whole) sep("Cards added", "Laid on the template's figure, in this order."),
    cards[!over], if (!whole) .fig_add_menu(base, lang, had = vapply(items[over], function(it) it$id, "")))
}
# ... which plot's cards they are: the whole figure, or a plot by its name
.fig_parts_ui <- function(base, whole, lang = "en") {
  on <- if (whole) .fig_whole else base$plot
  shiny::div(
    class = "rp-fig-parts mb-2", shiny::tags$span(class = "small text-muted", tr("Cards of:", lang)),
    lapply(c(.fig_whole, base$plots), function(p) shiny::tags$button(
      type = "button", class = paste("btn btn-sm", if (identical(p, on)) "btn-primary" else "btn-outline-primary"),
      `aria-pressed` = if (identical(p, on)) "true" else "false", `data-part` = p,
      onclick = "Shiny.setInputValue('fig_part', this.dataset.part, {priority: 'event'})",
      if (identical(p, .fig_whole)) tr("Whole figure", lang) else p)))
}
# ... a card's mark after an edit, and Revert beside the arrangement's own
.fig_mark <- function(it, id, lang = "en") {
  if (identical(it$fn, .fig_layout_fn)) {
    if (!it$present) return(from_badge("template", lang))
    return(shiny::tagList(from_badge("own", lang, own = "This figure"), .card_revert(id, lang)))
  }
  if (it$present) from_badge("own", lang, own = "This figure") else
    shiny::tags$span(class = "rp-badge rp-badge-absent", tr("Not written yet", lang))
}
# ... and the marks of its fields, by argument
.fig_field_marks <- function(it, lang = "en") {
  lapply(stats::setNames(nm = setdiff(.schema_entry_of(it$fn)$visible, "...")), function(a) {
    if (a %in% names(it$args)) as.character(from_badge(it$arg_from[[a]], lang, own = it$own_word)) else ""
  })
}
# ... a card's line: what it still needs, else its values
.fig_summary <- function(it, lang = "en") {
  miss <- .fig_missing(it$fn, it$args)
  if (is.null(miss)) .item_summary(it, lang = lang) else tr(miss, lang)
}

.fig_add_item <- function(fn, lang = "en") {
  shiny::tags$li(shiny::tags$a(
    href = "#", class = "dropdown-item", `data-fn` = fn,
    onclick = "event.preventDefault(); Shiny.setInputValue('fig_add_pick', this.dataset.fn, {priority: 'event'})",
    builder_label(.verb_meaning(fn), fn, "fn", lang)))
}
# `had`: the template's items a card stands in the place of already
.fig_add_menu <- function(base, lang = "en", had = character()) {
  t <- function(x) tr(x, lang)
  head <- function(x) shiny::tags$li(shiny::tags$h6(class = "dropdown-header", t(x)))
  more <- setdiff(base$fns, .fig_usual)
  tpl <- base$tpl[setdiff(names(base$tpl), had)]
  shiny::div(
    class = "dropdown rp-add-menu mt-2",
    shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-primary dropdown-toggle",
                       `data-bs-toggle` = "dropdown", `data-bs-auto-close` = "outside", `aria-expanded` = "false",
                       paste0("+ ", t("Add a card"))),
    shiny::tags$ul(
      class = "dropdown-menu rp-fig-menu",
      # (while something is typed, only what it finds)
      shiny::tags$li(class = "px-3", oninput = "this.parentNode.classList.toggle('rp-finding', !!event.target.value.trim())", shiny::textInput("fig_add_find", NULL, width = "100%",
                                                      placeholder = t("Search all by name or meaning"))),
      shiny::tags$li(shiny::uiOutput("fig_add_hits")),
      head("Often used"), lapply(.fig_usual, .fig_add_item, lang = lang),
      if (length(more)) list(head("Of the template's figure: one more, after it"), lapply(more, .fig_add_item, lang = lang)),
      # (the last choice: one more card keeps the template's)
      if (length(tpl)) shiny::tags$li(shiny::tags$details(
        class = "px-3 rp-fig-over", shiny::tags$summary(class = "small text-muted", t("Replace a card of the template")),
        shiny::tags$ul(class = "list-unstyled mb-0", lapply(names(tpl), function(id) shiny::tags$li(shiny::tags$a(
          href = "#", class = "dropdown-item", `data-id` = id,
          onclick = "event.preventDefault(); Shiny.setInputValue('fig_over_pick', this.dataset.id, {priority: 'event'})",
          builder_label(.verb_meaning(tpl[[id]]), tpl[[id]], "fn", lang), " ", shiny::tags$span(class = "small text-muted", id)))))))))
}
# ... what the search found: the first 12, and how many more there are; not
# what the template's figure has and can have only once (`once`)
.fig_hits_ui <- function(text, once = NULL, lang = "en") {
  fn <- .fig_find(text)
  if (!nzchar(trimws(text %||% ""))) return(NULL)
  had <- intersect(fn, once)
  fn <- setdiff(fn, once)
  note <- if (!length(fn) && length(had)) sprintf(tr("The template's figure has it already: %s.", lang), paste0(had, "()", collapse = ", ")) else
    if (!length(fn)) tr("None found.", lang) else
    if (length(fn) > 12L) sprintf(tr("%d more: type more of the name.", lang), length(fn) - 12L)
  shiny::tags$ul(class = "list-unstyled mb-0", lapply(utils::head(fn, 12L), .fig_add_item, lang = lang),
                 if (!is.null(note)) shiny::tags$li(class = "px-3 small text-muted", note))
}

.fig_cards_css <- "
.rp-fig-menu { min-width: 24em; max-height: 60vh; overflow-y: auto; }
.rp-fig-menu.rp-finding > li:nth-child(n+3) { display: none; }
.rp-fig-menu .form-group { margin-bottom: .25rem; }
.rp-fig-parts { display: flex; gap: .35rem; align-items: center; flex-wrap: wrap; }
.rp-fig-cards .rp-group-row > .rp-group-cell { flex: 1 1 15em; }
"
