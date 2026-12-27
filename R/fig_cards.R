# A figure's content as cards (tflplanner 3-11-6): the report's `content:`
# is items, one function call each (ggplot(), geom_line(), scale_*(),
# labs(), theme(), rtfplot() ...), and the builder shows one card an item --
# the cards of a table's builder (R/builder_cards.R, R/spec_card.R), drawn
# by .table_cards() and read and written back through .spec_items() /
# .spec_set_item(), the same for every kind of report.  What is a figure's
# here is only which reports have such cards and the words of its groups.
# A figure whose content is R code, or a template's own card, is shown as
# it was.

# the group lines of a figure's cards (the schema's `stage`: mapping,
# finishing, output)
.fig_section_labels <- c(mapping = "Plot and layers", finish = "Scales, labels and theme",
                         output = "Arrangement and image")
.fig_section_notes <- c(
  mapping = "What is drawn: the data, the mapping and the layers",
  finish = "How it looks: scales, labels, panels and theme",
  output = "How the plots are put together and written")

# Whether the figure `id` is edited as cards: a figure report whose own
# content is items (not R code), with no template of its own
.fig_cards_on <- function(p, id) {
  if (is.null(id) || is.null(p$spec) || !is.null(.part_of(id))) return(FALSE)
  if (!identical(tryCatch(report_info(p, id)$type, error = function(e) ""), "figure")) return(FALSE)
  if (!is.null(.tpl_of(p, id))) return(FALSE)
  o <- tryCatch(.spec_output(p, id), error = function(e) NULL)
  if (is.null(o) || inherits(o$content, "tfl_r") || !is.list(o$content)) return(FALSE)
  !is.null(tryCatch(.spec_items(p, id), error = function(e) NULL))
}

# The figure's items as the cards read them: `required` where the schema's
# tier says so; (no Remove and no "Edit as R" yet: `fixed`)
.fig_cards_items <- function(p, id) {
  sp <- .spec_items(p, id)
  if (is.null(sp)) return(list())
  lapply(.spec_items_view(sp, p, id), function(it) {
    it$required <- identical(.plan_tier(it$fn), "required")
    it$fixed <- TRUE
    it$switch <- FALSE
    it$removable <- FALSE
    it
  })
}

# The columns a figure's fields offer: those of the study's datasets
.fig_cards_columns <- function(p, root) {
  d <- tryCatch(.tpl_data_cols(root, p), error = function(e) list())
  cols <- unique(unlist(lapply(d, names), use.names = FALSE))
  stats::setNames(cols, cols)
}

.srv_fig_cards <- function() {
  fig_case <- shiny::reactiveVal("no")
  shiny::observe({
    id <- current()
    p <- rv$p
    fig_case(if (!is.null(id) && has_study() && .fig_cards_on(p, id)) "yes" else "no")
  }, priority = 100)
  output$fig_cards <- shiny::renderText(fig_case())
  shiny::outputOptions(output, "fig_cards", suspendWhenHidden = FALSE)
  fc <- new.env(parent = emptyenv())
  fc$items <- list()
  fc$n <- 0L
  # (for the tests)
  session$userData$fig_cards <- fc
  fig_drawn <- shiny::reactiveVal(0L)
  card_id <- function(n, path) paste0("fc", n, "_card_", gsub("[^A-Za-z0-9_]", "_", path))
  output$fig_cards_form <- shiny::renderUI({
    rv$bver
    shiny::req(fig_case() == "yes")
    id <- current()
    p0 <- shiny::isolate(rv$p)
    items <- .fig_cards_items(p0, id)
    fc$id <- id
    fc$items <- items
    fc$n <- fc$n + 1L
    n <- fc$n
    fig_drawn(n)
    cols <- .fig_cards_columns(p0, shiny::isolate(rv$study$path))
    bodies <- stats::setNames(lapply(items, function(it) {
      spec_card(card_id(n, it$path), it$fn, it, lang = lang, fold = new.env(parent = emptyenv()),
                ctx = list(choices = cols))
    }), vapply(items, function(it) it$path, ""))
    shiny::div(class = "rp-fig-cards",
               .table_cards(items, bodies, id = function(path) card_id(n, path), lang = lang,
                            kind = "figure"))
  })
  fig_says <- shiny::reactive({
    fig_drawn()
    shiny::req(fig_case() == "yes")
    out <- list()
    for (it in fc$items) {
      r <- spec_card_read(input, card_id(fc$n, it$path), it$fn)
      if (!is.null(r)) out[[it$path]] <- r
    }
    out
  })
  .waiting(session, fig_says, ms = 250, drawn = fig_drawn, apply = function(now) {
    id <- fc$id
    for (path in names(now)) {
      at <- which(vapply(fc$items, function(it) identical(it$path, path), NA))
      if (!length(at)) next
      it <- fc$items[[at[1L]]]
      k <- if (grepl("#", path, fixed = TRUE)) as.integer(sub("^.*#", "", path)) else 1L
      args <- spec_card_args(now[[path]], it, it$fn)
      if (.args_same_r(it$fn, args, it$args %||% list())) next
      p2 <- guarded(.spec_set_item(rv$p, id, it$fn, args, k))
      if (is.null(p2)) next
      rv$p <- p2
      rv$btouched <- TRUE
      fresh <- Find(function(x) identical(x$path, path), .fig_cards_items(p2, id))
      if (!is.null(fresh)) fc$items[[at[1L]]][c("args", "own_args", "from", "arg_from", "below", "revert")] <-
        fresh[c("args", "own_args", "from", "arg_from", "below", "revert")]
    }
  })
  # the preview: the figure drawn from its items (the template figures' own)
  output$fig_cards_bar <- shiny::renderUI({
    shiny::req(fig_case() == "yes")
    shiny::div(class = "d-flex align-items-center gap-1 mb-1 rp-pv-bar",
               .btn("fig_cards_preview", t("Update preview"), class = "btn-sm btn-outline-primary py-0"),
               help_tip(t(.preview_tip)))
  })
  shiny::observeEvent(input$fig_cards_preview, tpl_fig_draw())
  invisible()
}
