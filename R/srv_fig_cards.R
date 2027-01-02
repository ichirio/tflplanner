# app_server(): the cards a report adds to its figure (R/fig_cards.R; spec
# 3-11-6), run in app_server()'s environment (.srv_part()).  They are items of
# the report's own content: drawn when that is another than the one written
# here last, so a field typed in keeps its focus.
# Checked for size and speed: 2027-01-02
.srv_fig_cards <- function() {
  # `held`: the report, its content and template as last drawn or written here;
  # `base`: what its template gives; `items`: the cards drawn; `used`: the ids
  # given in this session
  fig <- new.env(parent = emptyenv())
  fig$n <- sample.int(1e6L, 1L) * 10L
  fig$folds <- new.env(parent = emptyenv())
  # the open report's cards that still need a value (`rid`: the report), in no
  # report yet: asked about and let go as the analysis cards' are
  fig_pend <- shiny::reactiveVal(list())
  fig_ver <- shiny::reactiveVal(0L)
  fig_drawn <- shiny::reactiveVal(0L)
  fig_redraw <- function() fig_ver(shiny::isolate(fig_ver()) + 1L)
  fig_drop <- function() if (length(shiny::isolate(fig_pend()))) {
    fig_pend(list())
    fig_redraw()
  }
  fig_unfinished <- function() {
    d <- Filter(function(x) !identical(x$args, x$from), fig_pend())
    vapply(d, function(x) sprintf(t("The card %s is not in the report yet."), .label_text(.verb_meaning(x$fn), lang)), "")
  }
  # the report whose figure can take cards now, NULL for none
  fig_id <- .changed_only(shiny::reactive({
    id <- current()
    if (!is.null(id) && identical(report_kind(), "figure") && !is.null(.tpl_of(rv$p, id))) id
  }))
  fig_key <- function(id) if (!is.null(id)) list(id, rv$p$spec$outputs[[id]]$content, rv$p$spec$outputs[[id]]$template)
  shiny::observe({
    id <- fig_id()
    was <- fig$held
    now <- fig_key(id)
    if (identical(now, was)) return()
    base <- if (!is.null(id)) .fig_base(rv$p$spec$outputs[[id]], rv$p$spec$study)
    fig$held <- now
    # (Undo puts the whole report back: a card it has again is not waiting)
    pend <- shiny::isolate(fig_pend())
    ids <- if (length(pend) && !is.null(base)) .fig_ids(.fig_items(now[[2L]], base))
    back <- vapply(pend, function(x) identical(x$rid, id) && x$id %in% ids, NA)
    if (any(back)) fig_pend(pend[!back])
    # (an argument of the template edited: the cards again only when they
    # are made from it)
    if (identical(now[1:2], was[1:2]) && identical(base, fig$base)) return()
    fig$base <- base
    fig_redraw()
  }, priority = 10)
  cid <- function(path, n = fig$n) paste0("g", n, "_card_", gsub("[^A-Za-z0-9_]", "_", path))

  output$fig_cards_form <- shiny::renderUI({
    fig_ver()
    id <- fig_id()
    fig$items <- list()
    if (is.null(id)) return(NULL)
    if (is.null(fig$base)) return(NULL)
    content <- shiny::isolate(.fig_items(rv$p$spec$outputs[[id]]$content, fig$base))
    its <- lapply(content[.fig_added(content, fig$base)], function(it) c(unclass(it), list(present = TRUE)))
    its <- c(its, lapply(Filter(function(it) identical(it$rid, id), shiny::isolate(fig_pend())), c, list(present = FALSE)))
    # (every value is this figure's own: the card's head says it, no field again)
    fig$items <- lapply(its, function(it) {
      c(it, list(path = paste0("fig:", it$id), arg_from = lapply(it$args, function(v) "own")))
    })
    fig$rid <- id
    fig$n <- fig$n + 1L
    fig$folds <- bform$folds
    fig_drawn(fig$n)
    cols <- if (length(fig$items)) c("time", "estimate", "strata", shiny::isolate(tpl_all_cols()))
    bodies <- lapply(fig$items, function(it) {
      spec_card(cid(it$path), it$fn, it, lang = lang, fold = fig$folds, ctx = list(choices = unique(cols)))
    })
    new <- fig$just_added
    fig$just_added <- NULL
    .fig_cards_ui(fig$items, bodies, cid, fig$base, new, lang)
  })
  output$fig_add_hits <- shiny::renderUI({
    fig_drawn()
    .fig_hits_ui(input$fig_add_find, fig$base$once, lang)
  })

  # the report's items written by this screen
  fig_write <- function(items) {
    if (!isTRUE(tpl_own_write(fig$rid, function(o) {
      o$content <- .fig_with(o$content, fig$base, items)
      o
    }, redraw = FALSE))) return(FALSE)
    fig$held <- fig_key(fig$rid)
    TRUE
  }
  fig_now <- function() .fig_items(rv$p$spec$outputs[[fig$rid]]$content, fig$base)
  fig_at <- function(path) which(vapply(fig$items, function(it) identical(it$path, as.character(path)), NA))
  # (a press is for the report whose cards are on the page)
  fig_item <- function(path) {
    k <- fig_at(path)
    shiny::req(length(k) == 1L, identical(fig$rid, current()))
    fig$items[[k]]
  }

  # a card's arguments: written once it has what it needs; until then, and
  # when that is taken away, kept here and not in the report
  fig_set <- function(it, args, redraw = FALSE) {
    now <- fig_now()
    at <- match(it$id, .fig_ids(now))
    it["args"] <- list(args)
    it$present <- is.null(.fig_missing(it$fn, args))
    if (!it$present && !is.na(at)) {
      it$at <- at
      it$when <- now[[at]]$when
      it$from <- NULL
    }
    content <- if (it$present) .fig_put(now, it$id, it$fn, args, it$at %||% Inf, it$when) else if (!is.na(at)) now[-at]
    if (!is.null(content) && !fig_write(content)) return(invisible())
    fig_pend(c(Filter(function(x) !identical(x$id, it$id), fig_pend()),
               if (!it$present) list(c(it[intersect(c("id", "fn", "args", "at", "when", "from"), names(it))], list(rid = fig$rid)))))
    k <- fig_at(it$path)
    if (length(k)) fig$items[[k]] <- it
    mark <- if (it$present) from_badge("own", lang, own = "This figure") else
      shiny::tags$span(class = "rp-badge rp-badge-absent", t("Not written yet"))
    if (redraw) fig_redraw() else session$sendCustomMessage("rp-card-mark", list(
      card = cid(it$path), html = as.character(mark), summary = .fig_summary(it, lang)))
    invisible()
  }

  # the fields, read once the typing pauses
  fig_says <- shiny::reactive({
    n <- fig_drawn()
    shiny::req(fig_id(), identical(fig$rid, fig_id()), length(fig$items))
    out <- lapply(fig$items, function(it) spec_card_read(input, cid(it$path, n), it$fn))
    names(out) <- vapply(fig$items, function(it) it$path, "")
    Filter(Negate(is.null), out)
  })
  .waiting(session, fig_says, ms = 250, drawn = fig_drawn, apply = function(now) builder_guard({
    for (path in names(now)) {
      k <- fig_at(path)
      if (length(k) != 1L) next
      it <- fig$items[[k]]
      card_problems(path, attr(now[[path]], "problems"), cid(path))
      args <- spec_card_args(now[[path]], it, it$fn)
      if (!.args_same_r(it$fn, args, it$args %||% list())) fig_set(it, args)
    }
  }))

  shiny::observeEvent(input$fig_add_pick, {
    fn <- as.character(input$fig_add_pick)
    shiny::req(fn %in% .fig_fns()$fn, identical(fig$rid, current()), fig$base)
    .waiting_take(session)
    # (an id once given is not given again: a card removed may come back, Undo)
    it <- list(id = .fig_new_id(fn, c(fig$base$ids, .fig_ids(fig_now()), fig$used)), fn = fn)
    fig$used <- c(fig$used, it$id)
    it$path <- fig$just_added <- paste0("fig:", it$id)
    it$from <- .fig_starter[[fn]] %||% list()
    fig_set(it, it$from, redraw = TRUE)
  })
  shiny::observeEvent(input$b_card_remove, {
    it <- fig_item(input$b_card_remove$path)
    was <- rv$p
    if (it$present) {
      now <- fig_now()
      if (!fig_write(now[!.fig_ids(now) %in% it$id])) return()
      bform$undo <- list(id = fig$rid, fn = it$fn, p = was)
      card_removed(it$fn)
    } else {
      fig_pend(Filter(function(x) !identical(x$id, it$id), fig_pend()))
    }
    fig_redraw()
  })
  shiny::observeEvent(input$fig_card_move, {
    .waiting_take(session)
    it <- fig_item(input$fig_card_move$path)
    now <- .fig_move(fig_now(), it$id, if (identical(input$fig_card_move$by, "up")) -1L else 1L, fig$base)
    if (!identical(now, fig_now()) && fig_write(now)) fig_redraw()
  })
  shiny::observeEvent(input$b_card_r, {
    it <- fig_item(input$b_card_r$path)
    it$id_of <- fig$rid
    it$write <- function(args) fig_set(it, args, redraw = TRUE)
    card_r_open(it)
  })
  # (the cards that were never written go with the changes discarded, and with the study)
  shiny::observeEvent(list(rv$discard_ver, study_open()), fig_drop(), ignoreInit = TRUE, priority = 10)
  .srv_keep(environment())
}
