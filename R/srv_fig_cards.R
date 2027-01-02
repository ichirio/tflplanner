# app_server(): the cards a report adds to its figure (R/fig_cards.R; spec
# 3-11-6), run in app_server()'s environment (.srv_part()).  They are items of
# the report's own content: drawn when that is another than the one written
# here last, so a field typed in keeps its focus.
# Checked for size and speed: 2027-01-02
.srv_fig_cards <- function() {
  # `held`: the report and its content as last drawn or written here; `items`:
  # the cards drawn; `pending`: by report, the cards that still need a value
  fig <- new.env(parent = emptyenv())
  fig$n <- sample.int(1e6L, 1L) * 10L
  fig$pending <- list()
  fig$folds <- new.env(parent = emptyenv())
  fig_ver <- shiny::reactiveVal(0L)
  fig_drawn <- shiny::reactiveVal(0L)
  fig_content <- function(id) rv$p$spec$outputs[[id]]$content
  # the report whose figure can take cards now, NULL for none
  fig_id <- .changed_only(shiny::reactive({
    id <- current()
    if (!is.null(id) && identical(report_kind(), "figure") && !is.null(.tpl_of(rv$p, id))) id
  }))
  shiny::observe({
    id <- fig_id()
    now <- list(id, if (!is.null(id)) fig_content(id))
    if (identical(now, fig$held)) return()
    fig$held <- now
    fig_ver(shiny::isolate(fig_ver()) + 1L)
  }, priority = 10)
  cid <- function(path, n = fig$n) paste0("g", n, "_card_", gsub("[^A-Za-z0-9_]", "_", path))

  output$fig_cards_form <- shiny::renderUI({
    fig_ver()
    id <- fig_id()
    fig$items <- list()
    if (is.null(id)) return(NULL)
    p <- shiny::isolate(rv$p)
    fig$base <- .fig_base(p$spec$outputs[[id]], p$spec$study)
    if (is.null(fig$base)) return(NULL)
    content <- .fig_named(p$spec$outputs[[id]]$content, fig$base)
    its <- lapply(content[.fig_added(content, fig$base)], function(it) c(unclass(it), list(present = TRUE)))
    its <- c(its, lapply(fig$pending[[id]] %||% list(), c, list(present = FALSE)))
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

  # the report's content written by this screen (`redraw`: the cards again)
  fig_write <- function(content, redraw = TRUE) {
    id <- fig$rid
    if (!isTRUE(tpl_own_write(id, function(o) {
      o$content <- content
      o
    }, redraw = FALSE))) return(FALSE)
    fig$held <- list(id, fig_content(id))
    if (redraw) fig_ver(fig_ver() + 1L)
    TRUE
  }
  fig_now <- function() .fig_named(fig_content(fig$rid), fig$base)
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
    id <- fig$rid
    wait <- Filter(function(x) !identical(x$id, it$id), fig$pending[[id]] %||% list())
    now <- fig_now()
    at <- match(it$id, .fig_ids(now))
    if (is.null(.fig_missing(it$fn, args))) {
      if (!fig_write(.fig_put(now, it$id, it$fn, args, it$at %||% Inf), redraw)) return(invisible())
      it$present <- TRUE
    } else {
      if (!is.na(at)) {
        it$at <- at
        if (!fig_write(now[-at], redraw)) return(invisible())
      }
      it$present <- FALSE
      wait <- c(wait, list(list(id = it$id, fn = it$fn, args = args, at = it$at)))
    }
    fig$pending[[id]] <- wait
    it["args"] <- list(args)
    k <- fig_at(it$path)
    if (length(k)) fig$items[[k]] <- it
    mark <- if (it$present) from_badge("own", lang, own = "This figure") else
      shiny::tags$span(class = "rp-badge rp-badge-absent", t("Not written yet"))
    if (!redraw) session$sendCustomMessage("rp-card-mark", list(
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
  .waiting(session, fig_says, ms = 250, drawn = fig_drawn, apply = function(now) {
    for (path in names(now)) {
      k <- fig_at(path)
      if (!length(k)) next
      it <- fig$items[[k]]
      card_problems(path, attr(now[[path]], "problems"), cid(path))
      args <- spec_card_args(now[[path]], it, it$fn)
      if (!.args_same_r(it$fn, args, it$args %||% list())) fig_set(it, args)
    }
  })

  shiny::observeEvent(input$fig_add_pick, {
    fn <- as.character(input$fig_add_pick)
    shiny::req(fn %in% .fig_fns()$fn, identical(fig$rid, current()), fig$base)
    .waiting_take(session)
    ids <- c(fig$base$ids, .fig_ids(fig_now()), .fig_ids(fig$pending[[fig$rid]]))
    it <- list(id = .fig_new_id(fn, ids), fn = fn)
    it$path <- fig$just_added <- paste0("fig:", it$id)
    fig_set(it, .fig_starter[[fn]] %||% list(), redraw = TRUE)
    fig_ver(fig_ver() + 1L)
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
      fig$pending[[fig$rid]] <- Filter(function(x) !identical(x$id, it$id), fig$pending[[fig$rid]])
      fig_ver(fig_ver() + 1L)
    }
  })
  shiny::observeEvent(input$fig_card_move, {
    .waiting_take(session)
    it <- fig_item(input$fig_card_move$path)
    fig_write(.fig_move(fig_now(), it$id, if (identical(input$fig_card_move$by, "up")) -1L else 1L, fig$base))
  })
  shiny::observeEvent(input$b_card_r, {
    it <- fig_item(input$b_card_r$path)
    it$id_of <- fig$rid
    it$write <- function(args) fig_set(it, args, redraw = TRUE)
    card_r_open(it)
  })
  # (the cards that were never written go with the changes discarded)
  shiny::observeEvent(rv$discard_ver, {
    fig$pending <- list()
    fig_ver(fig_ver() + 1L)
  }, ignoreInit = TRUE, priority = 10)
  .srv_keep(environment())
}
