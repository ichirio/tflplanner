# app_server(): the analyses a report adds to its template's
# (R/analysis_card.R), run in app_server()'s environment (.srv_part()).
# A card's item is written into the report's SPEC once it is whole and right;
# until then what is typed is the card's draft -- kept through every redraw,
# asked about when the report is left (leaving_loses()) -- and the report keeps
# the item as it was.
.srv_analysis_card <- function() {
  # The drafts by card: list(report, was, item, from) -- `was` the id of the
  # written item it changes (NA: a new one), `item` as the card has it, `from`
  # as it was before anything was typed
  acard_drafts <- shiny::reactiveVal(list())
  # (each card's id on the page: a number an analysis keeps while the app runs,
  # whatever goes before it; a renamed one keeps its card)
  acard_no <- new.env()
  acard_no$n <- 0L
  acard_no$of <- list()
  acard_new_cid <- function() {
    acard_no$n <- acard_no$n + 1L
    paste0("tpl_an", acard_no$n)
  }
  acard_cid <- function(id, item_id) {
    key <- paste(id, item_id, sep = "\r")
    if (is.null(acard_no$of[[key]])) acard_no$of[[key]] <- acard_new_cid()
    acard_no$of[[key]]
  }
  acard_drop <- function() if (length(shiny::isolate(acard_drafts()))) acard_drafts(list())
  acard_draft <- function(cid, d) {
    x <- shiny::isolate(acard_drafts())
    x[[cid]] <- d
    acard_drafts(x)
  }
  # (what was typed and is in no report yet; a card just added holds nothing)
  acard_unfinished <- function() {
    d <- Filter(function(x) !identical(x$item, x$from), acard_drafts())
    vapply(unname(d), function(x) {
      if (is.na(x$was)) sprintf(t("The analysis %s is not in the report yet."), .or_na(.item_id(x$item), .item_id(x$from))) else
        sprintf(t("The change of the analysis %s is not in the report yet."), x$was)
    }, "")
  }

  # The open report's cards, in its order, the new ones after: list(tp, own,
  # tpl, ids, cards); NULL: no report of a layout or report template, or its
  # analyses are R code.  Each card: cid, k (its place in the report, NA: not
  # in it), item, new, written
  acard_state <- function(id) {
    p <- shiny::isolate(rv$p)
    tp <- .tpl_of(p, id %||% "")
    defs <- .acard_defs()
    o <- if (!is.null(tp)) p$spec$outputs[[id]]
    own <- if (!is.null(o)) .acard_own(o)
    if (is.null(own) || is.null(defs)) return(NULL)
    tpl <- .acard_template(o, p$spec$study)
    ids <- .acard_template_ids(tpl, tp$name, p$spec$study$dir)
    drafts <- shiny::isolate(acard_drafts())
    names_of <- vapply(own, function(e) if (is.list(e)) .item_id(e) else NA_character_, "")
    cards <- lapply(seq_along(own), function(k) {
      e <- own[[k]]
      why <- if (names_of[k] %in% names_of[-k]) t("two analyses of this ID") else .acard_written(e, defs, ids, t)
      cid <- if (is.null(why)) acard_cid(id, names_of[k])
      list(cid = cid, k = k, item = if (!is.null(cid)) drafts[[cid]]$item %||% e else e, new = FALSE, written = why)
    })
    more <- drafts[vapply(drafts, function(d) is.na(d$was) && identical(d$report, id), NA)]
    cards <- c(cards, lapply(names(more), function(cid) list(cid = cid, k = NA_integer_, item = more[[cid]]$item, new = TRUE)))
    list(tp = tp, defs = defs, own = own, tpl = tpl, ids = ids, cards = cards, o = o)
  }

  # The report's data rows, as its analyses name them, and a row's columns:
  # tflspec's (the check's: the dataset's, those added, made and joined; NULL
  # when R code makes the row)
  acard_data <- function(id) {
    p <- shiny::isolate(rv$p)
    ad <- .adata_rows(p, id)
    d <- shiny::isolate(tpl_data())
    names(d) <- toupper(names(d))
    # safe: the view only read, in the form tflspec's column rule takes
    ard <- structure(p$ard, class = "tfl_ard_spec")
    list(ids = ad$data_id, cols = function(what) {
      .tflspec_fn(".sby_columns")(ard, ad, what, function(ds) d[[toupper(ds)]])
    })
  }
  acard_checked <- function(st, card, id = current()) {
    p <- shiny::isolate(rv$p)
    d <- acard_data(id)
    # safe: a data code that is not read is said on its own card; its methods are not known here
    own <- tryCatch(shiny::isolate(own_data())$name, error = function(e) NULL)
    # safe: the view only read, for the names a denominator may have
    dens <- c(.tflspec_fn(".den_words"), .study_rows(p, "populations")$population_id, .study_rows(p, "datasets")$dataset)
    others <- Filter(function(x) !identical(x$cid, card$cid) || is.null(card$cid), st$cards)
    .acard_problems(
      card$item, st$defs, ids = c(st$ids, unlist(lapply(others, function(x) .acard_ids(x$item)))),
      data = d$ids, cols = d$cols, own = own,
      needs = function(m) tryCatch({ .need_ard_methods(m); NULL }, error = function(e) .error_text(e, t)),
      dens = dens, t = t)
  }

  # The step's part for report `id` (tpl_card_make() draws it); a listing has
  # no analysis step
  acard_ui <- function(id, kind) {
    st <- if (!identical(kind, "listing")) acard_state(id)
    if (is.null(st)) return(NULL)
    d <- acard_data(id)
    acard_observe(st)
    .acard_ui(st$cards, st$defs, function(item) .acard_sources(item, d$ids, d$cols, t),
              prints = .acard_prints(.tpl_resolve_kept(st$o, shiny::isolate(rv$p)$spec$study)$content, kind, t),
              lang = lang, label = method_label)
  }

  # One field: the card's item with it, written when it is whole and right;
  # else the card's draft, the reason said at the field
  acard_edit <- function(cid, key) {
    id <- current()
    st <- acard_state(id)
    card <- if (!is.null(st)) Find(function(x) identical(x$cid, cid), st$cards)
    if (is.null(card)) return()
    v <- builder_card_read(input, cid, .dcard_schema(st$defs), args = key)[[key]]
    if (is.character(v) && !is.object(v)) v <- trimws(v)
    # (a value emptied, or "(none)": the key is not written)
    if (.is_unset(v) || !length(v)) v <- NULL
    def <- .arg_def(st$defs, key)
    if (.acard_same(card$item[[key]], v, def)) return()
    # (a switch that says off and was not written: no edit)
    if (identical(def$type, "logical") && isFALSE(v) && is.null(card$item[[key]])) return()
    card$item <- .put_key(card$item, key, v, st$defs$name)
    acard_take(id, st, card, redraw = key %in% c("id", "method", .dcard_drives(st$defs)))
  }
  acard_take <- function(id, st, card, redraw) {
    is <- acard_checked(st, card, id)
    was <- if (!is.na(card$k)) .item_id(st$own[[card$k]]) else NA_character_
    from <- shiny::isolate(acard_drafts())[[card$cid]]$from %||% if (!is.na(card$k)) st$own[[card$k]]
    ok <- !length(is$missing) && !length(is$wrong) &&
      isTRUE(tpl_own_write(id, function(o) .acard_put(o, card$k, card$item), redraw || card$new))
    if (!ok) {
      acard_draft(card$cid, list(report = id, was = was, item = card$item, from = from))
      if (redraw) tpl_ver(tpl_ver() + 1L)
      return()
    }
    # (it keeps its card, under its name of now)
    if (!is.na(was)) acard_no$of[[paste(id, was, sep = "\r")]] <- NULL
    acard_no$of[[paste(id, .item_id(card$item), sep = "\r")]] <- card$cid
    acard_draft(card$cid, NULL)
  }
  acard_remove <- function(cid) {
    id <- current()
    st <- acard_state(id)
    card <- if (!is.null(st)) Find(function(x) identical(x$cid, cid), st$cards)
    if (is.null(card)) return()
    if (!is.na(card$k) && !isTRUE(tpl_own_write(id, function(o) .acard_put(o, card$k, NULL)))) return()
    acard_draft(cid, NULL)
    if (is.na(card$k)) tpl_ver(tpl_ver() + 1L)
  }
  shiny::observeEvent(input$tpl_an_add, {
    id <- current()
    st <- acard_state(id)
    if (is.null(st)) return()
    item <- .acard_new(c(st$ids, unlist(lapply(st$cards, function(x) .acard_ids(x$item)))), acard_data(id)$ids, st$tpl)
    acard_draft(acard_new_cid(), list(report = id, was = NA_character_, item = item, from = item))
    tpl_ver(tpl_ver() + 1L)
  })
  # (another study, every change discarded: no draft of it is left)
  # (a save makes the study's object anew: its folder is the same)
  acard_study <- .changed_only(function() rv$study$path)
  shiny::observeEvent(acard_study(), acard_drop(), ignoreInit = TRUE)
  shiny::observeEvent(rv$discard_ver, acard_drop(), ignoreInit = TRUE)

  # A card's inputs and messages, once a card
  acard_obs <- new.env()
  acard_observe <- function(st) {
    for (cid in unlist(lapply(st$cards, `[[`, "cid"))) {
      if (exists(cid, envir = acard_obs, inherits = FALSE)) next
      assign(cid, TRUE, envir = acard_obs)
      local({
        cid <- cid
        # (what is said of the card: its draft's)
        said <- shiny::reactive({
          d <- acard_drafts()[[cid]]
          if (is.null(d)) return(NULL)
          tpl_ver()
          shiny::isolate({
            st <- acard_state(current())
            card <- if (!is.null(st)) Find(function(x) identical(x$cid, cid), st$cards)
            if (!is.null(card)) c(acard_checked(st, card), list(new = card$new))
          })
        })
        output[[paste0(cid, "__state")]] <- shiny::renderUI({
          s <- said()
          if (is.null(s)) return(NULL)
          need <- vapply(s$missing, function(k) .label_text(.def_label(.arg_def(st$defs, k)), lang) %||% k, "")
          shiny::div(class = "alert alert-warning py-1 px-2 small mb-2", paste(c(
            if (s$new) t("Not in the report yet.") else t("This change is not in the report yet: the report keeps the analysis as it was."),
            if (length(need)) sprintf(t("Still to fill in: %s."), paste(need, collapse = ", ")),
            if (length(s$wrong)) t("See the fields marked below.")), collapse = if (identical(lang, "ja")) "" else " "))
        })
        for (k in st$defs$name) local({
          k <- k
          f <- paste0(cid, "__", k)
          out <- paste0(cid, "__say__", k)
          output[[out]] <- shiny::renderUI({
            w <- said()$wrong[[k]]
            if (length(w)) shiny::div(class = "small text-danger rp-an-wrong", role = "alert", w)
          })
          shiny::outputOptions(output, out, suspendWhenHidden = FALSE)
          shiny::observeEvent(list(input[[f]], input[[paste0(f, "__none")]], input[[paste0(f, "__isr")]],
                                   input[[paste0(f, "__r")]]),
                              acard_edit(cid, k), ignoreInit = TRUE, ignoreNULL = FALSE)
        })
        shiny::outputOptions(output, paste0(cid, "__state"), suspendWhenHidden = FALSE)
        shiny::observeEvent(input[[paste0(cid, "__remove")]], acard_remove(cid), ignoreInit = TRUE)
      })
    }
  }
  .srv_keep(environment())
}
