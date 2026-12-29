# app_server(): col header -- moved from R/app.R as it was.  Run in
# app_server()'s environment (.srv_part()); what it makes is copied back
# there for the parts after it (.srv_keep()).
.srv_col_header <- function() {
  # ---- the column header (Q14): one form a header line, in two parts --
  hdr_ver <- shiny::reactiveVal(0L)
  hid <- function(u, part) bid(sprintf("h%d_%s", u, part))
  # the table's columns: the page's of the preview, when it is made (an edit
  # that changes none of them draws nothing again)
  hdr_page <- shiny::reactiveVal(NULL)
  shiny::observe({
    bform_drawn()
    pv <- tryCatch(preview_now(), error = function(e) NULL)
    if (!length(pv$pages)) return()
    now <- list(id = pv$id, cols = names(pv$pages[[1L]]$data))
    if (identical(now, shiny::isolate(hdr_page()))) return()
    bform$hdr <- shiny::isolate(header_guard(bform$hdr, hdr_now(), hdr_keys()))
    hdr_page(now)
  })
  hdr_keys <- function() shiny::isolate(input[[bid("key")]]) %||% bform$st$key
  hdr_tab <- function(lines) {
    keys <- hdr_keys()
    lev <- stats::setNames(lapply(keys, function(k)
      as.character(shiny::isolate(input[[arms_id(k)]]) %||% key_levels(k))), keys)
    pg <- shiny::isolate(hdr_page())
    used <- unlist(lapply(lines, function(l) lapply(l$cells, `[[`, "at")))
    header_columns(lev, if (identical(pg$id, bform$id)) pg$cols,
                   Filter(function(x) is.null(.header_kv(x, keys)), unique(used)))
  }
  hdr_num <- function() bform$uid <- (bform$uid %||% 0L) + 1L
  hdr_uid <- function(lines) header_number(lines, hdr_tab(lines), hdr_num)
  # the lines as the inputs have them now
  hdr_now <- function() {
    lines <- bform$hdr
    if (is.null(lines)) return(NULL)
    header_inputs(lines, hdr_tab(lines), function(x) input[[bid(x)]])
  }
  shiny::observe(builder_guard({
    hdr_ver()
    n <- bform$n
    output[[paste0("b", n, "_hdr_ui")]] <- shiny::renderUI({
      lines <- bform$hdr
      keys <- shiny::isolate(input[[bid("key")]]) %||% bform$st$key
      hp <- .header_preset_choices(length(bform$meta$hierarchy) > 0L,
                                   .key_label(bform$meta, keys[1L]))
      head <- shiny::div(
        class = "d-flex flex-wrap gap-2 align-items-end mb-2",
        shiny::h6(class = "me-auto mb-0", t("Column header")),
        # the two together, so a narrow form wraps them as one
        shiny::div(
          class = "d-flex flex-wrap gap-1",
          .btn(bid("hdr_load"), t("Load a standard column header..."),
               class = "btn-sm btn-outline-primary"),
          .btn(bid("hdr_add"), t("Add a line above"), class = "btn-sm btn-outline-primary")))
      tab <- hdr_tab(lines)
      lays <- lapply(lines, header_layout, tab)
      if (is.null(lines) || any(vapply(lays, is.null, NA))) {
        return(shiny::tagList(head, shiny::div(
          class = "small text-muted",
          t("This report's column header is more than the form shows (columns by position, one cell over columns apart): edit it as R on this card (plan_col_header())."))))
      }
      grid <- header_grid_ui(lines, tab, bid, bform$hdr_sel, t, blur = TRUE,
                             needs = header_line_needs(length(lines), header_names(lines, keys)))
      shiny::tagList(
        head,
        shiny::div(class = "rp-hgrid-wrap", grid),
        shiny::uiOutput(bid("hdr_tok")),
        if (header_uses_n(lines)) shiny::div(
          class = "rp-hdr-box",
          shiny::div(class = "rp-hdr-box-title",
                     builder_label("What the header's {n} counts", "values", "arg", lang)),
          shiny::uiOutput(bid("hdr_n_ui"))),
        shiny::tags$script(shiny::HTML(.header_js)))
    })
  }))
  # under a line with {tokens}: what each value column prints, as the preview
  # has it (drawn on its own, as the chips)
  # (the outputs of the lines shown now; another report's go, as
  # R/srv_header_arg.R's)
  hdr_say <- character()
  shiny::observe(builder_guard({
    hdr_ver()
    hdr_page()
    now <- vapply(bform$hdr, function(l) hid(l$uid, "say"), "")
    for (nm in setdiff(hdr_say, now)) output[[nm]] <- NULL
    hdr_say <<- as.character(now)
    lapply(bform$hdr, function(l) {
      output[[hid(l$uid, "say")]] <- shiny::renderUI({
        pv <- tryCatch(preview_now(), error = function(e) NULL)
        lines <- shiny::isolate(hdr_now())
        i <- match(l$uid, vapply(lines, `[[`, 1L, "uid"))
        hd <- if (length(pv$pages) && identical(pv$id, bform$id)) pv$pages[[1L]]$col_header
        if (is.na(i) || length(hd) != length(lines) ||
            !any(grepl("{", unlist(lapply(lines[[i]]$cells, `[[`, "text")), fixed = TRUE))) return(NULL)
        tab <- hdr_tab(lines)
        header_printed(hd[[i]], tab)
      })
      # (empty until drawn: hidden, it would never be asked for)
      shiny::outputOptions(output, hid(l$uid, "say"), suspendWhenHidden = FALSE)
    })
  }))
  # the insert chips, with what each token holds in the preview (drawn on
  # their own: the lines' fields are not drawn again while one types)
  shiny::observe(builder_guard({
    hdr_ver()
    n <- bform$n
    output[[paste0("b", n, "_hdr_tok")]] <- shiny::renderUI({
      keys <- input[[bid("key")]] %||% bform$st$key
      toks <- header_token_choices(keys, input[[bid("hdr_n")]] %||% bform$hdr_n)
      pv <- tryCatch(preview_now(), error = function(e) NULL)
      toks <- header_token_labels(toks, attr(pv$pages, "header_tokens"))
      header_chips_ui(toks, t)
    })
    # what {n} counts: the populations the ARD states (the preview's), each
    # with its values; the choice kept while the preview is made again
    output[[paste0("b", n, "_hdr_n_ui")]] <- shiny::renderUI({
      keys <- input[[bid("key")]] %||% bform$st$key
      pv <- tryCatch(preview_now(), error = function(e) NULL)
      cur <- shiny::isolate(input[[bid("hdr_n")]])
      now <- if (is.null(cur)) bform$hdr_n else if (nzchar(cur)) cur else NA_character_
      ch <- col_header_values_choices(attr(pv$pages, "n_candidates"), keys, now, tr = t)
      shiny::tagList(
        shiny::radioButtons(bid("hdr_n"), NULL, choiceNames = unname(as.list(names(ch$choices))),
                            choiceValues = unname(as.list(ch$choices)),
                            selected = ch$selected %||% character(0)),
        if (!is.null(ch$warn)) shiny::div(class = "alert alert-warning py-1 px-2 my-1 small", ch$warn),
        if (!is.null(ch$note)) shiny::div(class = "small text-muted", ch$note))
    })
  }))
  # moving, removing, adding a line; a preset into the lines
  shiny::observeEvent({
    bform_drawn()
    input[[bid("hdr_act")]]
  }, {
    lines <- header_guard(bform$hdr, hdr_now(), hdr_keys())
    r <- header_act(lines, input[[bid("hdr_act")]], hdr_tab(lines), hdr_num)
    shiny::req(!is.null(r))
    # (the line of a column variable stays: said, and drawn as it was)
    lost <- header_lost(lines, r$lines, hdr_keys())
    if (length(lost)) {
      notify(sprintf(t("%s needs a line of its own in the header: not changed."), paste(lost, collapse = ", ")), "warning")
      r <- list(lines = lines, sel = bform$hdr_sel)
    }
    if (length(r$left)) notify(header_left_say(r$left, t))
    bform$hdr <- r$lines
    bform$hdr_sel <- r$sel
    hdr_ver(hdr_ver() + 1L)
  })
  shiny::observeEvent({
    bform_drawn()
    input[[bid("hdr_add")]]
  }, {
    lines <- hdr_now() %||% list()
    bform$hdr <- hdr_uid(c(list(header_new_line(lines, hdr_tab(lines), hdr_keys()[1L])), lines))
    hdr_ver(hdr_ver() + 1L)
  })
  shiny::observeEvent({
    bform_drawn()
    input[[bid("hdr_load")]]
  }, {
    keys <- input[[bid("key")]] %||% bform$st$key
    hp <- .header_preset_choices(length(bform$meta$hierarchy) > 0L,
                                 .key_label(bform$meta, keys[1L]))
    shiny::showModal(shiny::modalDialog(
      title = t("Load a standard column header"),
      shiny::p(class = "small text-muted",
               t("The lines of the column header become the chosen one's; what they say now is replaced.")),
      shiny::radioButtons(
        bid("hdr_preset"), NULL, selected = character(0),
        choiceNames = lapply(seq_along(hp), function(k) shiny::span(
          names(hp)[k],
          shiny::span(class = "rp-hdr-preset-sample", header_preset_sample(header_presets()[[hp[[k]]]])))),
        choiceValues = unname(as.list(hp))),
      footer = shiny::tagList(
        .btn(bid("hdr_preset_no"), t("Cancel"), class = "btn-secondary"),
        .btn(bid("hdr_preset_ok"), t("Replace"), class = "btn-primary"))))
  })
  shiny::observeEvent({
    bform_drawn()
    input[[bid("hdr_preset_no")]]
  }, {
    shiny::removeModal()
  })
  shiny::observeEvent(input[[bid("hdr_preset_ok")]], {
    pr <- input[[bid("hdr_preset")]]
    if (!(length(pr) == 1L && nzchar(pr))) {
      dlg_require(stats::setNames(t("Load a standard column header"), bid("hdr_preset")))
    }
  })
  shiny::observeEvent({
    bform_drawn()
    input[[bid("hdr_preset_ok")]]
  }, {
    pr <- input[[bid("hdr_preset")]]
    shiny::req(length(pr) == 1L, nzchar(pr), pr %in% names(header_presets()))
    shiny::removeModal()
    keys <- input[[bid("key")]] %||% bform$st$key
    new <- header_read(header_presets()[[pr]], keys)
    lost <- header_lost(bform$hdr, new, keys)
    if (length(lost)) {
      notify(sprintf(t("%s needs a line of its own in the header: not changed."), paste(lost, collapse = ", ")), "warning")
      return()
    }
    bform$hdr <- hdr_uid(new)
    hdr_ver(hdr_ver() + 1L)
    # named as the list showed it (the key's name for "Arm")
    hp <- .header_preset_choices(length(bform$meta$hierarchy) > 0L,
                                 .key_label(bform$meta, keys[1L]))
    shown <- names(hp)[match(pr, hp)]
    notify(sprintf(t("The header is the preset %s now."), if (is.na(shown)) pr else shown))
  })
  # (a text typed over that took a column variable's line away: not written
  # (header_guard()), said once, and drawn as it was)
  hdr_refused <- NULL
  shiny::observe(builder_guard({
    bform_drawn()
    l <- hdr_now()
    lost <- if (length(l)) header_lost(bform$hdr, l, hdr_keys())
    if (!length(lost)) {
      hdr_refused <<- NULL
      return()
    }
    now <- header_write(l)
    if (identical(now, hdr_refused)) return()
    hdr_refused <<- now
    notify(sprintf(t("%s needs a line of its own in the header: not changed."), paste(lost, collapse = ", ")), "warning")
    bform$hdr <- shiny::isolate(hdr_uid(header_guard(bform$hdr, l, hdr_keys())))
    shiny::isolate(hdr_ver(hdr_ver() + 1L))
  }))
  bstate <- shiny::reactive(builder_guard({
    bform_drawn()
    shiny::req(builder_case() %in% c("ok", "hierarchy"),
               identical(bform$id, bcur()))
    st <- bform$st
    get <- function(x) input[[bid(x)]]
    hier <- length(st$hierarchy) > 0L
    # (the block's order: plan_levels()' card's, while it is there)
    vars <- if (hier) st$variables$variable else get("vars") %||% st$variables$variable
    # the column variables in the order dragged (outermost first)
    ks <- get("key")
    # (a template report has no table_plan() card: its columns as read)
    if (is.null(ks) && isTRUE(bform$tpl)) ks <- st$key
    shiny::req(length(ks) > 0L, setequal(vars, st$variables$variable))
    arms <- stats::setNames(lapply(ks, function(k)
      input[[arms_id(k)]] %||% key_levels(k)), ks)
    v <- st$variables[match(vars, st$variables$variable), , drop = FALSE]
    idx <- match(vars, st$variables$variable)
    v$label <- vapply(seq_along(vars), function(k) {
      l <- get(paste0("lab", idx[k]))
      if (is.null(l)) as.character(v$label[k]) else if (nzchar(trimws(l))) l else
        NA_character_
    }, "")
    lev <- stats::setNames(lapply(seq_along(vars), function(k)
      get(paste0("lv", idx[k])) %||% st$levels[[vars[k]]]), vars)
    v$under <- vapply(seq_along(vars), function(k) {
      u <- get(paste0("under", idx[k]))
      if (is.null(u)) as.character(v$under[k] %||% NA_character_) else
        if (nzchar(u)) u else NA_character_
    }, "")
    num <- function(x, d) {
      x <- suppressWarnings(as.numeric(get(x)))
      if (length(x) != 1L || is.na(x)) d else max(0, round(x))
    }
    rows <- get("rows") %||% st$rows
    tpl <- builder_templates(list(templates = c(as.list(st$templates),
                                                bform$own_tpl %||% list()),
                                  rows = st$rows))
    value <- get("value") %||% st$value
    used <- unique(unlist(lapply(tpl[intersect(rows, names(tpl))], .template_stats)))
    digits <- st$digits[intersect(names(st$digits), used)]
    # (a statistic the table has no decimals of shows the study's rule, or
    # 1 (output_digits_ui()): that number, sent back as drawn, is no value
    # of the table's own -- written, the study would change unasked)
    rule <- .report_digits(shiny::isolate(rv$p), bform$id)
    for (k in used) {
      dv <- suppressWarnings(as.numeric(get(paste0("dg_", k))))
      if (length(dv) != 1L || is.na(dv)) next
      dv <- as.integer(max(0, round(dv)))
      if (!k %in% names(digits) && identical(dv, as.integer(.or_na(unname(rule[k]), 1L)))) next
      digits[[k]] <- dv
    }
    digits <- digits[intersect(used, names(digits))]
    if (identical(digits, st$digits[names(digits)]) &&
        setequal(names(digits), names(st$digits))) digits <- st$digits
    exc_ver()
    list(key = ks, arms = arms, variables = v, levels = lev,
         rows = rows,
         templates = tpl[intersect(rows, names(tpl))],
         value = value, digits = digits,
         exceptions = bform$exc %||% st$exceptions,
         cat_format = get("cat") %||% st$cat_format,
         cat_own = {
           # read only while chosen: the field is filled in advance
           o <- if (identical(get("cat"), "own")) get("cat_own")
           if (is.null(o)) st$cat_own %||% NA_character_ else
             if (nzchar(trimws(o))) trimws(o) else NA_character_
         },
         pct_decimals = num("pct", st$pct_decimals),
         header = {
           hdr_ver()
           l <- hdr_now()
           if (is.null(l)) "keep" else header_write(header_guard(bform$hdr, l, ks))
         },
         col_header_values = if (!is.null(get("hdr_n"))) {
           v <- get("hdr_n")
           if (nzchar(v)) v else NA_character_
         },
         auto_levels = st$auto_levels,
         hierarchy = st$hierarchy,
         row_keys = if (hier) {
           rk <- get("layers")
           # the hierarchy's levels are fixed (the page refuses to remove
           # them): its groups outermost, then its levels in their order
           if (is.null(rk) || !length(rk) || !all(st$hierarchy %in% rk)) st$row_keys else
             c(setdiff(rk, st$hierarchy), st$hierarchy)
         },
         row_choices = st$row_choices,
         # a summary table's row layers in their order (a hierarchy's are
         # its row keys); the block of variables among them, or not
         layers = {
           ly <- get("layers")
           if (hier || is.null(ly) || !length(ly)) st$layers else unique(as.character(ly))
         },
         layer_choices = st$layer_choices,
         # ... and its rows' text (.label, a key, "NA" none)
         row_label = {
           rl <- if (!hier) get("rowlabel")
           if (is.null(rl) || !nzchar(rl)) st$row_label else if (identical(rl, "NA")) NA_character_ else rl
         },
         row_pages = if (hier) {
           pg <- get("rowpages")
           if (is.null(pg)) st$row_pages else isTRUE(pg)
         },
         sort = if (hier) {
           if (identical(st$sort, "own")) "own" else {
             # (another key: its text, "=" before it; none yet, the order
             # as it was)
             lv <- vapply(seq_along(st$row_keys), function(i) {
               k <- get(paste0("sort", i)) %||% st$sort[i]
               if (!identical(k, "=")) return(k)
               own <- trimws(get(paste0("sort_own", i)) %||% "")
               if (nzchar(own)) paste0("=", own) else st$sort[i]
             }, "")
             attr(lv, "nocol") <- attr(st$sort, "nocol")
             # (levels(<key>) first: on the levels checked; none, no
             # attribute -- as the sheets' order read back)
             was_first <- attr(st$sort, "first") %||% logical(length(lv))
             first <- vapply(seq_along(lv), function(i)
               isTRUE(get(paste0("sort_first", i)) %||% was_first[i]), NA)
             if (any(first)) attr(lv, "first") <- first
             cc <- get("sort_col")
             attr(lv, "col") <- if (is.null(cc)) attr(st$sort, "col") %||% NA_character_ else
               if (nzchar(cc)) cc else NA_character_
             lv
           }
         })
  }))
  # the keys plan_sort() gets from the order chosen (under its fields)
  output$b_sort_code <- shiny::renderText({
    st <- bstate()
    shiny::req(length(st$hierarchy) > 0L, !identical(st$sort, "own"))
    .hier_sort(st$sort, attr(st$sort, "col") %||% NA_character_,
               hier = st$row_keys %in% st$hierarchy,
               nocol = attr(st$sort, "nocol") %||% character())
  })
  .waiting(session, bstate, ms = 250, drawn = bform_drawn, apply = function(st) {
    id <- bform$id
    # (a hierarchy's rows changed, or its pages: drawn again -- the
    # plan_paginate_group() card's fields say what was written)
    rows_new <- length(st$hierarchy) > 0L &&
      (!identical(st$row_keys, bform$last$row_keys) ||
         (!is.null(bform$last) && !identical(st$row_pages, bform$last$row_pages)))
    # the key chosen as the rows' text is no row layer: taken out of them
    # (as builder_write() writes them)
    lk <- st$row_label
    if (!length(st$hierarchy) && length(lk) == 1L && !is.na(lk) && lk %in% st$layers &&
        length(st$layers) > 1L) {
      st$layers <- setdiff(st$layers, lk)
      shiny::updateSelectizeInput(session, bid("layers"), selected = st$layers)
    }
    # (a template report: the form as first drawn is the template's, not
    # an edit -- only what is changed after it is written)
    if (is.null(bform$last) && !is.null(.tpl_of(rv$p, id %||% ""))) {
      bform$last <- st
      return()
    }
    p2 <- guarded(builder_write(rv$p, id, st, was = bform$last))
    if (isTRUE(getOption("tflplanner.tpl_trace"))) {
      message(sprintf("[form] %s pct %s -> %s, cat %s -> %s, written %s", id,
                      format(bform$last$pct_decimals), format(st$pct_decimals),
                      format(bform$last$cat_format), format(st$cat_format),
                      !is.null(p2) && !identical(p2, rv$p)))
    }
    if (!is.null(p2)) bform$last <- st
    if (!is.null(p2) && isTRUE(rows_new)) {
      rv$p <- p2
      rv$btouched <- TRUE
      rv$bver <- rv$bver + 1L
      return()
    }
    if (!is.null(p2) && !identical(p2, rv$p)) {
      session$sendCustomMessage("builder-updating", TRUE)
      rv$p <- p2
      rv$btouched <- TRUE
      refresh_marks(p2)
    }
  })
  shiny::observe(builder_guard({
    st <- bstate()
    m <- bform$meta
    n <- bform$n
    # the statistics the table prints
    tpl <- .kind_templates(st, shiny::isolate(.rows_for(rv$p, "cells", current() %||% "")$variable))
    miss <- if (!is.null(m) && length(tpl)) .missing_stats(tpl, m$stats) else character()
    # the decimals' fields: drawn again only when the statistics change (a
    # number typed is not drawn over), the variables' own when they change
    rows_now <- input[[paste0("b", n, "_rows")]] %||% st$rows
    tpl_now <- builder_templates(bform$st)
    used_now <- unique(unlist(lapply(tpl_now[intersect(rows_now, names(tpl_now))],
                                     .template_stats)))
    key_now <- paste(n, paste(used_now, collapse = "|"), exc_ver())
    if (!identical(bform$dg_key, key_now)) {
      bform$dg_key <- key_now
      output[[paste0("b", n, "_digits_ui")]] <- shiny::renderUI(
        output_digits_ui(n, bform$st, rows_now))
      output[[paste0("b", n, "_exc_ui")]] <- shiny::renderUI(
        builder_exc_ui(n, bform$st, rows_now))
    }
    output[[paste0("b", n, "_warn")]] <- shiny::renderUI(
      if (length(miss)) shiny::div(
        class = "alert alert-warning py-1 small",
        sprintf(t("The ARD has no %s: those cells stay empty. Add them to the ARD code."),
                paste(miss, collapse = ", "))))
  }))
  # What the report's ARD holds (#343): folded to one line above the
  # right-hand tabs, a small table when opened, the whole normalized ARD on
  # a button (read only then).  From what "read the ARD" saved (meta_of()).
  output$builder_ard_card <- shiny::renderUI({
    id <- current()
    shiny::req(!is.null(id), identical(report_kind(), "table"))
    m <- meta_of(id)
    pb <- sheet_rows(rv$p, "layout", id)$pages_page_by
    pb <- .split_list(pb[!is.na(pb)][1L] %||% NA_character_)
    # Update preview: needed only when the ARD is missing or outdated
    # (its mark), the cards' changes are shown without it
    btn <- shiny::div(class = "d-flex align-items-center gap-1 mb-1 rp-pv-bar",
                      preview_button("b_preview", id, "btn-sm btn-outline-primary py-0"),
                      help_tip(t(.preview_tip)))
    # (a template report's: in its analysis step's result, #1290)
    if (!is.null(.tpl_of(rv$p, id))) return(btn)
    shiny::tagList(btn, .ard_card_ui(ard_card_summary(m, page_by = pb, tr = t), t))
  })
  shiny::observeEvent(input$b_preview, do_preview())
  shiny::observeEvent(input$ard_card_all, {
    id <- current()
    shiny::req(!is.null(id))
    d <- tryCatch(ard_data(rv$study, id), error = function(e) NULL)
    if (is.null(d) || !nrow(d)) {
      notify(t("This report's ARD has not been read yet."))
      return()
    }
    m <- meta_of(id)
    main <- intersect(c(m$by, m$hierarchy, "variable", "variable_level", "context",
                        "stat_name", "stat_fmt", "stat"), names(d))
    show <- function(all) {
      x <- as.data.frame(d)[if (isTRUE(all)) names(d) else main]
      x[] <- lapply(x, function(v) {
        if (is.list(v)) v <- vapply(v, function(z) paste(format(z), collapse = ", "), "")
        if (is.numeric(v)) signif(v, 4) else v
      })
      DT::datatable(x, rownames = FALSE, filter = "top", selection = "none",
                    options = list(pageLength = 25, scrollX = TRUE, dom = "tip"))
    }
    output$ard_card_dt <- DT::renderDT(show(input$ard_card_allcols), server = TRUE)
    shiny::showModal(shiny::modalDialog(
      title = sprintf(t("The normalized ARD: %s (%d rows)"), id, nrow(d)),
      shiny::checkboxInput("ard_card_allcols", sprintf(t("All the columns (%d)"), ncol(d)), FALSE),
      DT::DTOutput("ard_card_dt"),
      size = "xl", easyClose = TRUE, footer = shiny::modalButton(t("Close"))))
  })

  # The table as it will print.  Made again only when what it is made from
  # changes -- the report resolved (a planner with a spec,
  # .preview_spec_output(), #964), else its rows of the table sheets and the
  # study's rounding; its ARD rows -- so going back to a report, or a change
  # elsewhere in the definition, does not make it again (it took about half
  # a second).
  pv_cache <- new.env(parent = emptyenv())
  preview_cached <- function(p, id, d) {
    r <- .preview_spec_output(p, id)
    from <- if (!is.null(r)) list(r, d) else
      list(lapply(p$sheets[table_sheets()], function(s)
        s[is.na(s$output_id) | s$output_id == id, , drop = FALSE]),
        p$study["rounding"], d)
    hit <- pv_cache[[id]]
    if (!is.null(hit) && identical(hit$from, from)) return(hit$pages)
    pages <- if (!is.null(r)) .preview_spec_pages(r, d) else preview_pages(p, id, d)
    pv_cache[[id]] <- list(from = from, pages = pages)
    pages
  }
  # the table's data: its ARD as read, normalized here with
  # normalize_ard()'s arguments as they are now (#428: a change of the
  # overall row, the hierarchy, the stack shows without making the ARD
  # again); a rework of the report's own: the data as it made them
  norm_cache <- new.env(parent = emptyenv())
  rec_cache <- new.env(parent = emptyenv())
  preview_data <- function(p, id) {
    raw <- if (.table_norm_builtin(p, id)) ard_raw(rv$study, id)
    if (is.null(raw)) return(ard_data(rv$study, id))
    its <- Filter(function(i) identical(i$fn, "normalize_ard"), builder_items(p, id))
    key <- list(raw, if (length(its)) its[[1L]]$args)
    hit <- norm_cache[[id]]
    if (!is.null(hit) && identical(hit$key, key)) return(hit$d)
    d <- .preview_normalized(p, id, raw)
    norm_cache[[id]] <- list(key = key, d = d)
    d
  }
  # the last table of each report, with what it was made from: shown while that
  # is so (dimmed while its ARD is outdated); the one of an earlier session is
  # read from its file (R/kept_preview.R)
  last_pv <- new.env(parent = emptyenv())
  pv_from <- shiny::reactive({
    id <- current()
    rv$ard_ver
    rv$p
    shiny::req(id)
    # safe: what cannot be told is made anew, and not kept
    tryCatch(.preview_print(shiny::isolate(current_study()), id), error = function(e) NULL)
  })
  pv_known <- function(id, from) {
    last <- last_pv[[id]]
    if (is.null(from)) return(NULL)
    if (identical(last$from, from)) return(last)
    made <- .preview_kept(rv$study, id, from)
    if (is.null(made$pages)) return(NULL)
    # (where its parts start is not kept: made from the report, at the first look)
    if (isTRUE(attr(made$pages, "part_first"))) {
      p <- rv$p
      attr(made$pages, "part_first") <- .once_made(function() attr(content_pages(p, id), "part_first")())
    }
    last_pv[[id]] <- c(made, list(from = from))
  }
  # A table of records, or one with parts: its content on its records and its
  # ARD (.preview_content_pages()); NULL: neither is there
  content_pages <- function(p, id) {
    key <- .table_dataset_lines(p, id)
    hit <- rec_cache[[id]]
    recs <- if (!is.null(hit) && identical(hit$key, key)) hit$d else {
      r <- .preview_records(p, id, rv$study$path)
      rec_cache[[id]] <- list(key = key, d = r)
      r
    }
    objs <- Filter(Negate(is.null), c(recs, list(ard = ard_raw(rv$study, id))))
    if (length(objs)) .preview_content_pages(p, id, objs)
  }
  # Is the table made when none is known: while it is being looked at -- the
  # page step or the column header's designer is open; or it is on the screen
  # already (made or shown there, or asked for: preview_ask()), and an edit
  # beside it is drawn.  A report opened, or added, makes none
  table_on <- shiny::reactiveVal(NULL)
  shiny::observeEvent(current(), table_on(NULL), ignoreNULL = FALSE, priority = 20000)
  preview_ask <- function(id) table_on(id)
  hdr_open <- function() {
    h <- hda_of(current())
    !is.null(h) && hda_seen(h) && .out_seen(session, paste0(h$iid, "__hdr"))
  }
  on_page <- function() identical(input$step, "page")
  preview_needed <- .changed_only(function() {
    on_page() || hdr_open() ||
      (!is.null(table_on()) && identical(table_on(), current()) && identical(active_page(), "builder") &&
         identical(input$table_right %||% "result", "result"))
  })
  # (no table is asked for at all on the other steps)
  preview_seen <- .changed_only(function() identical(active_page(), "builder") || on_page() || hdr_open())
  # A report just opened: its card is drawn first, and its table, when it is
  # one to make, once that card is on the page (the page step's picture is the
  # table: no wait there)
  pv_wait <- shiny::reactiveVal(NULL)
  shiny::observeEvent(current(), {
    id <- current()
    if (on_page() || !tpl_late()) return()
    pv_wait(id)
    session$onFlushed(function() if (!session$isClosed()) pv_wait(NULL), once = TRUE)
    # (before the preview's debounce, 100, asks for the table)
  }, priority = 101)
  preview <- shiny::reactive({
    id <- current()
    shiny::req(!is.null(id), identical(report_info(rv$p, id)$type, "table"))
    # (what to press: said in this one place)
    none <- list(id = id, none = TRUE, error = t("Update preview draws the table."))
    if (!preview_seen()) return(none)
    rv$ard_ver
    # (a template report with a required value empty: said, not tried)
    miss <- .tpl_missing_report(rv$p, id)
    if (length(miss)) {
      return(list(id = id, error = .tpl_missing_say(miss, t)))
    }
    from <- pv_from()
    known <- pv_known(id, from)
    if (!is.null(known)) return(list(id = id, pages = known$pages, note = known$note))
    # a template report whose ARD is outdated (the badge's idea of it,
    # preview_state()): no new table from the old ARD -- an edit that needs a
    # new ARD would only draw an error; Update preview makes it
    state <- preview_state(id)
    if (!is.null(.tpl_of(rv$p, id)) && identical(state, "outdated")) {
      return(list(id = id, stale = TRUE, pages = last_pv[[id]]$pages))
    }
    if (!preview_needed()) return(none)
    if (identical(pv_wait(), id)) return(list(id = id, card_first = TRUE))
    t0 <- proc.time()[["elapsed"]]
    keep <- function(pages, note = NULL) {
      made <- list(pages = pages, note = note)
      last_pv[[id]] <- c(made, list(from = from))
      # (kept for the next session, behind; not one made from an ARD that is
      # another than the definition's now)
      if (identical(state, "current") || !.report_uses_ard(rv$p, id)) {
        study <- rv$study
        took <- proc.time()[["elapsed"]] - t0
        session$onFlushed(function() .preview_keep(study, id, made, from, took), once = TRUE)
      }
      c(list(id = id), made)
    }
    if (isTRUE(.preview_by_content(rv$p, id))) {
      return(tryCatch({
        pages <- content_pages(rv$p, id)
        if (is.null(pages)) return(none)
        # (a part the table is shown without: said above it)
        keep(pages, .dropped_parts_note(pages, t))
      }, error = function(e) list(id = id, error = .error_text(e, t))))
    }
    d <- tryCatch(preview_data(rv$p, id), error = function(e) e)
    if (inherits(d, "error")) {
      return(list(id = id, error = paste(t("normalize_ard() stopped:"), .error_text(d, t))))
    }
    if (is.null(d)) {
      # (the data step ran and left no data: its error, as the program says it)
      err <- ard_data_error(rv$study, id)
      return(if (is.null(err)) none else list(id = id, error = err))
    }
    tryCatch(keep(preview_cached(rv$p, id, d)),
             error = function(e) list(id = id, error = .error_text(e, t)))
  })
  # (a table drawn stays drawn through the edits beside it)
  shiny::observe({
    # safe: an error is the preview's own, said in its place
    pv <- tryCatch(preview(), error = function(e) NULL)
    if (length(pv$pages) && !isTRUE(pv$stale)) table_on(pv$id)
  })
  # a change typed in the builder: drawn once the typing stops; another
  # report: drawn at once (the waiting is for the typing, and a debounced
  # value would still be the report before)
  preview_d <- shiny::debounce(preview, 100)
  # (still to come in sight: the table of what is there already, till the card
  # is on the page and the debounce is over.  Not one R has yet to make: that
  # is behind, its place says so and the mark goes)
  .in_sight(session, "preview", function() {
    if (!identical(active_page(), "builder")) return(FALSE)
    said <- function(x) tryCatch(x(), error = identity)
    pv <- said(preview)
    isTRUE(pv$card_first) || !identical(pv, said(preview_d))
  })
  preview_now <- shiny::reactive({
    id <- current()
    pv <- preview_d()
    if (!identical(pv$id, id) || isTRUE(pv$card_first)) pv <- preview()
    pv
  })
  # the page step's picture reads it here: a table made again with nothing
  # changed (a title typed: the table comes 0.1 s after it) does not draw the
  # picture a second time.  Kept while the page step is open only: elsewhere
  # nothing asks for it
  page_table <- shiny::reactiveVal(NULL)
  shiny::observe({
    page_table(if (on_page()) tryCatch(preview_now(), error = function(e) NULL))
  }, priority = 1)
  # the first page as the report's rows and the study defaults make it:
  # header, titles, the body's start, footnotes, footer
  shiny::observeEvent(input$page_full, {
    shiny::showModal(shiny::modalDialog(
      title = t("First page (sample)"), size = "xl", easyClose = TRUE,
      shiny::div(class = "rp-full rp-page-full", shiny::uiOutput("page_sample_full")),
      footer = shiny::modalButton(t("Close"))))
  })
  output$page_sample_full <- shiny::renderUI(page_sample_ui())
  # SPEC (read only): this report's own rows of the page's sheets, as they
  # are written to the report workbook; the study defaults fill the rest
  output$page_spec_view <- shiny::renderUI({
    id <- current()
    if (is.null(id)) return(NULL)
    rv$ver
    p <- rv$p
    sheet_table <- function(sh) {
      d <- sheet_rows(p, sh, id)
      d$output_id <- NULL
      d <- d[, vapply(d, function(v) any(!is.na(v) & nzchar(as.character(v))), NA), drop = FALSE]
      if (!nrow(d) || !ncol(d)) return(NULL)
      shiny::tagList(
        shiny::h6(class = "mt-2 mb-1", sh),
        shiny::tags$table(
          class = "table table-sm small mb-1",
          shiny::tags$thead(shiny::tags$tr(lapply(names(d), shiny::tags$th))),
          shiny::tags$tbody(lapply(seq_len(nrow(d)), function(i) shiny::tags$tr(
            lapply(d[i, ], function(v) shiny::tags$td(if (is.na(v)) "" else as.character(v))))))))
    }
    # the YAML spec: the report file's page: as it is written (#438)
    rel <- p$spec$where[[id]]
    lines <- if (!is.null(rel)) p$spec$text[[rel]]
    if (length(lines)) {
      at <- which(lines == "page:")
      pg <- if (length(at)) {
        top <- which(grepl("^[A-Za-z_]+:", lines) & seq_along(lines) > at[1L])
        lines[at[1L]:(if (length(top)) top[1L] - 1L else length(lines))]
      }
      return(shiny::tagList(
        shiny::div(class = "small text-muted mb-1", shiny::code(rel), " ",
                   help_tip(t("The report's own page: in its YAML file (edit it on the left). The page configuration it picks (style:, else the study's) fills what it leaves out."))),
        if (length(pg)) shiny::tags$pre(class = "small", paste(pg, collapse = "\n")) else
          shiny::p(class = "small text-muted", t("No rows of its own: the study standard makes its page."))))
    }
    out <- Filter(Negate(is.null), lapply(report_sheets(), sheet_table))
    shiny::tagList(
      shiny::p(class = "small text-muted mb-1",
               sprintf(t("%s's own rows, saved in %s (edit them on the left). Study standard fills what they leave out."),
                       id, file.path(tflspec::.study_path("outputs"), paste0(id, ".yml")))),
      if (length(out)) out else
        shiny::p(class = "small text-muted", t("No rows of its own: the study standard makes its page.")))
  })
  output$page_sample <- shiny::renderUI(page_sample_ui())
  page_sample_ui <- function() {
    id <- current()
    if (is.null(id)) {
      return(shiny::p(class = "small text-muted",
                      t("Choose a report above, or in the list on the left (> opens it).")))
    }
    rv$ver
    p <- rv$p
    info <- report_info(p, id)
    # a page value the report's program would stop on: said in place of the
    # sample, which would look as if it were made with it
    bad <- .pgs_problems(.pgs_spec(p), id, info$type, pg_typed_of(id))
    if (length(bad)) {
      return(shiny::div(
        class = "alert alert-danger py-2 small",
        shiny::strong(t("The page cannot be made from: ")),
        paste(vapply(bad, function(x) paste0(t(x$field$label), " (", x$field$arg, ")"), ""),
              collapse = ", ")))
    }
    body <- if (identical(info$type, "table")) {
      pv <- page_table()
      if (!on_page() || !identical(pv$id, id)) pv <- tryCatch(preview_now(), error = function(e) NULL)
      last <- if (!is.null(pv$pages)) preview_html(pv$pages[1L], max_pages = 1L)
      if (isTRUE(pv$stale)) {
        shiny::tagList(.stale_ui(last, t),
                       if (is.null(last)) shiny::div(class = "text-muted small", t("(the table)")))
      } else last %||% shiny::div(class = "text-muted small", pv$error %||% t("(the table)"))
    } else if (identical(info$type, "figure")) {
      page_sample_figure(p, id)
    } else {
      shiny::div(class = "text-muted small text-center py-4", sprintf(t("(the listing: see step %s)"), .step_no("content")))
    }
    .pgs_keep_layers(.page_sample_html(p, id, rv$meta$study_id %||% "", body,
                                       program = info$program, root = rv$study$path))
  }
  .srv_keep(environment())
}
