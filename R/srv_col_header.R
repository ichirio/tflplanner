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
    bform$hdr <- shiny::isolate(hdr_now())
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
  # every line and every cell gets a number of its own once, kept when they
  # move; a cell over columns the table has no longer goes
  hdr_uid <- function(lines) {
    if (is.null(lines)) return(NULL)
    tab <- hdr_tab(lines)
    num <- function() bform$uid <- (bform$uid %||% 0L) + 1L
    for (i in seq_along(lines)) {
      if (is.null(lines[[i]]$uid)) lines[[i]]$uid <- num()
      gone <- attr(header_layout(lines[[i]], tab), "gone")
      if (length(gone)) lines[[i]]$cells <- lines[[i]]$cells[-gone]
      for (k in seq_along(lines[[i]]$cells)) {
        if (is.null(lines[[i]]$cells[[k]]$uid)) lines[[i]]$cells[[k]]$uid <- num()
      }
    }
    lines
  }
  # a cell's fields: by its own number; a place with no cell yet, by its line's
  # and the column it starts at
  hdr_field <- function(l, x) {
    if (is.na(x$k)) sprintf("%d_%d", l$uid, x$from) else as.character(l$cells[[x$k]]$uid)
  }
  hcid <- function(field, part) bid(sprintf("h%s_%s", field, part))
  # the lines as the inputs have them now
  hdr_now <- function() {
    lines <- bform$hdr
    if (is.null(lines)) return(NULL)
    tab <- hdr_tab(lines)
    for (i in seq_along(lines)) {
      l <- lines[[i]]
      for (x in header_layout(l, tab)) {
        fd <- hdr_field(l, x)
        cell <- if (is.na(x$k)) .header_cell(x$at) else l$cells[[x$k]]
        for (part in c("text", "align")) {
          v <- input[[hcid(fd, part)]]
          if (!is.null(v)) cell[[part]] <- v
        }
        b <- input[[hcid(fd, "bold")]]
        if (!is.null(b)) cell$bold <- if (isTRUE(b)) "TRUE" else NA_character_
        u <- input[[hcid(fd, "ul")]]
        # (a line of another kind the header has stays that kind)
        if (!is.null(u) && isTRUE(u) != .hdr_ul(cell)) {
          cell$border_bottom <- if (isTRUE(u)) "single" else NA_character_
        }
        if (!is.na(x$k)) l$cells[[x$k]] <- cell else
          if (!all(vapply(cell[c("text", .header_style)], .no_text, NA))) l$cells <- c(l$cells, list(cell))
      }
      lines[[i]] <- l
    }
    lines
  }
  .hdr_ul <- function(cell) !.no_text(cell$border_bottom) && cell$border_bottom != "none"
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
      act <- function(i, what, label, j = 0L, title = NULL) shiny::tags$button(
        type = "button", class = "btn btn-sm btn-link py-0 px-1", label, title = title,
        onclick = sprintf("Shiny.setInputValue('%s', {i: %d, act: '%s', j: %d, t: Date.now()}, {priority: 'event'})",
                          bid("hdr_act"), i, what, j))
      span <- function(k) sprintf("grid-column: span %d;", k)
      modes <- c(stats::setNames("each", t("the same on each column")),
                 stats::setNames(paste0("key:", keys), sprintf(t("one cell per value of %s"), keys)),
                 stats::setNames(c("all", "cells", "none"),
                                 c(t("one cell over them all"), t("cell by cell (merge with \u21e5)"),
                                   t("nothing"))))
      # a cell: its field, what it is over, joined with the next and split
      cell_ui <- function(i, p) {
        l <- lines[[i]]
        x <- lays[[i]][[p]]
        cell <- if (is.na(x$k)) .header_cell(x$at) else l$cells[[x$k]]
        fd <- hdr_field(l, x)
        on <- if (identical(cell$uid, bform$hdr_sel)) " rp-on" else ""
        # (a text area: a cell's text may have line breaks, which a one-line
        # field drops, and the header read back would differ from the sheet's)
        shiny::div(
          style = span(x$to - x$from + 1L), class = paste0("rp-hdr-cell", on), `data-cell` = fd,
          shiny::textAreaInput(hcid(fd, "text"), NULL, if (.no_text(cell$text)) "" else cell$text,
                               width = "100%", rows = 1,
                               placeholder = if (all(x$at %in% .header_other(tab))) t("e.g. Characteristic")),
          shiny::div(
            class = "rp-hdr-cell-tools",
            shiny::span(class = "rp-hdr-cap me-auto", if (identical(cell$at, ".values"))
              names(modes)[match(if (is.na(cell$span)) "all" else if (cell$span == "each") "each" else
                paste0("key:", cell$span), modes)]),
            if (length(cell$at) > 1L) act(i, "split", "\u00d7", p, t("One cell a column again")),
            if (p < length(lays[[i]])) act(i, "join", "\u21e5", p, t("One cell with the next column"))))
      }
      # the style of a cell, under its line while it is the one clicked
      style_ui <- function(i, p) {
        l <- lines[[i]]
        x <- lays[[i]][[p]]
        cell <- if (is.na(x$k)) .header_cell(x$at) else l$cells[[x$k]]
        fd <- hdr_field(l, x)
        over <- vapply(x$at, function(a) if (a == ".values") t("the value columns") else sub("^.* = ", "", a), "")
        shiny::div(
          class = paste0("rp-hdr-style", if (identical(cell$uid, bform$hdr_sel)) " rp-on"), `data-cell` = fd,
          shiny::strong(t("This cell")), shiny::span(class = "text-muted", paste(over, collapse = " + ")),
          shiny::span(t("Align")),
          shiny::selectInput(hcid(fd, "align"), NULL, width = "9rem", selectize = FALSE,
                             stats::setNames(c("", "left", "center", "right"),
                                             c(t("default (center)"), t("left"), t("center"), t("right"))),
                             selected = if (.no_text(cell$align)) "" else cell$align),
          shiny::checkboxInput(hcid(fd, "bold"), t("bold"), isTRUE(as.logical(cell$bold))),
          shiny::checkboxInput(hcid(fd, "ul"), t("underline"), .hdr_ul(cell)))
      }
      header_line <- function(i) {
        l <- lines[[i]]
        mode <- header_mode(l, tab)
        val <- Filter(function(x) ".values" %in% x$at, l$cells)
        if (mode == "key") mode <- paste0("key:", val[[1L]]$span)
        tools <- shiny::div(
          class = "rp-hdr-tools",
          shiny::strong(sprintf(t("Line %d"), i)),
          shiny::span(t("the value columns")),
          shiny::tags$select(
            class = "form-select form-select-sm", style = "width: auto;",
            onchange = sprintf("Shiny.setInputValue('%s', {i: %d, act: 'mode', v: this.value, t: Date.now()}, {priority: 'event'})",
                               bid("hdr_act"), i),
            lapply(seq_along(modes), function(k) shiny::tags$option(
              value = modes[[k]], selected = if (identical(modes[[k]], mode)) NA,
              names(modes)[k]))),
          shiny::span(class = "ms-auto",
                      act(i, "up", "\u2191"), act(i, "down", "\u2193"), act(i, "del", "\u00d7")))
        ps <- seq_along(lays[[i]])
        # (no cell over the value columns: one mark, not a field each)
        bare <- if (mode == "none") vapply(ps, function(p)
          is.na(lays[[i]][[p]]$k) && all(tab$value[lays[[i]][[p]]$from:lays[[i]][[p]]$to]), NA) else
          rep(FALSE, length(ps))
        cells <- lapply(ps, function(p) {
          if (!bare[p]) return(cell_ui(i, p))
          if (p == which(bare)[1L]) shiny::div(style = span(sum(tab$value)), class = "rp-hdr-none", "\u2014")
        })
        c(list(tools), cells, list(shiny::uiOutput(hid(l$uid, "say"), class = "rp-hdr-say")),
          lapply(ps[!bare], function(p) style_ui(i, p)))
      }
      # the columns' names, as the table on the right has them: a row for each
      # column variable, the values of an outer one over the inner one's
      heads <- lapply(if (length(.header_keys(tab))) .header_keys(tab) else "name", function(k) {
        deep <- .header_keys(tab)[seq_len(match(k, .header_keys(tab), 1L))]
        v <- ifelse(tab$value, if (k == "name") t("the value columns") else tab[[k]],
                    if (k %in% c(utils::tail(.header_keys(tab), 1L), "name")) tab$name else "")
        path <- if (length(.header_keys(tab))) do.call(paste, c(unname(as.list(tab[deep])), sep = "\r")) else v
        run <- rle(ifelse(tab$value & k != utils::tail(c("", .header_keys(tab)), 1L), path, seq_along(v)))$lengths
        at <- cumsum(c(1L, run))[seq_along(run)]
        lapply(seq_along(run), function(j) shiny::div(
          class = paste0("rp-hcol", if (run[j] > 1L) " rp-hcol-over"), style = span(run[j]), v[at[j]]))
      })
      grid <- shiny::div(
        class = "rp-b-hdr rp-hgrid",
        style = paste0("grid-template-columns: ", paste(ifelse(
          tab$value, "minmax(4.5rem, 1fr)", "minmax(7rem, 1.3fr)"), collapse = " "), ";"),
        heads,
        unlist(lapply(seq_along(lines), header_line), recursive = FALSE))
      shiny::tagList(
        head,
        shiny::div(class = "rp-hgrid-wrap", grid),
        shiny::uiOutput(bid("hdr_tok")),
        if (header_uses_n(lines)) shiny::div(
          class = "rp-hdr-box",
          shiny::div(class = "rp-hdr-box-title",
                     builder_label("What the header's {n} counts", "values", "arg", lang)),
          shiny::uiOutput(bid("hdr_n_ui"))),
        shiny::tags$script(shiny::HTML(paste0(
          "if (!window.tflHdrInsert) {",
          " document.addEventListener('focusin', function(e) {",
          "  if (e.target.closest && e.target.closest('.rp-b-hdr') &&",
          "      /^(TEXTAREA|INPUT)$/.test(e.target.tagName) && e.target.type !== 'radio' &&",
          "      e.target.type !== 'checkbox') {",
          "   if (window.tflHdrField) window.tflHdrField.classList.remove('border-primary');",
          "   window.tflHdrField = e.target; e.target.classList.add('border-primary');",
          "   var c = e.target.closest('[data-cell]'); if (!c) return;",
          "   $(e.target).closest('.rp-b-hdr').find('[data-cell]').each(function() {",
          "    $(this).toggleClass('rp-on', this.getAttribute('data-cell') === c.getAttribute('data-cell')); }); } });",
          " window.tflHdrInsert = function(tk) {",
          "  var f = window.tflHdrField; if (!f) return;",
          "  var a = f.selectionStart || 0, b = f.selectionEnd || 0;",
          "  f.value = f.value.slice(0, a) + tk + f.value.slice(b);",
          "  f.focus(); f.selectionStart = f.selectionEnd = a + tk.length;",
          "  $(f).trigger('change'); f.dispatchEvent(new Event('input', {bubbles: true})); };",
          "}"))))
    })
  }))
  # under a line with {tokens}: what each value column prints, as the preview
  # has it (drawn on its own, as the chips)
  shiny::observe(builder_guard({
    hdr_ver()
    hdr_page()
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
      chip <- function(k) shiny::tags$button(
        type = "button", class = "btn btn-sm btn-outline-secondary py-0 me-1 mb-1",
        names(toks)[k], onclick = sprintf("tflHdrInsert('%s')", toks[[k]]))
      shiny::div(class = "rp-hdr-box",
                 shiny::div(class = "rp-hdr-box-title", t("Insert (into the field last clicked)")),
                 shiny::div(class = "small", lapply(seq_along(toks), chip)))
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
    a <- input[[bid("hdr_act")]]
    lines <- hdr_now()
    i <- as.integer(a$i)
    shiny::req(!is.null(lines), i >= 1L, i <= length(lines))
    j <- switch(a$act, up = i - 1L, down = i + 1L, NA_integer_)
    l <- lines[[i]]
    tab <- hdr_tab(lines)
    p <- as.integer(a$j)
    if (identical(a$act, "del")) {
      lines <- lines[-i]
    } else if (identical(a$act, "mode")) {
      to <- strsplit(a$v, ":", fixed = TRUE)[[1L]]
      lines[[i]] <- header_set_mode(l, to[1L], paste(to[-1L], collapse = ":"), tab)
    } else if (identical(a$act, "join")) {
      lines[[i]] <- header_join(l, p, tab)
    } else if (identical(a$act, "split")) {
      lines[[i]] <- header_split(l, p, tab)
    } else if (!is.na(j) && j >= 1L && j <= length(lines)) {
      lines[c(i, j)] <- lines[c(j, i)]
    }
    bform$hdr <- hdr_uid(lines)
    # (the cell just joined or split stays the one whose style is shown)
    if (a$act %in% c("join", "split")) {
      x <- header_layout(bform$hdr[[i]], hdr_tab(bform$hdr))[[p]]
      bform$hdr_sel <- if (!is.na(x$k)) bform$hdr[[i]]$cells[[x$k]]$uid
    }
    hdr_ver(hdr_ver() + 1L)
  })
  shiny::observeEvent({
    bform_drawn()
    input[[bid("hdr_add")]]
  }, {
    lines <- hdr_now() %||% list()
    other <- .header_other(hdr_tab(lines))
    first <- if (length(lines)) lapply(lines[[1L]]$cells, `[[`, "at")
    first <- Filter(function(at) all(at %in% other), first)
    new <- list(line = 0L, cells = c(
      lapply(if (length(first)) first else other, .header_cell),
      list(.header_cell(".values", span = hdr_keys()[1L], like = list(border_bottom = "single")))))
    bform$hdr <- hdr_uid(c(list(new), lines))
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
    bform$hdr <- hdr_uid(header_read(header_presets()[[pr]], keys))
    hdr_ver(hdr_ver() + 1L)
    # named as the list showed it (the key's name for "Arm")
    hp <- .header_preset_choices(length(bform$meta$hierarchy) > 0L,
                                 .key_label(bform$meta, keys[1L]))
    shown <- names(hp)[match(pr, hp)]
    notify(sprintf(t("The header is the preset %s now."), if (is.na(shown)) pr else shown))
  })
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
           if (is.null(l)) "keep" else header_write(l)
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
    # the statistics the table prints: a continuous variable's rows, a
    # categorical one's template -- each only when the table has one
    kinds <- st$variables$kind
    tpl <- c(if (any(kinds %in% "continuous")) unlist(st$templates),
             if (any(kinds %in% "categorical")) .cat_template(st$cat_format, st$pct_decimals))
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
  # (the last table made for each template report: shown dimmed while its
  # ARD is outdated)
  last_pv <- new.env(parent = emptyenv())
  preview <- shiny::reactive({
    id <- current()
    shiny::req(!is.null(id), identical(report_info(rv$p, id)$type, "table"))
    rv$ard_ver
    # (a template report with a required value empty: said, not tried)
    miss <- .tpl_missing_report(rv$p, id)
    if (length(miss)) {
      return(list(id = id, error = .tpl_missing_say(miss, t)))
    }
    # a template report whose ARD is outdated (the badge's idea of it,
    # preview_state()): no new table from the old ARD -- an edit that needs a
    # new ARD would only draw an error; Update preview makes it
    if (!is.null(.tpl_of(rv$p, id)) && identical(preview_state(id), "outdated")) {
      return(c(last_pv[[id]], list(id = id, stale = TRUE)))
    }
    keep <- function(r) {
      if (!is.null(r$pages)) last_pv[[id]] <- list(pages = r$pages)
      r
    }
    # a table of records, or one with parts: its content on its records
    # and its ARD (.preview_content_pages())
    if (isTRUE(.preview_by_content(rv$p, id))) {
      return(tryCatch({
        key <- .table_dataset_lines(rv$p, id)
        hit <- rec_cache[[id]]
        recs <- if (!is.null(hit) && identical(hit$key, key)) hit$d else {
          r <- .preview_records(rv$p, id, rv$study$path)
          rec_cache[[id]] <- list(key = key, d = r)
          r
        }
        objs <- Filter(Negate(is.null), c(recs, list(ard = ard_raw(rv$study, id))))
        if (!length(objs)) {
          return(list(id = id, error = t("No data to show yet: Update preview makes this table's ARD.")))
        }
        pages <- .preview_content_pages(rv$p, id, objs)
        # (a part the table is shown without: said above it)
        keep(list(id = id, pages = pages, note = .dropped_parts_note(pages, t)))
      }, error = function(e) list(id = id, error = conditionMessage(e))))
    }
    d <- tryCatch(preview_data(rv$p, id), error = function(e) e)
    if (inherits(d, "error")) {
      return(list(id = id, error = paste(t("normalize_ard() stopped:"), conditionMessage(d))))
    }
    if (is.null(d)) {
      # (the data step ran and left no data: its error, as the program says it)
      return(list(id = id, error = ard_data_error(rv$study, id) %||%
                    t("No data to show yet: Update preview makes this table's ARD.")))
    }
    tryCatch(keep(list(id = id, pages = preview_cached(rv$p, id, d))),
             error = function(e) list(id = id, error = conditionMessage(e)))
  })
  # a change typed in the builder: drawn once the typing stops; another
  # report: drawn at once (the waiting is for the typing, and a debounced
  # value would still be the report before)
  preview_d <- shiny::debounce(preview, 100)
  preview_now <- shiny::reactive({
    id <- current()
    pv <- preview_d()
    if (!identical(pv$id, id)) pv <- preview()
    pv
  })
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
    body <- if (identical(info$type, "table")) {
      pv <- tryCatch(preview_now(), error = function(e) NULL)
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
    .page_sample_html(p, id, rv$meta$study_id %||% "", body,
                      program = info$program, root = rv$study$path)
  }
  .srv_keep(environment())
}
