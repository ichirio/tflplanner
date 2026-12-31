# app_server(): a template report's column header argument, in the column
# header card's designer (R/col_header_form.R, spec tflplanner 3-9-1-1).  Run
# in app_server()'s environment (.srv_part()); what it makes is copied back
# there for the parts after it (.srv_keep()).  The argument is known by its
# type (rows of line, cols, text: .tpl_is_header()), not by its name.  What the
# header must have for the report's columns is tflspec's to say
# (tfl_col_header_auto(), tfl_col_header_fit()).
.srv_header_arg <- function() {
  # the header shown: its report and argument (`key`), its lines, the cells
  # they were read from, the variable of each line (NA: may be taken out)
  hda <- shiny::reactiveValues(key = NULL, lines = NULL, sel = NULL, ver = 0L)
  hda_was <- new.env()
  hda_n <- 0L
  hda_num <- function() hda_n <<- hda_n + 1L
  hda_of <- function(id) {
    tp <- .tpl_of(rv$p, id %||% "")
    if (is.null(tp)) return(NULL)
    # (none too when the template is not there)
    a <- names(Filter(.tpl_is_header, .tpl_params(tp$name)))
    if (!length(a)) return(NULL)
    a <- a[1L]
    list(id = id, name = tp$name, a = a, args = tp$args, iid = tpl_iid(tp$name, a))
  }
  hda_fid <- function(iid) function(x) paste0(iid, "__", x)
  # its columns: the preview's, their variables' values as the header's
  # tokens have them
  hda_tab <- function(lines) {
    pv <- shiny::isolate(tryCatch(preview_now(), error = function(e) NULL))
    if (!identical(pv$id, hda_was$id) || !length(pv$pages)) return(NULL)
    lev <- header_levels(attr(pv$pages, "header_tokens"), hda_was$keys)
    if (is.null(lev)) return(NULL)
    used <- unlist(lapply(lines, function(l) lapply(l$cells, `[[`, "at")))
    header_columns(lev, names(pv$pages[[1L]]$data),
                   Filter(function(x) is.null(.header_kv(x, hda_was$keys)), unique(used)))
  }
  # what the header is read from: its report and argument, the columns of the
  # page's preview, and what the report's arguments make of it -- not the
  # arguments themselves: one the header does not read leaves it (#1529)
  # (one reading is kept, and what it was made from: the report's id, the
  # argument as given, the report, the study -- a label and the report list
  # are no part of a header -- and the study's copy of the series.  tflspec
  # is asked again when one of these differs.  It holds nothing of the data:
  # the columns come from the preview, hda_page().  What
  # .header_arg_read() comes to read besides belongs in this key)
  hda_read <- function(p, id, given) {
    o <- p$spec$outputs[[id]]
    st <- p$spec$study
    from <- list(id, given, o[names(o) != "label"], st[names(st) != "toc"], .series_copy_state(st$dir))
    if (!identical(from, hda_was$from)) {
      hda_was$f <- tryCatch(.header_arg_read(p, id, given), error = function(e) e)
      hda_was$from <- from
    }
    hda_was$f
  }
  hda_reads <- function(h) {
    f <- hda_read(rv$p, h$id, h$args[[h$a]])
    read <- if (inherits(f, "error")) conditionMessage(f) else
      f[c("cells", "keys", "auto", "names", "edited", "none")]
    c(h[c("id", "iid", "name", "a")], list(read = read, page = hda_page()))
  }
  # read again when what it is read from changes otherwise than by this
  # designer, or its columns do
  hda_page <- shiny::reactive({
    pv <- tryCatch(preview_now(), error = function(e) NULL)
    if (isTRUE(pv$card_first)) "waiting" else if (length(pv$pages)) {
      # (its chips show the counts)
      list(pv$id, names(pv$pages[[1L]]$data), attr(pv$pages, "header_tokens"))
    }
  })
  # (only while the step it is drawn in is open: till then the header stays
  # the one read last, and is no one's to write, hda_write())
  hda_seen <- function(h) !isTRUE(tpl_late()) || step_open(.tpl_arg_section(h$name, h$a))
  # (before the header is read below)
  hda_src <- .changed_only(function() {
    h <- hda_of(current())
    if (is.null(h)) return(NULL)
    if (!hda_seen(h)) return(shiny::isolate(hda_src()))
    hda_reads(h)
  }, priority = 1)
  # (no reader of `ver` itself: it would run again for its own draw)
  hda_draw <- function() hda$ver <- shiny::isolate(hda$ver) + 1L
  shiny::observe({
    h <- hda_src()
    if (is.null(h)) {
      hda_was$src <- NULL
      hda$key <- NULL
      return()
    }
    # (what this designer wrote itself)
    if (identical(h, hda_was$src)) return()
    hda_was$src <- h
    # (a report just opened: read once, with its table's columns)
    hda_was$wait <- identical(h$page, "waiting")
    if (hda_was$wait) {
      hda$lines <- hda$sel <- hda_was$typed <- NULL
      hda$key <- h$iid
      hda_draw()
      return()
    }
    f <- shiny::isolate(hda_read(rv$p, h$id, hda_of(h$id)$args[[h$a]]))
    hda_was$id <- h$id
    hda_was$error <- if (inherits(f, "error")) .error_text(f, t)
    hda_was$keys <- f$keys
    hda_was$auto <- f$auto
    hda_was$names <- f$names
    hda_was$edited <- isTRUE(f$edited)
    hda_was$none <- isTRUE(f$none)
    # (taken away: no lines to show or to write)
    lines <- if (is.null(hda_was$error) && !hda_was$none) header_read(f$cells, f$keys)
    tab <- if (length(lines)) hda_tab(lines)
    hda_was$cells <- if (length(lines)) .header_list(header_write(lines))
    hda_was$refused <- NULL
    hda_was$typed <- NULL
    # (a cell on a column the table on the screen has not: its columns are
    # not this header's yet, and no cell of it may go)
    has <- if (!is.null(tab)) header_number(lines, tab, hda_num)
    hda_was$old_page <- !is.null(tab) && !identical(.header_list(header_write(has)), hda_was$cells)
    hda$lines <- if (is.null(tab) || hda_was$old_page) lines else has
    hda$sel <- NULL
    hda$key <- h$iid
    hda_draw()
  })
  hda_ui <- function(iid) {
    id <- hda_fid(iid)
    lines <- hda$lines
    say <- function(x) shiny::div(class = "small text-muted", x)
    if (isTRUE(hda_was$wait)) return(say(t("Loading ...")))
    # (what tflspec says, without its function's name)
    if (!is.null(hda_was$error)) return(say(sub("^[A-Za-z_.]+\\(\\): ", "", hda_was$error)))
    if (isTRUE(hda_was$none)) return(say(t("No header is written: the table prints its column names.")))
    tab <- hda_tab(lines)
    if (is.null(tab) || hda_was$old_page) return(say(t("The columns come from the table: make the preview first.")))
    if (!length(lines) || any(vapply(lapply(lines, header_layout, tab), is.null, NA))) {
      return(say(t("This header is more than the form shows (columns by position, one cell over columns apart): edit it in the report's SPEC.")))
    }
    pv <- shiny::isolate(preview_now())
    toks <- header_token_labels(header_token_choices(hda_was$keys), attr(pv$pages, "header_tokens"))
    shiny::tagList(
      shiny::div(
        class = "d-flex flex-wrap gap-1 justify-content-end mb-2",
        shiny::tags$button(
          type = "button", class = "btn btn-sm btn-outline-primary", t("Add a line above"),
          onclick = sprintf("Shiny.setInputValue('%s', {act: 'add', t: Date.now()}, {priority: 'event'})", id("hdr_act")))),
      shiny::div(class = "rp-hgrid-wrap",
                 header_grid_ui(lines, tab, id, hda$sel, t, blur = TRUE,
                                needs = header_line_needs(length(lines), hda_was$names))),
      header_chips_ui(toks, t),
      shiny::tags$script(shiny::HTML(.header_js)))
  }
  shiny::observe({
    iid <- hda$key
    if (is.null(iid)) return()
    output[[paste0(iid, "__hdr")]] <- shiny::renderUI({
      hda$ver
      # (the card drawn again: its fields as the report has them)
      tpl_new_card()
      shiny::isolate({
        # (another template's report is open: this one's header, still on the
        # page at that moment, is left as it is -- not drawn and sent again)
        if (!identical(iid, hda$key)) shiny::req(FALSE, cancelOutput = TRUE)
        # (with what was typed and written since the last draw)
        if (!is.null(hda_was$typed)) hda$lines <- hda_was$typed
        hda_was$typed <- NULL
        hda_ui(iid)
      })
    })
  })
  # (the outputs of the lines shown now: another report's, or a line taken
  # out, go -- each was worked out again at every report opened after it)
  hda_say <- character()
  shiny::observe({
    iid <- hda$key
    now <- if (!is.null(iid)) {
      vapply(hda$lines, function(l) hda_fid(iid)(sprintf("h%d_say", l$uid)), "")
    }
    for (nm in setdiff(hda_say, now)) output[[nm]] <- NULL
    hda_say <<- as.character(now)
    if (is.null(iid)) return()
    hda$ver
    lapply(seq_along(hda$lines), function(i) {
      nm <- hda_fid(iid)(sprintf("h%d_say", hda$lines[[i]]$uid))
      output[[nm]] <- shiny::renderUI({
        pv <- tryCatch(preview_now(), error = function(e) NULL)
        hd <- if (length(pv$pages) && identical(pv$id, current())) pv$pages[[1L]]$col_header
        lines <- shiny::isolate(hda$lines)
        if (length(hd) != length(lines) || i > length(lines)) return(NULL)
        tab <- hda_tab(lines)
        if (!is.null(tab) && header_uses_tokens(lines[[i]])) header_printed(hd[[i]], tab)
      })
      shiny::outputOptions(output, nm, suspendWhenHidden = FALSE)
    })
  })
  # the lines as the fields have them now
  hda_now <- function() {
    tab <- hda_tab(hda$lines)
    if (is.null(tab) || hda_was$old_page) return(hda$lines)
    header_inputs(hda$lines, tab, function(x) input[[hda_fid(hda$key)(x)]])
  }
  # the lines written as the argument.  A header that has lost a line its
  # columns need is not written: said, and drawn as it was
  hda_write <- function(lines, draw = FALSE, sel = NULL) {
    h <- hda_of(current())
    if (is.null(h) || isTRUE(hda_was$wait) || !identical(h$iid, hda$key) || !identical(h$id, hda_was$src$id)) return()
    cells <- .header_list(header_write(lines))
    if (!identical(cells, hda_was$cells)) {
      fit <- tryCatch(.header_arg_fit(rv$p, h$id, h$args, h$a, cells), error = function(e) e)
      if (inherits(fit, "error") || length(fit$added)) {
        notify(if (inherits(fit, "error")) .error_text(fit, t) else
          sprintf(t("%s needs a line of its own in the header: not changed."), paste(fit$added, collapse = ", ")),
          "warning")
        # (its fields say it until they are drawn again: refused once)
        hda_was$refused <- cells
        hda_draw()
        return()
      }
      args <- h$args
      args[[h$a]] <- if (!identical(cells, hda_was$auto)) cells
      # (edited now, or the automatic one again: the card drawn with its
      # "Revert" or without, with these lines)
      flip <- !identical(hda_was$edited, !is.null(args[[h$a]]))
      if (flip) hda$lines <- lines
      if (!isTRUE(tpl_write(h$id, args, redraw = flip))) return()
      hda_was$cells <- cells
      hda_was$typed <- lines
      hda_was$names <- attr(fit$header, "lines")
      hda_was$src <- shiny::isolate(hda_reads(hda_of(h$id)))
      if (flip) draw <- TRUE
      hda_was$edited <- !is.null(args[[h$a]])
    }
    if (draw) {
      hda_was$typed <- NULL
      hda$lines <- lines
      hda$sel <- sel
      hda_draw()
    }
  }
  hda_in <- function(x) if (!is.null(hda$key)) input[[hda_fid(hda$key)(x)]]
  shiny::observe({
    shiny::req(hda$key)
    hda$ver
    lines <- hda_now()
    shiny::isolate({
      cells <- if (length(lines)) .header_list(header_write(lines))
      if (is.null(cells) || identical(cells, hda_was$cells)) {
        hda_was$refused <- NULL
        return()
      }
      if (identical(cells, hda_was$refused)) return()
      tab <- hda_tab(lines)
      hda_write(if (is.null(tab)) lines else header_number(lines, tab, hda_num))
    })
  })
  # (a click once: another template's report opened and this one again, the
  # field still has the last click)
  hda_done <- new.env()
  shiny::observeEvent(hda_in("hdr_act"), {
    a <- hda_in("hdr_act")
    if (identical(a, hda_done[[hda$key]])) return()
    hda_done[[hda$key]] <- a
    lines <- hda_now()
    tab <- hda_tab(lines)
    if (is.null(tab) || hda_was$old_page) return()
    r <- if (identical(a$act, "add")) {
      list(lines = header_number(c(list(header_new_line(lines, tab, hda_was$keys[1L])), lines), tab, hda_num))
    } else header_act(lines, a, tab, hda_num, header_read(.header_df(hda_was$auto), hda_was$keys))
    if (is.null(r)) return()
    if (length(r$left)) notify(header_left_say(r$left, t))
    hda_write(r$lines, draw = TRUE, sel = r$sel)
  })
  .srv_keep(environment())
}
