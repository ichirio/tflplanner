# app_server(): figure page -- moved from R/app.R as it was.  Run in
# app_server()'s environment (.srv_part()); what it makes is copied back
# there for the parts after it (.srv_keep()).

# What an outdated ARD's table is shown as, in every place that shows the
# last one (step 3's preview, step 4's page sample, its page count): one
# line saying so, and the last one dimmed
.stale_dim <- function(x, tag = shiny::div) tag(style = "opacity: .4", x)
.stale_ui <- function(last, t) {
  line <- shiny::div(class = "small text-warning mb-1", t("Changed since: the ARD is outdated (Trial run makes it again)"))
  if (is.null(last)) line else shiny::tagList(line, .stale_dim(last))
}
# ... and while a preview is being made behind (8-7-7-1: in the preview's own
# place only): the last one, dimmed, under a small spinner
.making_ui <- function(last, t) {
  line <- shiny::div(class = "small text-primary mb-1 rp-making",
                     shiny::span(class = "spinner-border spinner-border-sm me-1", role = "status"),
                     t("Making the preview"))
  if (is.null(last)) line else shiny::tagList(line, .stale_dim(last))
}
.srv_figure_page <- function() {
  # a figure on its page: drawn at its size (one of its own code's, its
  # last run in step 2), as wide on the sample as on the page
  page_sample_figure <- function(p, id) {
    sz <- .fig_size_of(p, id)
    body_w <- .fig_size_of(set_page_cell(p, "report", "figure_width_in", id, "fit"), id)$width_in
    pct <- round(min(100, 100 * sz$width_in / body_w))
    caption <- shiny::div(class = "text-muted small text-center", .fig_size_words(sz, t))
    img <- function(bytes) shiny::tags$img(
      src = paste0("data:image/png;base64,", jsonlite::base64_enc(bytes)),
      style = sprintf("width: %s%%; height: auto; display: block; margin: 0 auto;", pct))
    png <- if (.is_code_step(p, id, "content")) {
      res <- uc_res()
      figs <- if (!is.null(res) && is.null(res$error)) .code_preview_parts(res$content)$figures
      if (length(figs)) figs[[1L]]
    }
    if (is.null(png)) {
      return(shiny::div(class = "text-muted small text-center py-4",
                        if (.is_code_step(p, id, "content")) sprintf(t("(the figure: [Run the code] in step %s draws it here)"), .step_no("content"))
                        else sprintf(t("(the figure: its preview is in step %s)"), .step_no("content"))))
    }
    shiny::tagList(img(png), caption)
  }
  # the preview at its full size, in a dialog (as the page step's first
  # page, page_full; .fit_js leaves a dialog's unfitted)
  shiny::observeEvent(input$pv_full, {
    shiny::showModal(shiny::modalDialog(
      title = t("The table as it will print"), size = "xl", easyClose = TRUE,
      shiny::div(class = "rp-full", shiny::uiOutput("builder_preview_full")),
      footer = shiny::modalButton(t("Close"))))
  })
  output$builder_preview_full <- shiny::renderUI(builder_preview_ui())
  output$builder_preview <- shiny::renderUI(builder_preview_ui())
  builder_preview_ui <- function() {
    # no ARD yet: the note above says it, with its button; here only a word
    miss <- tpl_missing_items(current())
    if (length(miss)) return(tpl_missing_alert(miss))
    if (isTRUE(being_made())) {
      # safe: no last table to show is the spinner alone
      pv <- if (!identical(builder_case(), "meta")) tryCatch(preview_now(), error = function(e) NULL)
      last <- if (!is.null(pv$pages)) preview_html(pv$pages, body_in = shiny::isolate(.page_body_in(rv$p, current())))
      return(.making_ui(last, t))
    }
    if (identical(builder_case(), "meta")) {
      return(run_made_note(current()) %||% shiny::div(class = "small text-muted",
                        t("Nothing yet: the button above makes this table's ARD.")))
    }
    pv <- preview_now()
    if (isTRUE(pv$card_first)) return(shiny::div(class = "small text-muted", t("Loading ...")))
    if (!is.null(pv$error)) {
      return(shiny::div(class = "small text-muted", pv$error))
    }
    # (the page's body width: the table as wide as it prints; read, not
    # depended on -- the preview is drawn again when it is made again)
    body_in <- shiny::isolate(.page_body_in(rv$p, current()))
    # an outdated ARD: one line, over the last table dimmed (if there is one)
    if (isTRUE(pv$stale)) {
      return(.stale_ui(if (!is.null(pv$pages)) preview_html(pv$pages, body_in = body_in), t))
    }
    # in part scope: the page the part's rows start on, said and shown
    # (the pages are one under the other; the preview scrolls to it)
    pn <- bpart_name()
    # (a part the table is shown without: said above the pages)
    note <- if (!is.null(pv$note)) shiny::div(class = "small text-danger mb-1 rp-pv-note", pv$note)
    if (nzchar(pn) && identical(bpart()$id, current()) &&
        !pn %in% attr(pv$pages, "dropped_parts")) {
      at <- .part_start_page(pv$pages, pn)
      return(shiny::tagList(note, .part_page_note(pv$pages, pn, lang),
                            preview_html(pv$pages, max_pages = max(3L, at, na.rm = TRUE), body_in = body_in)))
    }
    shiny::tagList(note, preview_html(pv$pages, body_in = body_in))
  }
  output$builder_pages <- shiny::renderUI({
    pv <- preview_now()
    if (is.null(pv$pages)) return(NULL)
    n <- shiny::span(class = "small text-muted",
                     sprintf(t("%d pages"), length(pv$pages)))
    if (isTRUE(pv$stale)) .stale_dim(n, shiny::span) else n
  })

  # -- report list -------------------------------------------------------
  outputs_view <- shiny::reactive({
    # what the list shows changed (not a table's cell, say)
    p_list()
    rv$ver
    rv$status_ver
    p <- shiny::isolate(rv$p)
    empty <- data.frame(output_id = character(), title = character(), section = character(),
                        batches = character(), type = character(), how = character(),
                        program = character(), rtf = character(),
                        data = character())
    if (is.null(p) || !nrow(p$outputs)) return(empty)
    o <- p$outputs
    info <- lapply(o$output_id, function(id) report_info(p, id))
    type <- vapply(info, `[[`, "", "type")
    # the datasets the report reads (lower case, as the files are named);
    # a step of its own code, said after them
    data <- vapply(seq_len(nrow(o)), function(i) {
      ds <- tolower(.report_datasets(p, o$output_id[i], type[i]))
      txt <- if (length(ds)) paste(ds, collapse = " / ") else "-"
      if (.is_code_step(p, o$output_id[i], "data") || .is_code_step(p, o$output_id[i], "content")) {
        note <- t("(your code)")
        # a full-width bracket brings its own space
        txt <- paste0(txt, if (startsWith(note, "\uff08")) "" else " ", note)
      }
      txt
    }, "")
    # the title (the titles sheet's lines; without them, the report's
    # description), cut short in the list; whole on hover
    titles <- vapply(o$output_id, function(id) .report_title(p, id), "",
                     USE.NAMES = FALSE)
    # the report's title its header prints ({OUTPUT_TITLE}, step 3), first
    tk <- .normalize_sheet(p$sheets$tokens, "tokens")
    head_title <- tk$value[match(paste(o$output_id, "OUTPUT_TITLE"),
                                 paste(tk$output_id, trimws(tk$name)))]
    has_head <- !is.na(head_title) & nzchar(trimws(head_title))
    titles[has_head] <- ifelse(nzchar(titles[has_head]),
                               paste(head_title[has_head], titles[has_head], sep = " / "),
                               head_title[has_head])
    titles <- ifelse(nzchar(titles) | is.na(o$description), titles,
                     o$description)
    data.frame(
      output_id = o$output_id,
      # (next to the ID: seen at any width, the files' columns after it)
      title = .cell_tip(.ellipsis(titles, 70L), titles),
      section = .report_section(o$output_id, type, o$section),
      batches = ifelse(is.na(o$batches %||% NA_character_), "", o$batches %||% ""),
      type = t(unname(.type_labels[type])),
      how = vapply(o$output_id, function(id) .report_how(p$spec$outputs[[id]], t), "", USE.NAMES = FALSE),
      program = vapply(info, `[[`, "", "program"),
      rtf = vapply(info, `[[`, "", "file"),
      data = .ard_tip_cell(o$output_id, data),
      stringsAsFactors = FALSE)
  })
  # The ARD's state, on hover over a report's data, as the ARD step has it
  # (worked out once, for both): told after the table is drawn.  Each report's
  # definition is hashed for it, a little at a time, the page answering
  # between; another list drawn meanwhile starts its own.  Till they are told
  # none is shown: not those of the study, or of the definition, before
  ard_tips_n <- 0L
  ard_tips_on <- function(n, parts = NULL) {
    if (session$isClosed() || !identical(n, ard_tips_n) || !shiny::isolate(has_study())) return(invisible(NULL))
    if (is.null(parts)) {
      parts <- .behind_one("tips", shiny::isolate(.ard_hash_parts(current_study())), stopped = list())
    }
    if (length(parts)) {
      left <- .behind_one("tips", .for_a_while(parts, .ard_hash_part), stopped = list())
      later::later(function() ard_tips_on(n, left), 0.05)
      return(invisible(NULL))
    }
    shiny::withReactiveDomain(session, {
      # safe: no state is told then, as for a report without an ARD
      st <- tryCatch(shiny::isolate(ard_state()), error = function(e) NULL)
      if (!is.null(st) && nrow(st)) {
        session$sendCustomMessage("ard-tips", as.list(stats::setNames(
          paste("ARD:", t(unname(.ard_state_labels[st$state]))), st$output_id)))
      }
    })
    invisible(NULL)
  }
  shiny::observe({
    shiny::req(on_list(), has_study())
    outputs_view()
    p_ard()
    n <- ard_tips_n <<- ard_tips_n + 1L
    session$sendCustomMessage("ard-tips", list())
    session$onFlushed(function() later::later(function() ard_tips_on(n), 0.05), once = TRUE)
  }, priority = -20)
  output$outputs <- DT::renderDT({
    # (drawn for its own page only: a report added there opens the builder,
    # and the table is drawn when the list is opened next; the page left with
    # nothing changed draws nothing)
    if (!shiny::isolate(on_list())) {
      on_list()
      shiny::req(FALSE, cancelOutput = TRUE)
    }
    v <- outputs_view()
    # (a report just chosen by the server, not come back yet: that one)
    sel <- match(shiny::isolate(tgt_pick() %||% input$target), v$output_id)
    # (a report adopted from the AI's draft: marked; its draft newer, said)
    ai <- .ai_adopted_marks(if (has_study()) shiny::isolate(rv$study$path), v$output_id)
    v$output_id <- paste0(htmltools::htmlEscape(v$output_id), .ai_mark_html(ai, t))
    # (one line a row: a long section cut short, whole on hover)
    v$section <- .cell_tip(.ellipsis(v$section, 24L), v$section)
    v$batches <- htmltools::htmlEscape(v$batches)
    v$program <- htmltools::htmlEscape(v$program)
    v$rtf <- htmltools::htmlEscape(v$rtf)
    # "Title" here is the report's title; t("Title") is the study's
    names(v) <- c(t("Report ID (output_id)"), if (identical(lang, "en")) "Title" else t("Report title"),
                  t(c("Section", "Report sets", "Type", "How it is made", "Program", "RTF", "Data")))
    v$.key <- .report_search_keys(.report_facts_kept(shiny::isolate(rv$p)), outputs_view()$output_id)
    DT::datatable(v, rownames = FALSE, escape = FALSE,
                  # a double click opens the report, as in the study list
                  callback = DT::JS(
                    "table.on('dblclick', 'tbody tr', function() {",
                    "  var i = table.row(this).index();",
                    "  if (i !== undefined) Shiny.setInputValue('outputs_dbl', i + 1, {priority: 'event'});",
                    "});"),
                  selection = list(mode = "single",
                                   selected = if (!is.na(sel)) sel),
                  options = list(dom = "t", paging = FALSE,
                                 ordering = FALSE, scrollX = TRUE,
                                 columnDefs = list(list(visible = FALSE, targets = ncol(v) - 1L),
                                                   list(className = "rp-list-title", targets = 1L),
                                                   list(className = "text-nowrap", targets = 2L)),
                                 search = list(search = .report_dt_search(shiny::isolate(input$outputs_q)))))
  })
  shiny::observeEvent(list(input$target, on_list()), {
    # (told when its page is opened: until then its rows are not read)
    if (!on_list()) return()
    # (the table not drawn yet, its tab not opened: it is drawn with the
    # report selected, so nothing to tell it -- #445)
    if (is.null(input$outputs_rows_all)) return()
    v <- outputs_view()
    sel <- match(input$target, v$output_id)
    if (!identical(input$outputs_rows_selected, if (!is.na(sel)) sel)) {
      DT::selectRows(DT::dataTableProxy("outputs"), if (!is.na(sel)) sel)
    }
  })
  # the report sets are defined on the Runs tab (a set is chosen there for
  # an official run); the report list only shows them (its Report sets
  # column), and this button goes there
  shiny::observeEvent(input$report_batches, bslib::nav_select("nav", "results"))

  # a double click on a report: open its Content
  shiny::observeEvent(input$outputs_dbl, {
    v <- shiny::isolate(outputs_view())
    id <- v$output_id[.dt_row_shown(input$outputs_dbl, input$outputs_rows_current)]
    if (!length(id) || is.na(id)) return()
    shiny::updateSelectInput(session, "target", selected = id)
    go(switch(report_info(rv$p, id)$type, listing = "lf", figure = "content",
              "tables"))
  })
  shiny::observeEvent(input$outputs_rows_selected, {
    v <- shiny::isolate(outputs_view())
    id <- v$output_id[input$outputs_rows_selected]
    # (the list drawn again while the server's choice is on its way: its
    # old selection is not a choice -- #440)
    pk <- tgt_pick()
    if (!is.null(pk) && !identical(id, pk)) return()
    if (length(id) && !identical(id, input$target)) {
      shiny::updateSelectInput(session, "target", selected = id)
    }
  })

  # Detail editors follow the chosen report; editing writes it back.
  # Every value the server puts in an editor comes back once, as an
  # input event, unless the editor already showed it -- and a text box
  # reports late (it is debounced), so an echo can arrive after the next
  # fill.  Each fill that will echo is queued; an event matching a queued
  # value is that echo, and anything else is the user's edit, of what the
  # editor shows now: the latest fill.
  filled <- new.env()
  fill <- function(input_id, value, owner, update) {
    f <- filled[[input_id]] %||% list(pending = list())
    # (what the editor shows before this fill: the last one still on its way,
    # else what the page said -- A, B, A, C chosen quickly: A's second echo is
    # one, no edit of C)
    n <- length(f$pending)
    shown <- if (n) f$pending[[n]] else shiny::isolate(input[[input_id]])
    if (!identical(shown, value)) f$pending <- c(f$pending, list(value))
    f$owner <- owner
    filled[[input_id]] <- f
    update(session, input_id, value = value)
  }
  edit_of <- function(input_id, value) {
    f <- filled[[input_id]]
    if (is.null(f)) return(NULL)
    hit <- which(vapply(f$pending, identical, NA, value))
    if (length(hit)) {
      # echoes come in order: one that arrived means those before it
      # will not
      f$pending <- f$pending[-seq_len(hit[1L])]
      filled[[input_id]] <- f
      return(NULL)
    }
    f$owner
  }
  study_key <- function() if (has_study()) rv$study$meta$study_id

  editors <- c(description = "text", process_code = "area",
               dc_code = "area", cc_code = "area")
  # an editor and the field it edits: the report list's, or a step's own
  # code (the report sheet's, step_code())
  editor_field <- c(dc_code = "step:data", cc_code = "step:content")
  field_of <- function(e) if (e %in% names(editor_field)) editor_field[[e]] else e
  field_value <- function(id, field) {
    if (startsWith(field, "step:")) return(step_code(rv$p, id, sub("^step:", "", field)))
    rv$p$outputs[[field]][match(id, rv$p$outputs$output_id)]
  }
  # the report's rework (process_code): where its `data` is made -- a table's
  # from its ARD (the Content step), a listing's from its records (the Analysis
  # data step); the editor is drawn in the one that fits the report's kind,
  # folded, and so only once
  # (the editor of the kind that left is taken out in one flush and the
  # other's put in in the next: the id is never on the page twice)
  rework_kind <- shiny::reactiveVal("")
  shiny::observeEvent(report_kind(), {
    rework_kind("")
    session$onFlushed(function() rework_kind(shiny::isolate(report_kind())), once = TRUE)
  })
  rework_ui <- function(kind) shiny::renderUI({
    if (!identical(rework_kind(), kind)) return(NULL)
    id <- shiny::isolate(current())
    v <- if (is.null(id)) NA else shiny::isolate(field_value(id, "process_code"))
    shiny::tags$details(
      class = "rp-help mt-2 rp-code",
      shiny::tags$summary(t("Rework the data (R)")),
      shiny::textAreaInput(
        "process_code",
        with_tip(t("Rework"),
                 paste(t("Rework: usually blank (the standard one). Write code to change the data before the table is made."),
                       sprintf(t("A table: optional R that runs after normalize_ard(), before table_plan(). It starts from `data`, the normalized ARD, and leaves the result in `data`. A listing: change `data` after its condition, before its order. (A whole step of your own code: R program at the top of step %s or %s.)"), .step_no("ard"), .step_no("content")))),
        value = if (length(v) && !is.na(v)) v else "", rows = 5, width = "100%",
        resize = "vertical", placeholder = "data <- data |> dplyr::mutate(...)"))
  })
  output$rework_table <- rework_ui("table")
  output$rework_data <- rework_ui("listing")
  shiny::outputOptions(output, "rework_table", suspendWhenHidden = FALSE)
  shiny::outputOptions(output, "rework_data", suspendWhenHidden = FALSE)
  shiny::observeEvent(list(current(), rv$ver), {
    id <- current()
    val <- function(v) if (length(v) && !is.na(v)) v else ""
    owner <- if (!is.null(id)) list(study = study_key(), id = id)
    for (e in names(editors)) {
      fill(e, if (is.null(id)) "" else val(field_value(id, field_of(e))), owner,
           if (editors[[e]] == "text") shiny::updateTextInput else
             shiny::updateTextAreaInput)
    }
  })
  # What a field's editor wrote, taken in when the report's object takes it; a report that cannot
  # (one on a template, one in a file shared with others) says why, once, quietly (one note, the
  # same id each time: no new toast at each pause of the typing); TRUE: taken in.  Any other
  # error is said as one too: an observer that stops ends the session, the unsaved work with it
  put_field <- function(p) {
    tryCatch({ rv$p <- p; TRUE }, error = function(e) {
      said <- inherits(e, "tflplanner_said")
      if (!said) message("tflplanner: ", conditionMessage(e))
      shiny::showNotification(.error_text(e, t), type = if (said) "message" else "error", id = "obj_refused",
                              duration = 8)
      FALSE
    })
  }
  set_field <- function(input_id, value) {
    owner <- edit_of(input_id, value)
    if (is.null(owner) || !identical(owner$study, study_key())) return()
    field <- field_of(input_id)
    value <- if (is.null(value) || !nzchar(trimws(value))) NA_character_ else
      value
    i <- which(rv$p$outputs$output_id == owner$id)
    if (length(i) && startsWith(field, "step:")) {
      step <- sub("^step:", "", field)
      if (!identical(step_code(rv$p, owner$id, step), value)) put_field(set_step_code(rv$p, owner$id, step, value))
      return()
    }
    if (length(i) && !identical(rv$p$outputs[[field]][i], value)) {
      # (the rework is the report's object's: its data steps)
      if (identical(field, "process_code")) {
        if (!put_field(set_report_process_code(rv$p, owner$id, value))) return()
      } else rv$p$outputs[[field]][i] <- value
      # the other editors of the same field show it too
      for (e in setdiff(names(editors)[vapply(names(editors), field_of, "") == field],
                        input_id)) {
        fill(e, if (is.na(value)) "" else value, owner, shiny::updateTextAreaInput)
      }
    }
  }
  for (e in names(editors)) local({
    input_id <- e
    shiny::observeEvent(input[[input_id]], set_field(input_id, input[[input_id]]),
                        ignoreInit = TRUE)
  })

  shiny::observeEvent(rv$ver, {
    s <- if (is.null(rv$p)) NA else rv$p$setup
    fill("setup", if (is.na(s)) "" else s,
         if (has_study()) list(study = study_key()),
         shiny::updateTextAreaInput)
  })
  shiny::observeEvent(input$setup, {
    owner <- edit_of("setup", input$setup)
    if (is.null(owner) || !identical(owner$study, study_key())) return()
    p2 <- guarded(set_study_setup_text(rv$p, input$setup))
    # safe: the setup line is read only to see whether the study changed
    if (!is.null(p2) && !identical(rv$p$setup, p2$setup)) rv$p <- p2
  }, ignoreInit = TRUE)

  program_text <- shiny::reactive({
    id <- current()
    if (is.null(id)) return("")
    paste(program_code(rv$p, id), collapse = "\n")
  })
  output$program <- shiny::renderText(program_text())
  output$program_table <- shiny::renderText(program_text())
  output$program_lf <- shiny::renderText(program_text())
  output$program_fig <- shiny::renderText(program_text())
  output$program_dc <- shiny::renderText(program_text())
  output$program_cc <- shiny::renderText(program_text())
  # -- step 3: the page configuration and the form (R/page_sheets.R, R/page_form.R)
  # the report half's sheets, a value that changes only when they do (an
  # edit of a table's cell does not draw the form again)
  page_sheets <- shiny::reactiveVal(NULL)
  shiny::observe({
    # (and the spec's pages: an argument no sheet has a column for, #438)
    s <- if (!is.null(rv$p)) list(rv$p$sheets[.page_sheets], .pgs_pages(rv$p$spec), rv$p$style_edits)
    if (!identical(s, shiny::isolate(page_sheets()))) page_sheets(s)
  })
  # the study's style definitions (its copy of the series, else the installed
  # one's): the bar and the dialog are drawn again only when they change (or
  # the report does) -- a select drawn again while one edits would send its
  # first choice and change the report's style
  def_names <- shiny::reactiveVal(character())
  # (a copy of the series made here: the page is read from it now)
  copy_ver <- shiny::reactiveVal(0L)
  # (read again only when the study's copy of its series changes: every
  # edit of a page sheet built the study's spec for them, 3 s, #1203 G1)
  # (and for the page step, not when a study is opened)
  names_key <- NULL
  shiny::observe({
    if (!step_open("page")) return()
    page_sheets()
    cv <- copy_ver()
    has_p <- !is.null(rv$p)
    dir <- shiny::isolate(rv$study$path)
    root <- if (is.character(dir) && length(dir) == 1L) .series_copy_root(dir)
    fs <- if (!is.null(root) && dir.exists(root)) list.files(root, recursive = TRUE, full.names = TRUE) else character()
    key <- list(has_p, dir, shiny::isolate(rv$p$spec$study$dir), cv, fs,
                as.numeric(file.mtime(fs)))
    if (identical(key, names_key)) return()
    sp <- if (has_p) .pgs_spec(shiny::isolate(rv$p))
    # (no spec this time, a view that cannot be bridged: asked again at the
    # next edit, the key not kept)
    if (!is.null(sp)) names_key <<- key
    v <- if (!is.null(sp)) .pgs_style_names(sp) else character()
    if (!identical(v, shiny::isolate(def_names()))) def_names(v)
  }, priority = 10)
  # (no copy of the series: its page is the installed series', read only,
  # and a button copies it -- never without a click, decision 12-03)
  copy_note <- function(sp, ch) {
    if (is.null(ch) || isTRUE(ch$copied)) return(NULL)
    shiny::div(
      class = "small text-muted w-100",
      sprintf(t("The study has no copy of the series %s: its page is the installed series' (read only)."), ch$series), " ",
      .btn("pg_copy_series", t("Copy the series into the study"), class = "btn-sm btn-outline-secondary"))
  }
  output$page_pattern_bar <- shiny::renderUI({
    def_names()
    copy_ver()
    id <- current()
    sp <- .pgs_spec(shiny::isolate(rv$p))
    if (is.null(sp)) return(NULL)
    if (is.null(id)) {
      ch <- .pgs_chain(sp$study, .pgs_def_id(sp, NA_character_))
      return(shiny::div(
        class = "d-flex flex-wrap gap-2 align-items-center mb-2 pg-bar",
        .btn("pat_edit", t("Edit the study's series..."), class = "btn-sm btn-outline-secondary"),
        copy_note(sp, ch)))
    }
    ch <- .pgs_chain(sp$study, .pgs_def_id(sp, id))
    code <- !is.null(ch) && identical(ch$chain[[1L]], ch$style)
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-center mb-2 pg-bar",
      shiny::tags$label(`for` = "page_pattern", class = "small mb-0",
                        with_tip(t("Page from"), t("The definitions this report's page comes from (the study's copy of the series); what this report changes goes over them. A report on a first-level template (page_standard and the like) chooses its style here; any other takes its template's."))),
      if (code) {
        shiny::div(style = "width: 14rem", .for_report(shiny::selectInput(
          "page_pattern", NULL, width = "100%", selectize = FALSE,
          choices = stats::setNames(def_names(), def_names()), selected = ch$chain[[1L]]), id))
      },
      if (!is.null(ch)) shiny::span(class = "small text-muted", shiny::code(paste(ch$chain, collapse = " > "))),
      .btn("pat_edit", t("Edit the study's series..."), class = "btn-sm btn-outline-secondary"),
      copy_note(sp, ch))
  })
  shiny::observeEvent(input$pg_copy_series, {
    sp <- .pgs_spec(rv$p)
    if (is.null(sp)) return()
    r <- guarded(.pgs_copy_series(sp))
    if (is.null(r)) return()
    notify(t("The series is copied into the study."), "message")
    # (files the app wrote: taken in, or the next save took them for a change made outside)
    do_reload(own = TRUE)
    copy_ver(copy_ver() + 1L)
  })
  # -- the dialog: a style definition of the study's copy, on the same form
  pat_now <- shiny::reactiveVal(NA_character_)
  shiny::observeEvent(input$pat_edit, {
    sp <- .pgs_spec(rv$p)
    shiny::req(!is.null(sp))
    id <- current()
    ch <- .pgs_chain(sp$study, .pgs_def_id(sp, if (is.null(id)) NA_character_ else id))
    pat_now(if (!is.null(ch)) paste0(ch$series, "/", .pgs_page_style(ch))
            else NA_character_)
    shiny::showModal(shiny::modalDialog(
      title = paste(t("Editing the study's series"), if (!is.null(ch)) ch$series),
      size = "xl", easyClose = TRUE,
      shiny::uiOutput("pat_head"),
      shiny::uiOutput("pat_form"),
      footer = shiny::modalButton(t("Close"))))
  })
  # (drawn again when the definitions or the one shown change, not on an
  # edit: its select would send its first choice)
  output$pat_head <- shiny::renderUI({
    nms <- def_names()
    copy_ver()
    now <- pat_now()
    shiny::req(!is.na(now))
    s <- sub("/.*$", "", now)
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-end mb-2",
      shiny::div(style = "width: 14rem", shiny::selectInput(
        "pat_pick", t("Style"), width = "100%", selected = sub("^[^/]*/", "", now), selectize = FALSE,
        choices = stats::setNames(nms, nms))),
      shiny::uiOutput("pat_count", inline = TRUE),
      shiny::p(class = "small text-muted w-100 mb-0",
               help_tip(c(t("A value is changed in the definition it comes from (its badge), so every report whose style has that definition takes it; a value no definition sets goes to standard. Until the study is saved, the preview and the program show the saved page."),
                          t("The paper is the page's first property: a report on A4 sets it (paper_size) in its own page.")))),
      copy_note(.pgs_spec(shiny::isolate(rv$p)), .pgs_chain(.pgs_spec(shiny::isolate(rv$p))$study, now)))
  })
  output$pat_count <- shiny::renderUI({
    page_sheets()
    now <- pat_now()
    shiny::req(!is.na(now))
    sp <- .pgs_spec(shiny::isolate(rv$p))
    shiny::span(class = "small text-muted mb-3",
                sprintf(t("%s: reports whose page it reaches: %d"), .pgs_def_file(sp, now),
                        length(.pgs_def_reports(sp, now))))
  })
  shiny::observeEvent(input$pat_pick, {
    now <- pat_now()
    if (!is.na(now) && input$pat_pick %in% def_names()) {
      pat_now(paste0(sub("/.*$", "", now), "/", input$pat_pick))
    }
  }, ignoreInit = TRUE)
  # the texts typed in a page field and not written (a size that is no
  # number): kept in the field, marked, and said by the preview.  Gone with
  # the study, or its changes discarded
  pg_typed <- shiny::reactiveVal(list())
  shiny::observeEvent(list(study_open(), rv$discard_ver), pg_typed(list()))
  pg_typed_of <- function(id) {
    x <- pg_typed()[[.pg_target(id)]]
    if (is.null(x)) list() else x
  }
  # a field's value kept as typed (`value`), or no more (NULL)
  pg_typed_set <- function(id, key, value = NULL) {
    all <- pg_typed()
    x <- pg_typed_of(id)
    x[[key]] <- value
    all[[.pg_target(id)]] <- if (length(x)) x
    pg_typed(all)
  }
  pg_say <- function(id, fn, arg, msg, value = NULL) {
    session$sendCustomMessage("rp-field-problem", list(
      id = .pg_field_id(id, fn, arg), msg = msg, value = value))
  }
  # a form just drawn: its fields whose value is not accepted marked
  pg_marks <- function(id) {
    session$onFlushed(function() shiny::isolate({
      for (x in .pgs_problems(.pgs_spec(rv$p), id, typed = pg_typed_of(id))) {
        pg_say(id, x$fn, x$field$arg, .pgs_problem_text(x$field, t), x$value)
      }
    }), once = TRUE)
  }
  output$pat_form <- shiny::renderUI({
    page_sheets()
    copy_ver()
    now <- pat_now()
    shiny::req(!is.na(now))
    pg_marks(paste0("@", now))
    .page_form_ui(shiny::isolate(rv$p), paste0("@", now), t, lang)
  })
  # only the user's change, of the report it was drawn for (#418): a code
  # report's style (its template)
  shiny::observeEvent(input$page_pattern_by, {
    id <- current()
    shiny::req(id)
    v <- .report_pick(input$page_pattern_by, id)
    if (!length(v)) return()
    p2 <- guarded(.pgs_set_style(rv$p, id, v[1L]))
    if (is.null(p2) || identical(p2, rv$p)) return()
    rv$p <- p2
  }, ignoreInit = TRUE)
  # what the form of a report is made from beside page_sheets(): a change of
  # the study that leaves it (the report's description typed) draws no form,
  # and asks for no spec of it (#1529).  Another study, or the changes
  # discarded: drawn, a field may hold a text that was not written.  What
  # .page_form_ui() comes to read besides belongs in this key
  form_from <- shiny::reactiveVal(NULL)
  shiny::observe({
    id <- current()
    now <- if (!is.null(id)) {
      p <- rv$p
      # safe: read only, to tell whether what the form is made from changed
      o <- p$outputs
      row <- o[o$output_id == id, names(o) != "description", drop = FALSE]
      # safe: read only, as above
      sets <- p$ard$populations
      list(id, row, p$spec$outputs[[id]], p$spec$study, p$study, .adata_rows(p, id), sets,
           study_open(), rv$discard_ver)
    } else if (identical(input$target, .default_rows)) {
      list(NA_character_, rv$p$spec$study, rv$p$study, study_open(), rv$discard_ver)
    }
    if (!identical(now, shiny::isolate(form_from()))) form_from(now)
  }, priority = 1)
  # (an equal form isn't sent again: the page keeps its fields)
  output$page_form <- .send_if_new(shiny::renderUI({
    page_sheets()
    copy_ver()
    id <- form_from()[[1L]]
    if (is.null(id)) return(NULL)
    if (is.na(id)) return(.page_std_ui(shiny::isolate(rv$p), t))
    pg_marks(id)
    .page_form_ui(shiny::isolate(rv$p), id, t, lang)
  }), page_marker)
  page_write <- function(p2) {
    if (is.null(p2)) return()
    rv$p <- p2
  }
  # the form's target: the report chosen, or -- in the pattern dialog -- a
  # pattern (@name) or Standard
  pg_id <- function(v) {
    if (is.null(v)) return(current())
    id <- .pg_target_id(v)
    if (!is.na(id) && !.is_pattern_id(id) && !identical(id, current())) return(NULL)
    id
  }
  shiny::observeEvent(input$pg_edit, {
    e <- input$pg_edit
    id <- pg_id(e$target)
    shiny::req(!is.null(id))
    p <- rv$p
    if (identical(e$kind, "arg")) {
      f <- .pgs_field(e$fn, e$arg)
      shiny::req(!is.null(f))
      key <- paste(e$fn, e$arg, sep = ":")
      bad <- .pgs_bad_text(f, e$value)
      # (a size that cannot be written stays typed, marked; a number is
      # written as typed, the form drawn from it marks it)
      # (and one that stops the program: where a table starts)
      held <- bad && (f$kind %in% c("pt", "inches") || f$arg %in% .pgs_flow_keys)
      pg_typed_set(id, key, if (held) e$value)
      # (its text said with it: a drawing made before this entry may have
      # taken its place)
      pg_say(id, e$fn, e$arg, if (bad) .pgs_problem_text(f, t), if (held) e$value)
      if (!held) page_write(guarded(set_page_arg(p, id, e$fn, e$arg, e$value)))
    } else if (identical(e$kind, "row") && !is.na(id)) {
      f <- .pgs_field("rtf_tables", e$arg)
      shiny::req(!is.null(f))
      bad <- .pgs_bad_text(f, e$value)
      pg_say(id, paste0("row_", e$name), e$arg, if (bad) .pgs_problem_text(f, t))
      v <- trimws(e$value %||% "")
      if (!bad) page_write(guarded(.pgs_set_row(p, id, e$name, e$arg, if (e$arg == "cont_title") {
        if (nzchar(v)) v
      } else .pgs_value(v, f$kind))))
    } else if (identical(e$kind, "line")) {
      d <- .pgs_lines(.pgs_spec(p), id, e$band)
      r <- d[d$line %in% e$line & d$from == "own", , drop = FALSE]
      parts <- list(left = NA_character_, center = NA_character_, right = NA_character_)
      if (nrow(r)) for (k in names(parts)) parts[[k]] <- r[[k]][1L]
      v <- e$value %||% ""
      parts[[e$part]] <- if (nzchar(trimws(v))) v else NA_character_
      page_write(guarded(set_page_line(p, id, e$band, e$line, parts$left, parts$center,
                                       parts$right)))
    } else if (identical(e$kind, "height")) {
      f <- .pgs_field("rtf_titles", "row_height_twips")
      bad <- .pgs_bad_text(f, e$value)
      pg_say(id, e$band, paste0(e$line, "_height"), if (bad) .pgs_problem_text(f, t))
      if (!bad) page_write(guarded(.pgs_set_line_height(p, id, e$band, e$line,
                                                        .pgs_value(e$value, f$kind))))
    } else if (identical(e$kind, "token")) {
      if (.pg_token_taken(e$name)) {
        return(notify(.pg_token_taken_msg(e$name, t), "warning"))
      }
      page_write(guarded(.pgs_set_token(p, id, e$name, .pgs_token_value(e$value))))
    } else if (identical(e$kind, "note") && !is.na(id)) {
      v <- trimws(e$value %||% "")
      page_write(guarded({
        o <- .spec_in_step(p)
        out <- o$spec$outputs[[id]]
        out$note <- if (nzchar(v)) v
        .spec_set_output(o, id, out)
      }))
    } else if (identical(e$kind, "toc") && e$name %in% c("file", "program")) {
      v <- trimws(e$value %||% "")
      page_write(guarded(if (is.na(id)) .set_row_value(p, "report", e$name, v, id) else
        .set_toc_key(p, e$name, stats::setNames(list(if (nzchar(v)) v), id))))
    } else if (identical(e$kind, "info") && !is.na(id) && !.is_pattern_id(id)) {
      v <- trimws(e$value %||% "")
      page_write(guarded(.set_report_info(p, id, e$name, if (nzchar(v)) v else NA_character_)))
    }
  })
  # (a report's own lines of a header or footer left out as a whole: given
  # back when it is taken back, while the study is open)
  band_was <- new.env()
  shiny::observeEvent(input$pg_act, {
    a <- input$pg_act
    # where a report list's token changes: the report list, step 1, the
    # report's section (the Page step's)
    if (identical(a$act, "goto")) {
      if (a$name %in% c("outputs", "ard")) go(a$name)
      return()
    }
    id <- pg_id(a$target)
    shiny::req(!is.null(id))
    p <- rv$p
    if (a$act %in% c("token_own", "token_add") &&
        .pg_token_taken(toupper(trimws(a$name %||% "")))) {
      return(notify(.pg_token_taken_msg(toupper(trimws(a$name)), t), "warning"))
    }
    if (a$act %in% c("reset", "none")) pg_typed_set(id, paste(a$fn, a$arg, sep = ":"))
    page_write(guarded(switch(a$act,
      reset = .pgs_set_arg(p, id, a$fn, a$arg, NULL),
      none = .pgs_set_arg(p, id, a$fn, a$arg, tflspec::tfl_unset()),
      # a figure's size: both fit to the page, or both its own (none)
      fig_fit = .pgs_set_arg(.pgs_set_arg(p, id, "rtf_figures", "width_twips", "fit"),
                             id, "rtf_figures", "height_twips", "fit"),
      fig_native = .pgs_set_arg(.pgs_set_arg(p, id, "rtf_figures", "width_twips", NULL),
                                id, "rtf_figures", "height_twips", NULL),
      # a line of the layers below made the target's own, to change
      own = {
        r <- .pgs_lines(.pgs_spec(p), id, a$band)
        r <- r[r$line %in% a$line, , drop = FALSE]
        .pgs_set_line(p, id, a$band, a$line, r$left, r$center, r$right)
      },
      omit = set_page_line(p, id, a$band, a$line, how = "omit"),
      drop = set_page_line(p, id, a$band, a$line, how = "drop"),
      addline = set_page_line(p, id, a$band, how = "add"),
      bandoff = {
        band_was[[paste(rv$study$path, id, a$band)]] <- .pgs_layers(.pgs_spec(p), id)$own[[a$band]]
        .pgs_set_band(p, id, a$band, tflspec::tfl_unset())
      },
      bandon = .pgs_set_band(p, id, a$band, band_was[[paste(rv$study$path, id, a$band)]]),
      up = .pgs_move_line(p, id, a$band, a$line, -1L),
      down = .pgs_move_line(p, id, a$band, a$line, 1L),
      token_own = {
        r <- .pgs_tokens(.pgs_spec(p), id)
        .pgs_set_token(p, id, a$name, r$value[r$name %in% a$name][1L] %||% "")
      },
      token_reset = .pgs_set_token(p, id, a$name, NULL),
      token_omit = .pgs_set_token(p, id, a$name, tflspec::tfl_unset()),
      token_add = {
        nm <- toupper(trimws(a$name %||% ""))
        if (!grepl("^[A-Z][A-Z0-9_]*$", nm)) {
          stop("A token's name is upper case: a letter, then letters, digits or _ (DATA_CUTOFF).",
               call. = FALSE)
        }
        .pgs_set_token(p, id, nm, trimws(a$value %||% ""))
      },
      NULL)))
  })

  output$program_state <- shiny::renderUI({
    id <- current()
    if (is.null(id)) return(NULL)
    rv$status_ver
    f <- file.path(rv$study$path, study_layout()[["programs_tfl"]],
                   report_info(rv$p, id)$program)
    st <- .program_state(rv$p, id, f)
    msg <- t(switch(st,
      missing = "No file yet. Saving writes the program below.",
      current = "The saved program is the one below.",
      todo = "The saved program is the one below (its data part is a TODO).",
      generated = "The definition has changed: saving rewrites the program as below (a program nobody edited follows the definition).",
      unwritten = "No program can be written from this definition: the saved one is of an earlier definition.",
      edited = "The saved program was edited by hand. Saving writes it again from the definition (the edited one is kept in programs/.edited/)."))
    shiny::div(class = "mb-2 small",
               shiny::span(class = if (st %in% c("edited", "unwritten")) "text-warning", msg))
  })

  # the ID the dialog up now has made its report of: OK pressed twice (the
  # second press sent before the dialog was gone) does nothing the second time
  dlg_made <- new.env(parent = emptyenv())
  ask_id <- function(title, button, value = "", type = FALSE) {
    dlg_made$id <- NULL
    # (a new report: its type first, then its ID as typed; the field shows an
    # example of the type chosen, 2-3-1-4)
    ex <- .id_examples(rv$p)
    id_ui <- shiny::tagList(
      shiny::textInput("modal_id", t("Report ID (output_id)"), value = value,
                       placeholder = if (type) ex[["table"]] else NULL),
      if (type) shiny::tags$script(shiny::HTML(sprintf(
        "$(document).off('change.rpid').on('change.rpid', 'input[name=modal_type]', function() {
           var p = %s; $('#modal_id').attr('placeholder', p[this.value] || ''); });",
        jsonlite::toJSON(ex, auto_unbox = TRUE)))))
    shiny::showModal(shiny::modalDialog(
      title = title,
      if (type) shiny::radioButtons(
        "modal_type", t("Type"),
        stats::setNames(.tfl_order, t(unname(.type_labels[.tfl_order]))),
        inline = TRUE),
      if (type) lapply(report_types(), function(k) shiny::conditionalPanel(
        sprintf("input.modal_type == '%s'", k),
        shiny::p(class = "small text-muted mt-n2", t(.type_notes[[k]])))),
      id_ui,
      # what it is made from: a template (its arguments only), or a page
      # style and a look style, the report's own cards over them (2-4-7,
      # 2-4-7-3: no choice of how, R/template_report.R)
      if (type) tpl_modal_ui(),
      if (type) shiny::textInput("modal_desc", t("Description"),
                                 width = "100%"),
      # the section: the chosen report's, as a new one usually goes beside it
      if (type) shiny::textInput(
        "modal_section", t("Section (heading)"), width = "100%",
        value = {
          s <- rv$p$outputs$section[match(current(), rv$p$outputs$output_id)]
          if (length(s) && !is.na(s)) s else ""
        },
        placeholder = t("blank: from the ID")),
      if (type && nrow(rv$p$ard$populations)) shiny::conditionalPanel(
        "output.modal_style_only", shiny::selectInput(
        "modal_pop", shiny::span(
          t("This report's population"),
          help_tip(t("The report's analysis set: one of the study's populations (spec/data.yml populations). The report's subjects are its subjects."))),
        pop_choices(), width = "100%",
        selected = {
          v <- report_population(rv$p, current() %||% "")
          if (is.na(v)) "" else v
        })),
      footer = shiny::tagList(shiny::modalButton(t("Cancel")),
                              .btn(button, "OK", class = "btn-primary")),
      easyClose = TRUE))
  }
  after_id_change <- function(p, id) {
    if (is.null(p)) return()
    dlg_made$id <- id
    rv$p <- p
    report_choose(id)
    shiny::removeModal()
    bump()
  }
  need_current <- function() {
    if (is.null(current())) notify(t("Choose a report"), "warning")
    !is.null(current())
  }
  shiny::observeEvent(input$add, ask_id(t("Add a report"), "add_ok",
                                        type = TRUE))
  .srv_keep(environment())
}
