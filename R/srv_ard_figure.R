# app_server(): ard figure -- moved from R/app.R as it was.  Run in
# app_server()'s environment (.srv_part()); what it makes is copied back
# there for the parts after it (.srv_keep()).
.srv_ard_figure <- function() {
  # -- a figure's ARD (#293): none, its own analyses, or a table's ----------
  fig_ard_ui <- function(id) {
    src <- .fig_ard_source(rv$p, id)
    o <- rv$p$outputs
    tabs <- o$output_id[vapply(o$output_id, function(x) identical(report_info(rv$p, x)$type, "table"), NA)]
    tab_lab <- stats::setNames(tabs, ifelse(is.na(o$description[match(tabs, o$output_id)]), tabs,
                                            paste(tabs, o$description[match(tabs, o$output_id)], sep = "  ")))
    gone <- src$kind == "table" && !.is_table(rv$p, src$id)
    if (gone) tab_lab <- c(stats::setNames(src$id, sprintf(t("%s (not in the study)"), src$id)), tab_lab)
    if (src$kind == "import") {
      return(shiny::div(class = "alert alert-warning py-1 small",
                        sprintf(t("%s uses an ARD taken in (%s): the analyses here are not used for it."),
                                id, src$file)))
    }
    # (a report made from a template takes its ARD from the template: nothing to pick, no button to refuse)
    tp <- .tpl_of(rv$p, id)
    if (!is.null(tp)) {
      return(shiny::div(class = "alert alert-info py-1 small",
                        sprintf(t("%s takes its ARD from its template %s."), id, tp$name)))
    }
    shiny::div(
      class = "card card-body py-2 mb-2",
      shiny::h6(class = "mb-1", with_tip(t("Numbers from an ARD (optional)"),
        t("Only when the figure prints numbers of an analysis -- a KM median, a forest plot's hazard ratios: its own analyses, or a table's ARD. Most figures need none."))),
      shiny::div(class = "d-flex flex-wrap gap-3 align-items-end",
        shiny::radioButtons(
          "fig_ard_kind", with_tip(t("This figure's ARD"),
            sprintf(t("Where the numbers it prints come from (step %s: \"A number from the ARD\", \"Statistics from the ARD\"). The program puts it in `ard`."), .step_no("content"))),
          inline = TRUE, selected = src$kind,
          choices = stats::setNames(c("none", "own", "table"),
                                    c(t("None: the figure reads its data"),
                                      t("Its own analyses (below, as a table's)"),
                                      t("A table's ARD")))),
        if (src$kind == "table") shiny::selectInput(
          "fig_ard_table", t("The table"), choices = tab_lab,
          selected = src$id, width = "26rem")),
      if (gone) shiny::div(class = "alert alert-danger py-1 small mt-2",
        sprintf(t("%s is not a table of the study (deleted, or renamed by hand): choose another, or the figure's program stops."), src$id))
      else if (src$kind == "table") fig_ard_table_view(id, src$id))
  }
  # a table's ARD as the figure reads it: its analyses and the statistics
  # its ARD has (made)
  fig_ard_table_view <- function(id, tb) {
    rv$ard_ver
    an <- ard_rows(rv$p, "analyses", tb)
    rows <- tryCatch(study_ard_rows(rv$study, tb), error = function(e) NULL)
    tbl <- if (nrow(an)) data.frame(
      analysis = an$analysis_id,
      label = ifelse(is.na(an$label), "", an$label),
      statistics = vapply(an$analysis_id, function(a) {
        if (is.null(rows) || !nrow(rows)) return(t("(not made yet)"))
        # by variable (not cards' own ..name.. rows)
        k <- rows$analysis_id == a & !grepl("^[.][.]", rows$variable)
        v <- unique(rows$variable[k])
        paste(vapply(v, function(x) paste0(x, ": ", paste(unique(rows$stat_name[k & rows$variable == x]),
                                                            collapse = ", ")), ""),
              collapse = "; ")
      }, ""),
      stringsAsFactors = FALSE) else NULL
    shiny::div(
      class = "small mt-1",
      if (is.null(tbl)) shiny::p(class = "text-muted mb-1", sprintf(t("%s has no analyses yet."), tb))
      else shiny::tags$table(
        class = "table table-sm mb-1",
        shiny::tags$thead(shiny::tags$tr(lapply(c(t("Analysis"), t("Label"), t("In its ARD (variable: statistic)")),
                                               shiny::tags$th))),
        shiny::tags$tbody(lapply(seq_len(nrow(tbl)), function(i) shiny::tags$tr(
          shiny::tags$td(tbl$analysis[i]), shiny::tags$td(tbl$label[i]),
          shiny::tags$td(class = "text-break", tbl$statistics[i]))))),
      shiny::div(class = "d-flex gap-2 align-items-center",
        shiny::span(class = "text-muted", sprintf(t("The statistics are %s's: add one to its analysis (its step %s) to print it here."), tb, .step_no("ard"))),
        .btn("fig_ard_open", sprintf(t("Open %s"), tb), class = "btn-sm btn-outline-secondary py-0")))
  }
  # (a report that takes its content from a template, or in a shared file, says why not)
  put_source <- function(id, source) {
    p <- guarded(set_fig_ard_source(rv$p, id, source))
    if (!is.null(p)) rv$p <- p
  }
  shiny::observeEvent(input$fig_ard_kind, {
    id <- current()
    shiny::req(id, identical(report_kind(), "figure"))
    src <- .fig_ard_source(rv$p, id)
    k <- input$fig_ard_kind
    if (identical(k, src$kind)) return()
    if (identical(k, "table")) {
      o <- rv$p$outputs$output_id
      tabs <- o[vapply(o, function(x) identical(report_info(rv$p, x)$type, "table"), NA)]
      if (!length(tabs)) {
        shiny::showNotification(t("The study has no table yet."), type = "warning")
        return()
      }
      # a table whose ARD has a KM fit first, for a KM figure; else the first
      an <- rv$p$ard$analyses
      km <- an$output_id[!is.na(an$code) & grepl("ard_survival_survfit", an$code, fixed = TRUE)]
      tb <- c(intersect(km, tabs), tabs)[1L]
      put_source(id, paste0("table:", tb))
    } else {
      put_source(id, if (identical(k, "none")) NULL else k)
    }
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$fig_ard_table, {
    id <- current()
    shiny::req(id, identical(report_kind(), "figure"))
    src <- .fig_ard_source(rv$p, id)
    if (identical(src$kind, "table") && !identical(src$id, input$fig_ard_table)) {
      put_source(id, paste0("table:", input$fig_ard_table))
    }
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$fig_ard_open, {
    src <- .fig_ard_source(rv$p, current())
    if (identical(src$kind, "table")) shiny::updateSelectInput(session, "target", selected = src$id)
  })

  output$report_head <- shiny::renderUI({
    id <- current()
    if (is.null(id)) return(NULL)
    o <- rv$p$outputs
    d <- o$description[match(id, o$output_id)]
    # its review's counts, each a way to the Check tab (that report, that
    # level)
    cn <- review_counts()
    k <- if (!is.null(cn)) match(id, cn$output_id) else NA
    counts <- if (!is.na(k)) {
      parts <- lapply(names(.review_level_words), function(l) {
        n <- cn[[l]][k]
        if (!n) return(NULL)
        shiny::tags$a(
          href = "#", class = paste("small", .review_level_text_class[[l]]),
          onclick = sprintf("Shiny.setInputValue('review_goto', {id: %s, level: '%s', n: Math.random()}, {priority: 'event'}); return false;",
                            jsonlite::toJSON(id, auto_unbox = TRUE), l),
          .review_count(n, l, t))
      })
      parts <- Filter(Negate(is.null), parts)
      if (length(parts)) shiny::span(
        class = "ms-2", title = t("What was found in this report: a click shows its items"),
        lapply(seq_along(parts), function(i)
          if (i > 1L) shiny::tagList(shiny::span(class = "text-muted small", " \u00b7 "),
                                     parts[[i]]) else parts[[i]]))
    }
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-baseline my-2", `data-rp-head` = id,
      shiny::strong(id),
      shiny::span(class = "badge text-bg-light border",
                  t(unname(.type_labels[report_kind()]))),
      # a template report's template, on every step: a click goes to its
      # card (#440)
      tpl_head_link(id),
      if (!is.na(d)) shiny::span(class = "text-muted small", d),
      counts)
  })

  # -- what the ARD says ---------------------------------------------------
  meta_of <- function(id) {
    rv$ard_ver
    # the study it is (a save gives rv$study anew: the same study)
    study_open()
    if (!has_study() || is.null(id)) return(NULL)
    # (a builder part's: its report's ARD)
    id <- .part_parent(id)
    .meta_with_hierarchy(ard_info(shiny::isolate(rv$study), id), shiny::isolate(rv$p), id)
  }
  meta_now <- shiny::reactive({
    rv$ard_ver
    if (!has_study()) return(NULL)
    id <- current()
    if (!is.null(id)) return(meta_of(id))
    .merge_meta(lapply(rv$p$outputs$output_id, meta_of))
  })

  # -- sheet grids -------------------------------------------------------
  # (the report sheets' grids again when step 3's form writes them: a grid
  # drawn before cannot write over it)
  page_ver <- shiny::reactiveVal(0L)
  # each grid's rows as it holds them, and by grid and report the typed rows
  # that cannot be placed yet (no report, no key)
  shown <- new.env(parent = emptyenv())
  pending <- new.env(parent = emptyenv())
  shiny::observeEvent(study_open(), rm(list = ls(pending), envir = pending))
  renumbered <- shiny::reactiveVal(0L)
  for (sheet in setdiff(c(table_sheets(), report_sheets()), "codelists")) local({
    sh <- sheet
    out_id <- paste0("hot_", sh)
    key <- shiny::reactive(paste(sh, input$target, rv$ver, rv$ard_ver,
                                 if (sh %in% report_sheets()) page_ver(), renumbered(),
                                 sep = "|"))
    output[[out_id]] <- rhandsontable::renderRHandsontable({
      shiny::req(has_study())
      # (the page's sheets: drawn while their box is open, as the rows are
      # then; closed, the grid is taken away and no old one is left)
      if (sh %in% report_sheets()) shiny::req(isTRUE(input$page_sheets_open))
      tg <- target()
      d <- .grid_rows(shiny::isolate(rv$p), sh, tg)
      # (and the rows typed with no report or key yet)
      d <- rbind(d, pending[[paste(sh, tg)]][names(d)])
      shown[[sh]] <- d
      # (cells with a hint, some shown only: counted on the columns drawn)
      hints <- .grid_hints(sh, d, t, shiny::isolate(rv$p))
      if (!identical(tg, "") && !is.null(hints)) hints$col <- hints$col - 1L
      if (!identical(tg, "")) d$output_id <- NULL
      ch <- .std_choices(sh)
      gc <- grid_choices(sh, meta_now())
      for (cn in names(gc)) ch[[cn]] <- unique(c(gc[[cn]], ch[[cn]]))
      grids_drawn()
      # (Study defaults: the sheets hold reports only, tflspec#1078 -- a look
      # sheet is shown, not typed into; of the report sheet, its settings)
      .grid(d, sh, key(), ch, read_only = .study_rows_read_only(sh, names(d), tg),
            hints = hints)
    })
    shiny::observeEvent(input[[out_id]], {
      h <- input[[out_id]]
      if (is.null(h$changes$changes) &&
          !h$changes$event %in% c("afterCreateRow", "afterRemoveRow")) return()
      if (.grid_old(h, key(), notify, t)) return()
      d <- read_grid(h)
      if (is.null(d)) return()
      # (a look sheet takes no study row: the study's look is its copy of its
      # series, the Page tab)
      ro <- .study_rows_read_only(sh, names(d), target())
      if (length(ro) && all(names(d) %in% ro)) return()
      tg <- target()
      # (rows as they were drawn, sent back with no edit: nothing to write)
      if (!identical(tg, "")) d$output_id <- rep(tg, nrow(d))
      if (identical(.normalize_sheet(.drop_blank_rows(d), sh),
                    .normalize_sheet(shown[[sh]], sh))) return()
      w <- grid_write(.grid_write(rv$p, sh, tg, d))
      if (is.null(w)) return()
      pending[[paste(sh, tg)]] <- w$pending
      shown[[sh]] <- .normalize_sheet(.drop_blank_rows(d), sh)
      if (!identical(w$p, rv$p)) rv$p <- w$p
      # (a line given its number: drawn again, to show it)
      if (isTRUE(w$numbered)) renumbered(renumbered() + 1L)
      # the table's builder shows the sheets: drawn again from them
      if (sh %in% table_sheets() && identical(active_page(), "builder")) {
        rv$bver <- rv$bver + 1L
      }
    })
    inherited <- shiny::reactive({
      id <- current()
      if (is.null(id)) return(NULL)
      d <- inherited_rows(rv$p, sh, id)
      if (!nrow(d)) return(NULL)
      d$output_id <- NULL
      d[, colSums(!is.na(d)) > 0, drop = FALSE]
    })
    output[[paste0("inh_", sh)]] <- shiny::renderUI({
      d <- inherited()
      # the header: the study's (one for every report, its words
      # the report's tokens), or the report's own -- a copy of the study's
      band <- if (identical(sh, "header") && !is.null(current())) {
        rv$ver
        own <- nrow(sheet_rows(rv$p, sh, current())) > 0L
        shiny::div(
          class = "d-flex flex-wrap gap-2 align-items-center mt-2 small",
          if (own) shiny::tagList(
            shiny::span(t("This report has a header of its own.")),
            .btn(paste0("band_study_", sh), t("Back to the study's"),
                 class = "btn-sm btn-outline-secondary py-0"))
          else shiny::tagList(
            shiny::span(with_tip(t("The study's (its values: this report's values to insert)"),
                                 t("Every report has the study's header; what changes from report to report ({OUTPUT_LABEL}, {OUTPUT_TITLE}, {OUTPUT_POPULATION}) is in the tokens tab."))),
            if (!is.null(d)) .btn(paste0("band_own_", sh), t("A header of this report's own"),
                                  class = "btn-sm btn-outline-secondary py-0")))
      }
      if (is.null(d)) return(band)
      shiny::tagList(
        band,
        shiny::tags$details(
          class = "mt-2 small", open = NA,
          shiny::tags$summary(sprintf(
            t("Inherited from the study standard (%d rows; edit them under Study standard)"),
            nrow(d))),
          shiny::div(class = "rp-inherited",
                     shiny::tableOutput(paste0("inh_tbl_", sh)))))
    })
    if (identical(sh, "header")) {
      # a copy of the study's lines, to edit for this report
      shiny::observeEvent(input[[paste0("band_own_", sh)]], {
        d <- inherited_rows(rv$p, sh, current())
        if (!nrow(d)) return()
        guarded(rv$p <- .grid_write(rv$p, sh, current(), d)$p)
        bump()
      })
      shiny::observeEvent(input[[paste0("band_study_", sh)]], {
        guarded(rv$p <- .grid_write(rv$p, sh, current(),
                                    .grid_rows(rv$p, sh, current())[0L, , drop = FALSE])$p)
        bump()
      })
    }
    output[[paste0("inh_tbl_", sh)]] <- shiny::renderTable(
      inherited(), na = "", striped = TRUE, spacing = "xs")
    output[[paste0("help_", sh)]] <- DT::renderDT(
      .help_table(sh), rownames = FALSE,
      options = list(dom = "t", paging = FALSE, ordering = FALSE))
  })
  for (sh in c("datasets", "populations")) local({
    sheet <- sh
    output[[paste0("help_ard_", sheet)]] <- DT::renderDT(
      .help_table(sheet), rownames = FALSE,
      options = list(dom = "t", paging = FALSE, ordering = FALSE))
  })
  # step 2's table: its code lists are at the top of its data step
  shiny::observeEvent(input$cl3_open, go("adata"))
  output$type_note <- shiny::renderUI({
    id <- current()
    if (is.null(id)) return(NULL)
    type <- report_info(rv$p, id)$type
    if (identical(type, "table")) return(NULL)
    shiny::div(class = "alert alert-info py-2 small",
               sprintf(t("%s is a %s: the table definition is for Tables (a %s is made in its data code)."),
                       id, .type_labels[[type]], .type_labels[[type]]))
  })

  # -- input assistance ------------------------------------------------------
  # above the sheets: what the ARD says, and reading it again
  output$assist <- shiny::renderUI({
    id <- current()
    if (is.null(id)) {
      return(shiny::span(class = "small text-muted",
                         t("Choose a report on the left to fill its rows from its ARD and from presets.")))
    }
    st <- report_ard_state(id)
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-center",
      shiny::strong("ARD"),
      shiny::span(class = paste("small", if (st$need) "text-muted"), st$text),
      preview_button("fetch2", current(), "btn-sm btn-outline-primary"),
      help_tip(t(.preview_tip)))
  })
  # the preview's ARD of a report: missing, outdated, current
  # (ard_preview_state(): what it was made from against now)
  preview_state <- function(id) {
    rv$ard_ver
    rv$p
    if (is.null(id) || !has_study()) return(NA_character_)
    tryCatch(ard_preview_state(shiny::isolate(current_study()), id),
             error = function(e) NA_character_)
  }
  # A report an official run has made, with nothing changed since (its mark in
  # the report list), and no preview of it here yet: said, with the way to
  # the run's RTF, in place of "no ARD yet".  NULL otherwise
  run_made <- function(id) {
    d <- list_rows()
    identical(d$state[match(id %||% NA_character_, d$output_id)], "ok")
  }
  run_made_note <- function(id) {
    if (!isTRUE(run_made(id))) return(NULL)
    at <- shiny::isolate(.latest_ok(current_study(), id))$finished[1L]
    if (is.na(at)) return(NULL)
    open <- if (isTRUE(app_local())) shiny::tags$a(
      href = "#", class = "ms-1 rp-run-open", `data-id` = id,
      onclick = "Shiny.setInputValue('status_open', this.dataset.id, {priority: 'event'}); return false;",
      t("Open the RTF of this run"))
    shiny::div(class = "small text-muted rp-run-made",
               sprintf(t("This report has been run (%s). Update preview makes its preview here, from the definition as it is now."),
                       format(at, "%Y-%m-%d %H:%M")), open)
  }
  # Update preview, and when it would make the ARD, why: none yet, or
  # outdated (its mark beside it); current: the button only redraws
  preview_button <- function(input_id, id, class = "btn-sm btn-primary") {
    # (a template report with a required value empty: no ARD to make yet --
    # the button held, no mark; the panes say what is empty, 2-4-1)
    if (length(tpl_missing_items(id))) {
      return(htmltools::tagAppendAttributes(.btn(input_id, t("Update preview"), class = class), disabled = NA))
    }
    st <- preview_state(id)
    mark <- switch(st %||% "",
      missing = shiny::span(class = "badge text-bg-secondary rp-pv-mark",
                            if (isTRUE(run_made(id))) t("Not previewed yet") else t("No ARD yet")),
      outdated = shiny::span(class = "badge text-bg-warning rp-pv-mark", t("ARD outdated")),
      NULL)
    shiny::span(class = "d-inline-flex align-items-center gap-1",
                .btn(input_id, t("Update preview"), class = class), mark)
  }
  # A report's ARD in one word -- not made, outdated (its definition has
  # changed), made (when), error -- and whether a Preview is wanted.
  report_ard_state <- function(id) {
    m <- meta_of(id)
    s <- tryCatch(ard_state(), error = function(e) NULL)
    state <- if (!is.null(s) && id %in% s$output_id)
      s$state[match(id, s$output_id)] else NA_character_
    if (is.null(m) && (is.na(state) || state != "error")) state <- "not built"
    if (is.na(state)) state <- "built"
    text <- switch(state,
      `not built` = t("Not made"),
      outdated = t("Outdated: the ARD definition has changed since it was made"),
      error = t("Error: its program failed (Data > Study ARD)"),
      sprintf(t("Made %s: %d keys, %d variables, statistics %s"),
              m$fetched, length(m$keys), nrow(m$variables),
              paste(m$stats, collapse = ", ")))
    list(state = state, need = !identical(state, "built"),
         text = text)
  }

  # each assisted tab's own help, above its grid
  assist_box <- function(...) {
    if (is.null(current())) return(NULL)
    shiny::div(class = "rp-assist border rounded p-2 mb-2", ...)
  }
  output$assist_tables <- shiny::renderUI(assist_box(
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-center",
      .btn("fill_tables", t("Fill table roles")),
      shiny::span(class = "small text-muted",
                  t("From the ARD: the column key, and the hierarchy (rows, label, sort) or group = variable. Blank cells only.")))))
  output$assist_variables <- shiny::renderUI(assist_box(
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-center",
      .btn("fill_vars", t("Fill variables and levels")),
      shiny::span(class = "small text-muted",
                  t("From the ARD and the source data: a row per column key and analysis variable, with levels in order, label and order. Blank cells only.")))))
  output$assist_cells <- shiny::renderUI({
    m <- meta_of(current())
    vars <- if (!is.null(m)) m$variables$variable else character()
    assist_box(
      shiny::div(
        class = "d-flex flex-wrap gap-2 align-items-end",
        shiny::selectInput("cell_preset", t("Cell preset"),
                           names(cell_presets()), width = "360px"),
        shiny::selectInput(
          "cell_var", t("for"),
          c(stats::setNames("", t("every variable of its kind")),
            stats::setNames(vars, vars)),
          width = "240px"),
        .btn("add_cells", t("Add cells"), class = "btn-sm mb-3")),
      shiny::div(class = "small", shiny::tableOutput("preview_cells")))
  })
  output$preview_cells <- shiny::renderTable({
    shiny::req(input$cell_preset %in% names(cell_presets()))
    d <- cell_presets()[[input$cell_preset]]
    if (!is.null(input$cell_var) && nzchar(input$cell_var)) {
      d$variable <- input$cell_var
    }
    m <- meta_of(current())
    if (!is.null(m)) {
      d$ARD <- vapply(d$template, function(z) {
        miss <- .missing_stats(z, m$stats)
        if (length(miss)) paste(t("missing:"), paste(miss, collapse = ", "))
        else "\u2713"
      }, "")
    }
    d
  }, na = "", spacing = "xs")
  output$assist_col_header <- shiny::renderUI(assist_box(
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-end",
      {
        # the presets that fit this report (all, for the study defaults)
        id <- current()
        m <- if (!is.null(id)) meta_of(id)
        hp <- if (is.null(m)) header_presets() else NULL
        ch <- if (is.null(m)) names(hp) else .header_preset_choices(
          length(m$hierarchy) > 0L, .key_label(m, m$by[1L]))
        shiny::selectInput("header_preset", t("Column header preset"), ch,
                           width = "300px")
      },
      .btn("add_header", t("Set column header"), class = "btn-sm mb-3"),
      shiny::span(class = "small text-muted mb-3",
                  t("Replaces this report's column header rows."))),
    shiny::div(class = "small", shiny::tableOutput("preview_header"))))
  output$preview_header <- shiny::renderTable({
    shiny::req(input$header_preset %in% names(header_presets()))
    d <- header_presets()[[input$header_preset]]
    d$text <- gsub("\n", " / ", d$text, fixed = TRUE)
    d
  }, na = "", spacing = "xs")
  after_fill <- function(p, what, sheet) {
    if (is.null(p)) return()
    n <- attr(p, "changed")
    attr(p, "changed") <- NULL
    rv$p <- p
    bump()
    notify(if (is.null(n)) sprintf(t("%s: done"), what) else
      sprintf(t("%s: %d rows added or filled"), what, n))
    if (identical(sheet, "codelists")) go("adata") else
      bslib::nav_select("table_sheet", sheet)
  }
  need_meta <- function() {
    m <- meta_of(current())
    if (is.null(m)) {
      notify(t("Update preview first: it makes this table's ARD."), "warning")
    }
    m
  }
  shiny::observeEvent(input$fill_vars, {
    m <- need_meta()
    if (is.null(m)) return()
    after_fill(guarded(fill_variables(rv$p, current(), m)), "variables",
               "variables")
  })
  shiny::observeEvent(input$fill_tables, {
    m <- need_meta()
    if (is.null(m)) return()
    after_fill(guarded(fill_tables(rv$p, current(), m)), "tables", "tables")
  })
  shiny::observeEvent(input$add_cells, {
    if (is.null(current())) return()
    m <- meta_of(current())
    tpl <- cell_presets()[[input$cell_preset]]$template
    miss <- if (!is.null(m)) .missing_stats(tpl, m$stats) else character()
    after_fill(guarded(add_preset(rv$p, current(), input$cell_preset,
                                  variable = input$cell_var)),
               "cells", "cells")
    if (length(miss)) {
      notify(sprintf(t("The ARD has no %s: add it to the ARD code, or edit the template."),
                     paste(miss, collapse = ", ")), "warning")
    }
  })
  shiny::observeEvent(input$add_header, {
    if (is.null(current())) return()
    after_fill(guarded(add_preset(rv$p, current(), input$header_preset)),
               "col_header", "col_header")
  })
  # Update preview (#428): the one action that makes a report's ARD for its
  # preview, the same from the ARD, Tables and Reports tabs -- only when it
  # is needed: none kept yet, or what it is made from has changed since
  # (ard_preview_state()).  It is made in an R of its own, in a folder of
  # its own (fetch_ard()): the report's ARD file (output/ard/report/) is not
  # written, and the study is not saved for it.  Then the builder's choices
  # and the preview are read again, and the report's ARD is shown on the
  # ARD tab.  The study ARD is made by the official run (and a hand run of
  # a program), not from here.
  do_preview <- function(id = current(), force = FALSE) {
    if (is.null(id)) return(notify(t("Choose a report"), "warning"))
    has_an <- any(rv$p$ard$analyses$output_id %in% id)
    is_report <- id %in% rv$p$outputs$output_id
    if (!has_an && !is_report) {
      return(notify(sprintf(t("%s has no analyses in the ARD definition."), id),
                    "warning"))
    }
    # (a template report with a required value empty -- demog with no
    # population: its card's alert says it; no ARD run that can only fail
    # with an error note that stays.  One tflspec finds empty -- demog's
    # variables -- said in the note a save's error of it is in: one note)
    miss <- if (is_report) .tpl_missing_report(rv$p, id) else character()
    if (length(miss)) {
      if (!is.null(attr(miss, "rule"))) {
        notify(.tpl_missing_say(miss, t), "error", .tpl_args_note)
      } else {
        notify(.tpl_missing_say(miss, t), "warning")
      }
      return(invisible(FALSE))
    }
    # (a value a rule of the template refuses: the rule's words, as its card
    # and a save say it; the run could only fail for want of the ARD)
    refused <- if (is_report) .tpl_refused(rv$p, id)
    if (!is.null(refused)) {
      notify(.error_view(refused$text, t), "error", .tpl_args_note)
      return(invisible(FALSE))
    }
    if (has_an && !is.null(ard_valid())) {
      notify(t("Correct the ARD definition first."), "warning")
      return(invisible(FALSE))
    }
    # a report with no ARD (a figure or a listing that reads its data
    # itself): nothing to make, and no error -- the ARD tab says so
    if (is_report && !has_an && !.report_uses_ard(rv$p, id)) {
      ard_res(list(scope = id, none = TRUE))
      rv$ard_ver <- rv$ard_ver + 1L
      return(invisible(TRUE))
    }
    s <- current_study()
    t0 <- Sys.time()
    # (analyses not in the report list: their ARD made to be seen, alone)
    if (!is_report) {
      r <- NULL
      shiny::withProgress(message = sprintf(t("Preview of %s"), id),
                          r <- guarded(run_ard(s, id)))
      if (is.null(r)) return(invisible(FALSE))
      if (is.null(r$ard)) {
        ard_res(list(scope = id, error = r$error))
        return(invisible(FALSE))
      }
      ard_res(list(ard = r$ard, scope = id, seconds = r$seconds))
      notify(sprintf(t("%s is not in the Report list: its ARD is shown, no table is made from it."), id),
             "warning")
      return(invisible(TRUE))
    }
    state <- ard_preview_state(s, id)
    m <- NULL
    if (identical(state, "current") && !isTRUE(force)) {
      m <- ard_info(s, id)
    } else {
      n_an <- sum(rv$p$ard$analyses$output_id %in% id)
      err <- NULL
      shiny::withProgress(
        message = sprintf(t("Preview of %s"), id),
        detail = if (has_an) sprintf(t("making its ARD (%d analyses, in its own R process)"), n_an) else
          t("running its data code (in its own R process)"),
        m <- tryCatch(fetch_ard(s, id), error = function(e) {
          err <<- e
          NULL
        }))
      if (is.null(m)) {
        # (a package the report's programs need and the computer lacks: said
        # by name, as the run says it, not as the program's own error; looked
        # for only now that the ARD failed, so a preview that works pays nothing)
        need <- tryCatch(.need_report_pkgs(rv$p, id, lang = tflplanner_language()), error = function(e) e)
        if (inherits(need, "tflplanner_need_pkg")) err <- need
        msg <- .error_text(err, t)
        ard_res(list(scope = id, error = paste(c(msg, err$detail), collapse = "\n\n")))
        ard_preview_out(list(id = id, text = strsplit(err$detail %||% msg, "\r?\n")[[1L]]))
        notify(paste(t("The preview's ARD could not be made:"), msg), "error")
        rv$ard_ver <- rv$ard_ver + 1L
        return(invisible(FALSE))
      }
      ard_preview_out(list(id = id, text = strsplit(m$log %||% "", "\r?\n")[[1L]]))
    }
    rv$ard_ver <- rv$ard_ver + 1L
    a <- ard_raw(s, id, rows = TRUE) %||% ard_raw(s, id)
    if (!is.null(a)) {
      ard_res(list(ard = a, scope = id,
                   seconds = as.numeric(difftime(Sys.time(), t0, units = "secs"))))
    }
    if (!is.null(m$error)) {
      notify(paste(t("The ARD was read, but normalize and rework failed:"),
                   m$error), "warning")
    } else if (identical(state, "current") && !isTRUE(force)) {
      notify(sprintf(t("Preview of %s: its ARD is up to date (not made again)."), id))
    } else {
      # (what was made, in the person's terms: its rows and the time; the
      # ARD's key and variable counts said little, #1186)
      notify(sprintf(t("Preview of %s: its ARD is made (%d rows, %.1f s)."), id,
                     NROW(a), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
    }
    invisible(TRUE)
  }
  .srv_keep(environment())
}
