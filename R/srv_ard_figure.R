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
      o <- output_ids(rv$p)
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
    # the last check's counts of it, each a way to the Check tab (that report,
    # that level); none known is said, not left out
    cn <- review_counts()
    k <- if (!is.null(cn)) match(id, cn$output_id) else NA
    counts <- if (is.na(k)) {
      shiny::span(class = "ms-2 text-muted small", title = t(.count_unknown_words), t("Not checked"))
    } else {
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
      if (!length(parts)) {
        shiny::span(class = "ms-2 text-muted small", .review_count(0L, "error", t))
      } else shiny::span(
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
  # -- column help of the ARD's sheets ---------------------------------
  for (sh in c("datasets", "populations")) local({
    sheet <- sh
    # (the R of a dataset is no column of the list: ADaM pre-processing has it)
    output[[paste0("help_ard_", sheet)]] <- DT::renderDT({
      h <- .help_table(sheet)
      if (sheet == "datasets") h[!h$column %in% "then", , drop = FALSE] else h
    }, rownames = FALSE,
      options = list(dom = "t", paging = FALSE, ordering = FALSE))
  })
  # step 2's table: its code lists are at the top of its data step
  shiny::observeEvent(input$cl3_open, go("adata"))
  # -- the Spec tab of a table: what its ARD says ----------------------------
  output$assist <- shiny::renderUI({
    id <- current()
    if (is.null(id)) return(NULL)
    st <- report_ard_state(id)
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-center",
      shiny::strong("ARD"),
      shiny::span(class = paste("small", if (st$need) "text-muted"), st$text))
  })
  # the preview's ARD of a report: missing, outdated, current
  # (ard_preview_state(): what it was made from against now)
  # (the current report's, asked for by its table, its step and its Trial run
  # line: worked out once)
  preview_state <- function(id) {
    if (!is.null(id) && identical(id, shiny::isolate(current()))) return(preview_state_now())
    preview_state_of(id)
  }
  preview_state_now <- shiny::reactive(preview_state_of(current()))
  preview_state_of <- function(id) {
    rv$ard_ver
    # (at each edit, whatever it was of: a data, setup or program file changed
    # outside meanwhile is found too)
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
               sprintf(t("This report has been run (%s). Trial run makes its preview here, from the definition as it is now."),
                       format(at, "%Y-%m-%d %H:%M")), open)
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

  # Trial run (#428): the one action that makes a report's ARD for its
  # preview, the same from the ARD, Tables and Reports tabs -- only when it
  # is needed: none kept yet, or what it is made from has changed since
  # (ard_preview_state()).  It is made in an R of its own, in a folder of
  # its own (fetch_ard()): the report's ARD file (output/ard/report/) is not
  # written, and the study is not saved for it.  Then the builder's choices
  # and the preview are read again, and the report's ARD is shown on the
  # ARD tab.  The study ARD is made by the official run (and a hand run of
  # a program), not from here.
  # An ARD to be made is started and not waited for: list(job, done) then,
  # `done(m, err)` the rest once .rscript_going(job$w) is FALSE, `m` and `err`
  # what .fetch_ard_end(job) gave.  Else TRUE, or FALSE when there is none.
  do_preview <- function(id = current()) {
    if (is.null(id)) return(notify(t("Choose a report"), "warning"))
    has_an <- any(rv$p$ard$analyses$output_id %in% id)
    # (a template report with a required value empty -- demog with no
    # population: its card's alert says it; no ARD run that can only fail
    # with an error note that stays.  One tflspec finds empty -- demog's
    # variables -- said in the note a save's error of it is in: one note)
    miss <- .tpl_missing_report(rv$p, id)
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
    refused <- .tpl_refused(rv$p, id)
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
    if (!has_an && !.report_uses_ard(rv$p, id)) {
      ard_res(list(scope = id, none = TRUE))
      rv$ard_ver <- rv$ard_ver + 1L
      return(invisible(TRUE))
    }
    s <- current_study()
    t0 <- Sys.time()
    if (identical(ard_preview_state(s, id), "current")) {
      return(preview_made(id, s, ard_info(s, id), NULL, t0, fresh = FALSE))
    }
    err <- NULL
    job <- tryCatch(.fetch_ard_start(s, id), error = function(e) {
      err <<- e
      NULL
    })
    if (is.null(job)) return(preview_made(id, s, NULL, err, t0))
    list(job = job, done = function(m, err) preview_made(id, s, m, err, t0))
  }
  # what the builder shows of a report's ARD is read again: at once when that
  # report is on the screen, else when it is chosen again (nothing of the
  # report now on the screen is worked out or drawn for another's)
  preview_unread <- character()
  preview_read <- function(id) {
    if (identical(id, shiny::isolate(current()))) {
      rv$ard_ver <- shiny::isolate(rv$ard_ver) + 1L
    } else {
      preview_unread <<- union(preview_unread, id)
    }
  }
  # (why a preview failed whose report was left meanwhile: shown when it is
  # opened again)
  preview_failed <- list()
  preview_say_failed <- function(x) {
    ard_res(x[c("scope", "error")])
    ard_preview_out(list(id = x$scope, text = x$text))
  }
  shiny::observeEvent(list(study_open(), rv$discard_ver), preview_failed <<- list(), ignoreInit = TRUE)
  shiny::observeEvent(current(), {
    if (!is.null(x <- preview_failed[[current()]])) {
      preview_failed[[current()]] <<- NULL
      preview_say_failed(x)
    }
    if (current() %in% preview_unread) {
      preview_unread <<- setdiff(preview_unread, current())
      rv$ard_ver <- rv$ard_ver + 1L
    }
  }, priority = 10)
  # ... the rest of do_preview(), once report `id`'s ARD is there (`m`, its
  # meta) or could not be made (`err`); `fresh`: made now, not one kept
  preview_made <- function(id, s, m, err, t0, fresh = TRUE) {
    here <- identical(id, shiny::isolate(current()))
    # (a note about another report than the one on the screen names it)
    of <- if (!here) paste0(id, ": ")
    preview_failed[[id]] <<- NULL
    if (is.null(m)) {
      # (a package the report's programs need and the computer lacks: said
      # by name, as the run says it, not as the program's own error; looked
      # for only now that the ARD failed, so a preview that works pays nothing)
      need <- tryCatch(.need_report_pkgs(rv$p, id, lang = tflplanner_language()), error = function(e) e)
      if (inherits(need, "tflplanner_need_pkg")) err <- need
      msg <- .error_text(err, t)
      x <- list(scope = id, error = paste(c(msg, err$detail), collapse = "\n\n"),
                text = strsplit(err$detail %||% msg, "\r?\n")[[1L]])
      if (here) preview_say_failed(x) else preview_failed[[id]] <<- x
      notify(paste0(of, t("The preview's ARD could not be made:"), " ", msg), "error")
      preview_read(id)
      return(invisible(FALSE))
    }
    if (here) ard_preview_out(list(id = id, text = strsplit(m$log %||% "", "\r?\n")[[1L]]))
    # (with the ARD kept: nothing of it is new, so no card is drawn again, but
    # a preview that failed is tried again)
    if (fresh || (here && !is.null(shiny::isolate(preview())$error))) preview_read(id)
    a <- ard_raw(s, id, rows = TRUE) %||% ard_raw(s, id)
    if (!is.null(a) && here) {
      ard_res(list(ard = a, scope = id,
                   seconds = as.numeric(difftime(Sys.time(), t0, units = "secs"))))
    }
    if (!is.null(m$error)) {
      notify(paste0(of, t("The ARD was read, but normalize and rework failed:"), " ", m$error), "warning")
    } else if (!fresh) {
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
