# ============================================================================
#  The AI drafts tab: the module's server (split from R/ai_draft_ui.R)
#  ai_server(): the three steps' reactive logic.  The UI (ai_ui()) and the
#  tab's CSS / JS stay in R/ai_draft_ui.R.
# ============================================================================

# The module's server.  `rv` the app's values (rv$study: the study open);
# `has_study()`, `dirty()` (unsaved changes), `reload_now()` (the study
# read again from its files; FALSE when it was not), `adopt(study)` (a new
# study registered: listed and opened), `open_report(id)` (a report in
# Make a report), `go(where)` (a top tab), `notify(msg, type)`,
# `guarded(expr)` the app's.  Gives list(requests, collected, prepared,
# text) (the tests read them).
#' @noRd
ai_server <- function(id, rv, has_study, dirty, reload_now, adopt, open_report, go, notify,
                      guarded, lang = "en") {
  shiny::moduleServer(id, function(input, output, session) {
    t <- function(x) tr(x, lang)
    ns <- session$ns
    # the study's folder: a save makes a new copy of the study, not a new folder
    path <- shiny::reactive(if (has_study()) rv$study$path else NULL)
    ver <- shiny::reactiveVal(0L)
    collected <- shiny::reactiveVal(NULL)
    # (a dialog closed: the page's waiting note taken away)
    browse_done <- function(x) {
      session$sendCustomMessage("ai-browse-done", TRUE)
      x
    }
    # step 4: the list and the copying (R/ai_list_ui.R), read once step 4 is opened
    ai_list_server(input, output, session, path, ver, reload_now, notify, guarded, t, dirty = dirty,
                   levels = function() collected()$reports, shown = .ai_list_opened(input))
    # the look of past reports (R/ai_style_ui.R)
    ai_style_server(input, output, session, notify, guarded, t)
    # step 0: the API connections and the study's (R/ai_settings_ui.R)
    ai_settings_server(input, output, session, path, ver, reload_now, dirty, notify, t)
    # step 2's API sends (R/ai_api_jobs_ui.R)
    api_jobs <- ai_api_jobs_server(input, output, session, path, t, guarded)
    # (a send has ended: its drafts are read, as "Read again" does)
    shiny::observeEvent(api_jobs$ended(), ver(ver() + 1L), ignoreInit = TRUE)
    # step 3's questions of the API requests, and their answers (R/ai_questions_ui.R)
    api_questions <- ai_questions_server(input, output, session, path, t, guarded, jobs = api_jobs$jobs)
    # step 3's "Mend it through the AI" (R/ai_fix_ui.R)
    api_fix <- ai_fix_server(input, output, session, path, t, guarded, jobs = api_jobs$jobs,
                             on_check = function() collected(.ai_check_kept(path())))
    # another study opened (the app opened too): its own check, the one kept
    # from before when the drafts are the same (#1185, .ai_check_kept())
    was <- NULL
    shiny::observe({
      p <- path()
      if (!identical(p, was)) {
        collected(.ai_check_kept(p))
        unbuilt(NULL)
      }
      was <<- p
    })
    # the reports run.R could not build (.ai_unbuilt()), read before each
    # check: the check removes the fix request of an answer that passes.
    # Kept while ai/status.md is the same run's.
    unbuilt <- shiny::reactiveVal(NULL)
    keep_unbuilt <- function() {
      p <- path()
      if (is.null(p)) return(invisible())
      when <- file.mtime(file.path(p, "ai", "status.md"))
      now <- tryCatch(.ai_unbuilt(p), error = function(e) NULL)
      if (is.null(now)) return(invisible())
      old <- unbuilt()
      # (only the old format's: a -build.md stays until run.R removes it)
      if (!is.null(old) && identical(attr(old, "when"), when)) {
        more <- old[old$from == "repair" & !old$request %in% now$request, , drop = FALSE]
        texts <- c(attr(now, "texts"), attr(old, "texts")[setdiff(names(attr(old, "texts")),
                                                                  names(attr(now, "texts")))])
        build <- attr(now, "build")
        now <- rbind(now, more)
        attr(now, "texts") <- texts
        attr(now, "build") <- build
      }
      attr(now, "when") <- when
      unbuilt(now)
      invisible()
    }

    requests <- shiny::reactive({
      ver()
      p <- path()
      if (is.null(p)) return(NULL)
      tryCatch(.ai_requests(p), error = function(e) {
        message("tflplanner: the AI requests: ", conditionMessage(e))
        NULL
      })
    })
    # the text of a request (or of the instructions, or of a fix request)
    text_of <- function(what, id) {
      p <- path()
      if (identical(what, "agent")) return(agent_prompt())
      if (identical(what, "rerun")) return(paste("Rscript run.R", id))
      if (identical(what, "build")) {
        .ai_check_request_name(id)
        return(.aitab_read_text(file.path(p, .ai_repairs_dir, paste0(id, "-build.md"))))
      }
      kept <- attr(shiny::isolate(unbuilt()), "texts")
      if (identical(what, "unbuilt")) {
        u <- shiny::isolate(unbuilt())
        u <- u[u$request == id, , drop = FALSE]
        return(paste(c("## Could not be built", "",
                       sprintf("- %s: %s", u$output_id, u$reason)), collapse = "\n"))
      }
      # (a report's fix text, from the last check: tfl_check_fix_text())
      if (identical(what, "fix")) {
        txt <- collected()$checks$fix[id]
        if (is.null(txt) || is.na(txt)) stop("No fix text for ", id, ": check again.", call. = FALSE)
        return(unname(txt))
      }
      if (identical(what, "repair") && !is.null(kept[id]) && !is.na(kept[id]) &&
          !file.exists(file.path(p, .ai_repairs_dir, paste0(id, ".md")))) {
        return(kept[[id]])
      }
      .ai_request_text(p, id, if (identical(what, "repair")) "repair" else "request")
    }
    file_of <- function(what, id) {
      switch(what,
             agent = t("The agent's first message"),
             repair = .ai_rel(.ai_repairs_dir, paste0(id, ".md")),
             fix = sprintf(t("The fix text of %s"), id),
             build = .ai_rel(.ai_repairs_dir, paste0(id, "-build.md")),
             unbuilt = .ai_rel(.ai_repairs_dir, paste0(
               id, if (id %in% attr(shiny::isolate(unbuilt()), "build")) "-build.md" else ".md")),
             rerun = t("To rebuild only this request"),
             file = id,
             paste0(id, ".md"))
    }

    # (a draft written since the check, by a send or by hand: the table is of
    # before; looked at when a send's row changes, and when the check is read)
    check_old <- shiny::reactiveVal(FALSE)
    shiny::observe({
      api_jobs$jobs()
      p <- path()
      check_old(!is.null(collected()) && !is.null(p) && file.exists(.ai_check_keep_file(p)) && is.null(.ai_check_kept(p)))
    })

    # -- the status line ----------------------------------------------------
    # (a study of several series: the one the requests are for; none of them
    # one the AI writes for: why, as the requests' own stop says)
    series_said <- function() {
      x <- tryCatch(.ai_series_said(path(), t), error = conditionMessage)
      if (!is.null(x)) paste0(" | ", x)
    }
    output$status_line <- shiny::renderUI({
      if (!has_study()) {
        return(shiny::span(class = "text-muted", t("No study open: step 1 can make a new one.")))
      }
      r <- requests()
      sid <- rv$study$meta$study_id
      if (is.null(r) || !nrow(r)) {
        return(shiny::tagList(shiny::tags$b(sid), " ",
                              shiny::span(class = "text-muted", t("No requests yet: step 1.")), series_said()))
      }
      n <- .ai_counts(r, collected())
      st <- if (is.null(collected())) NULL else
        paste0(paste(sprintf("%s %d", t(.ai_check_level(names(n$status))), n$status), collapse = ", "),
               if (check_old()) paste0(" ", t("(the check before the drafts changed)")))
      # (6-1-5-1: the questions waiting, when the AI asked any)
      nq <- api_questions$counts()
      shiny::tagList(
        shiny::tags$b(sid),
        paste(c(sprintf(t("%d reports, %d requests"), n$reports, n$requests),
                sprintf(t("drafts %d / %d"), n$drafts, n$reports), st,
                if (nq$n) sprintf(t("questions %d (%d not answered)"), nq$n, nq$open)),
              collapse = "  |  "),
        " | ", .ai_refs_said(path(), t), series_said())
    })

    # -- 6-2-7-3: instruction files of another version -----------------------
    # a strip above the status line, with "Update" (tfl_ai_refresh_agents()),
    # shown until the files are the installed version's
    kit_ver <- shiny::reactiveVal(0L)
    kit <- shiny::reactive({
      ver()
      kit_ver()
      p <- path()
      if (is.null(p)) return(NULL)
      # (being made again in the background: no strip meanwhile)
      if (identical(.ai_kit_bg_state(p), "running")) return(NULL)
      tryCatch(.ai_kit_versions(p), error = function(e) NULL)
    })
    # 6-2-7-3 (1), (2): made again in the background (R/ai_kit_bg.R) when the
    # study is opened (set_study()) and when this tab is opened; looked at
    # each second while it runs, its notice when it has ended
    kit_done <- function(res) {
      if (is.null(res)) return(invisible())
      line <- .ai_kit_bg_line(res, t)
      # (files edited by hand were replaced: it stays until it is closed)
      if (!is.null(line)) notify(line, "message", duration = if (length(res$edited)) Inf else 6)
      kit_ver(kit_ver() + 1L)
      if (isTRUE(res$remade)) ver(ver() + 1L)
      invisible()
    }
    kit_bg_ver <- shiny::reactiveVal(0L)
    shiny::observe({
      kit_bg_ver()
      p <- path()
      st <- .ai_kit_bg_state(p)
      if (identical(st, "running")) shiny::invalidateLater(1000) else
        if (identical(st, "done")) shiny::isolate(kit_done(.ai_kit_bg_collect(p)))
    })
    tab <- shiny::reactive(tryCatch(session$rootScope()$input$nav, error = function(e) NULL))
    shiny::observeEvent(tab(), {
      if (!identical(tab(), "ai")) return()
      # (one that ended since the last look: its notice first, or the next
      # start would drop it; one started by set_study(): looked at from here)
      kit_done(.ai_kit_bg_collect(path()))
      .ai_kit_refresh_bg(path())
      kit_bg_ver(kit_bg_ver() + 1L)
    })
    # the operations that use the files wait for it (the ring in the middle
    # shows only then: the click's wait, 8-7-7)
    kit_wait <- function() {
      p <- path()
      if (!is.null(.ai_kit_bg_state(p))) kit_done(.ai_kit_bg_wait(p))
      invisible()
    }
    output$kit_notice <- shiny::renderUI({
      v <- kit()
      if (is.null(v) || !isTRUE(v$differ)) return(NULL)
      shiny::div(
        class = "alert alert-warning d-flex flex-wrap align-items-center gap-2 py-2 mb-2 ai-kit-notice",
        role = "status",
        shiny::span(class = "flex-grow-1", .ai_kit_text(v, t)),
        shiny::actionButton(ns("kit_update"), paste0(t("Update"), " (tfl_ai_refresh_agents)"),
                            class = "btn-sm btn-warning"))
    })
    shiny::observeEvent(input$kit_update, {
      p <- path()
      shiny::req(p)
      kit_wait()
      out <- guarded(suppressMessages(tfl_ai_refresh_agents(p)))
      kit_ver(kit_ver() + 1L)
      if (is.null(out)) return(invisible())
      kit_done(list(remade = TRUE, replaced = attr(out, "replaced"), edited = attr(out, "edited"),
                    backup = attr(out, "backup")))
    })

    # -- step 2: the requests ------------------------------------------------
    # a row's buttons: Copy, View (the page tells the server which, by data-*)
    act <- function(what, id, labels = c(copy = t("Copy text"), view = t("View"))) {
      b <- function(kind) sprintf(
        '<button type="button" class="btn btn-sm btn-outline-secondary py-0 ai-act" data-ns="%s" data-kind="%s" data-what="%s" data-id="%s">%s</button>',
        ns(""), kind, what, htmltools::htmlEscape(id, TRUE), htmltools::htmlEscape(labels[[kind]]))
      paste(vapply(names(labels), b, ""), collapse = " ")
    }
    output$requests <- DT::renderDT({
      r <- requests()
      empty <- if (!has_study()) t("Open a study.") else t("No requests yet: step 1.")
      if (is.null(r) || !nrow(r)) {
        return(DT::datatable(data.frame(x = empty), rownames = FALSE, colnames = "",
                             selection = "none", options = list(dom = "t", ordering = FALSE)))
      }
      st <- .ai_status_label(r$request, collected()$reports, t)
      d <- data.frame(
        request = r$request, family = r$family, reports = r$n, outputs = r$outputs,
        chars = format(r$chars, big.mark = ","),
        status = ifelse(is.na(st), "", st),
        drafts = ifelse(r$drafts > 0L, sprintf("%d / %d  %s", r$drafts, r$n, format(r$draft_time, "%m/%d %H:%M")),
                        "\u2014"),
        book = ifelse(is.na(r$book), "", r$book),
        actions = vapply(r$request, function(q) act("request", q), ""),
        stringsAsFactors = FALSE)
      names(d) <- c(t("request"), t("family"), t("reports"), t("outputs"), t("characters"),
                    t("status"), t("drafts"), t("Workbook"), "")
      DT::datatable(d, rownames = FALSE, escape = -9, selection = "none",
                    options = list(dom = "t", paging = FALSE, ordering = FALSE,
                                   scrollX = TRUE))
    }, server = FALSE)
    shiny::observeEvent(input$reread, ver(ver() + 1L))
    shiny::observeEvent(input$open_requests, {
      shiny::req(path())
      guarded(.open_folder(file.path(path(), .ai_requests_dir)))
    })

    # Copy: the file read here, written to the clipboard by the page; when
    # the page cannot (no permission, not a safe context) the View dialog,
    # to select it all and copy by hand
    view_modal <- function(what, id, failed = FALSE) {
      txt <- guarded(text_of(what, id))
      if (is.null(txt)) return(invisible())
      shiny::showModal(shiny::modalDialog(
        title = sprintf(t("%s  %s characters"), file_of(what, id),
                        format(nchar(sub("\n$", "", txt)), big.mark = ",")),
        size = "xl", easyClose = TRUE,
        if (failed) shiny::div(class = "alert alert-warning py-1 small",
                               t("The page could not copy it: select it all and press Ctrl+C.")),
        shiny::tags$textarea(id = ns("view_text"), class = "form-control rp-code ai-view",
                             readonly = NA, rows = 24, txt),
        footer = shiny::tagList(
          shiny::tags$button(type = "button", class = "btn btn-outline-secondary ai-select",
                             `data-target` = ns("view_text"), t("Select all")),
          shiny::tags$button(type = "button", class = "btn btn-primary ai-copy-area",
                             `data-target` = ns("view_text"), t("Copy text")),
          shiny::modalButton(t("Close")))))
    }
    shiny::observeEvent(input$act, {
      a <- input$act
      what <- a$what %||% "request"
      if (identical(a$kind, "view")) return(view_modal(what, a$id))
      if (identical(a$kind, "mend")) return(api_fix$open(a$id))
      if (isTRUE(a$kind %in% c("back", "keepnew"))) return(api_fix$back(a$id, identical(a$kind, "back")))
      txt <- guarded(text_of(what, a$id))
      if (is.null(txt)) return()
      session$sendCustomMessage("ai-copy", list(text = txt, what = what, id = a$id,
                                               failed = ns("copy_failed")))
    })
    shiny::observeEvent(input$copy_failed, {
      a <- input$copy_failed
      view_modal(a$what %||% "request", a$id, failed = TRUE)
    })

    check_all <- function() {
      shiny::req(path())
      if (isTRUE(dirty())) {
        notify(t("Save first: the study has unsaved changes."), "warning")
        return()
      }
      kit_wait()
      keep_unbuilt()
      # (each draft built too: a few seconds a report)
      co <- shiny::withProgress(message = t("Checking and building each draft..."),
                                detail = t("About 5 seconds a report."), value = 0.3,
                                guarded(.ai_collect(path(), build = TRUE)))
      if (is.null(co)) return()
      collected(co)
      .ai_check_keep(path(), co)
      ver(ver() + 1L)
      # the reports written: the study read from its files at once (no save
      # between, which would see them as made outside the app)
      if (!isTRUE(reload_now())) return()
      ok <- unique(co$reports$output_id[co$reports$status %in% c("ok", "warning")])
      drafts <- any(!.ai_in_study_spec(co$reports$file[co$reports$output_id %in% ok]))
      taken(list(ok = ok, drafts = drafts))
      notify(if (length(ok) && drafts) sprintf(t("%d drafts taken in: %s (step 4: adopt them into the study)"),
                                               length(ok), paste(ok, collapse = ", "))
             else if (length(ok)) sprintf(t("%d reports taken in: %s (Report list)"), length(ok),
                                          paste(ok, collapse = ", "))
             else t("No report could be taken in: see each request's next step."))
    }
    # the last check's reports, said on the page until the next check: how
    # many were taken in, and that step 4 adopts (copies) them into the study
    taken <- shiny::reactiveVal(NULL)
    # (cleared when the study's folder really changes, not when a check
    # reloads the study and path() recomputes the same value)
    taken_for <- NULL
    shiny::observeEvent(path(), {
      p <- path()
      if (!identical(p, taken_for)) taken(NULL)
      taken_for <<- p
    }, ignoreNULL = FALSE)
    output$taken_note <- shiny::renderUI({
      k <- taken()
      if (is.null(k)) return(NULL)
      if (!length(k$ok)) {
        return(shiny::div(class = "alert alert-secondary py-2 small",
                          t("No report could be taken in: see each request's next step.")))
      }
      # (what is left comes first; step 4 is then not the main thing to press)
      left <- if (k$drafts) {
        .ai_left_words(api_questions$need(), .ai_counts(requests(), collected())$status, check_old(), t,
                       if (identical(lang, "ja")) "\u3001" else ", ")
      } else ""
      shiny::div(
        class = paste("alert py-2 d-flex flex-wrap gap-2 align-items-center",
                      if (nzchar(left)) "alert-warning" else if (k$drafts) "alert-info" else "alert-success"),
        shiny::span(class = "me-auto", if (nzchar(left)) shiny::tagList(shiny::strong(left), " "), if (k$drafts) {
          sprintf(t("%d drafts taken in. Next: adopt (copy) them into the study in step 4; the Report list shows only the adopted ones."),
                  length(k$ok))
        } else sprintf(t("%d reports taken in: on the Report list."), length(k$ok))),
        if (k$drafts) .btn(ns("to_list2"), paste0(t("To step 4"), " (", t("Copy into the study"), ")"),
                           class = paste("btn-sm", if (nzchar(left)) "btn-outline-primary" else "btn-primary")))
    })
    shiny::observeEvent(input$to_list2, bslib::nav_select("step", "list", session = session))
    shiny::observeEvent(input$open_report, open_report(input$open_report$id, input$open_report$item))

    # -- step 1: the requests prepared (tfl_ai_prepare()) ----------------------
    prepared <- shiny::reactiveVal(NULL)
    # the folder it was read for, the error it stopped with, the ADaM
    # summary's max_levels
    prep_for <- shiny::reactiveVal(NULL)
    prep_error <- shiny::reactiveVal(NULL)
    used_levels <- shiny::reactiveVal(NULL)
    is_new <- function() !identical(input$study_mode, "open") || !has_study()
    nz <- function(v) if (is.null(v) || !length(v) || is.na(v[1L]) || !nzchar(v[1L])) NULL else v
    # the study's folder the requests go to (a new study's, made on Write)
    target_dir <- function() {
      if (!is_new()) return(path())
      id <- trimws(input$new_id %||% "")
      if (is.null(.ai_new_study_problem(id))) .study_path(studies_root(), id) else
        file.path(tempdir(), "tflplanner-ai-new")
    }
    # no study open: a new one; another study opened: its ADaM folder, and
    # what was read for another folder is gone
    shiny::observe({
      if (!has_study()) shiny::updateRadioButtons(session, "study_mode", selected = "new")
    })
    seen <- NULL
    shiny::observe({
      p <- path()
      # (a save makes a new copy of the study, not another study)
      if (identical(p, seen)) return()
      seen <<- p
      shiny::isolate(if (!is.null(prep_for()) && !identical(prep_for(), p)) {
        prepared(NULL)
        prep_for(NULL)
      })
      # another study: its step 1 (the step last open was the other
      # study's); the study the requests were just written for stays on
      # them (Write opens it)
      if (!is.null(p)) shiny::isolate({
        shiny::updateRadioButtons(session, "study_mode", selected = "open")
        np <- function(x) if (is.null(x)) "" else normalizePath(x, "/", mustWork = FALSE)
        if (!identical(np(prep_for()), np(p))) bslib::nav_select("step", "prepare", session = session)
      })
    })
    # the ADaM folder: the chosen study's (.ai_adam_auto()), following the
    # study chosen and the ID typed; a folder typed or chosen in Browse... is
    # kept (it is not the one put in last)
    adam_auto <- ""
    shiny::observe({
      d <- .ai_adam_auto(if (!is_new()) rv$study, new_id = input$new_id, root = studies_root())
      shiny::isolate({
        now <- trimws(input$adam_dir %||% "")
        if (identical(d, adam_auto)) return()
        if (!nzchar(now) || identical(now, adam_auto)) {
          .text_unless_typed(session, "adam_dir", d)
          adam_auto <<- d
        }
      })
    })
    # -- the review depth (study.yml's ai: review) -----------------------------
    # The selects show what the open study says (its study.yml over its
    # defaults.yml over the company standard over the default); a change is
    # written into study.yml at once and the agent's AGENTS.md made again.
    # For a study not made yet, the choice waits for Write.
    review_kinds <- .ai_review_kinds
    review_ids <- paste0("review_", review_kinds)
    review_ver <- shiny::reactiveVal(0L)
    review_in <- function() {
      v <- vapply(review_ids, function(i) as.character(input[[i]] %||% NA_character_)[1L], "")
      if (anyNA(v)) NULL else stats::setNames(v, review_kinds)
    }
    shiny::observe({
      review_ver()
      p <- path()
      if (identical(input$study_mode, "new") || is.null(p)) return()
      lv <- .ai_review_read(p)
      for (k in review_kinds) shiny::updateSelectInput(session, paste0("review_", k), selected = lv[[k]])
    })
    shiny::observeEvent(list(input$review_figure, input$review_table, input$review_listing),
                        ignoreInit = TRUE, {
      now <- review_in()
      p <- shiny::isolate(path())
      if (is.null(now) || is.null(p) || identical(input$study_mode, "new")) return()
      if (identical(unname(.ai_review_read(p)), unname(now))) return()
      if (isTRUE(dirty())) {
        notify(t("Save first: the study has unsaved changes."), "warning")
        review_ver(review_ver() + 1L)
        return()
      }
      done <- tryCatch(.ai_review_set(p, now), error = function(e) {
        message("tflplanner: ", conditionMessage(e))
        notify(.error_view(conditionMessage(e), t), "error")
        FALSE
      })
      if (isTRUE(done)) {
        reload_now()
        ver(ver() + 1L)
        notify(t("Review depth written into study.yml (ai: review), and AGENTS.md made again."))
      }
      review_ver(review_ver() + 1L)
    })
    # -- how the agent works (study.yml's ai: run) ------------------------
    # The select shows what the open study says (its study.yml over its
    # defaults.yml over the default); a change is written into study.yml at
    # once and the agent's AGENTS.md made again.  "report" is offered only
    # while it is the stored value.
    run_ver <- shiny::reactiveVal(0L)
    shiny::observe({
      run_ver()
      p <- path()
      if (identical(input$study_mode, "new") || is.null(p)) return()
      v <- .ai_run_read(p)
      shiny::updateSelectInput(session, "run", choices = .ai_run_choices(t), selected = v)
    })
    shiny::observeEvent(input$run, ignoreInit = TRUE, {
      now <- .ai_run_value(input$run)
      p <- shiny::isolate(path())
      if (is.na(now) || is.null(p) || identical(input$study_mode, "new")) return()
      if (identical(.ai_run_read(p), now)) return()
      if (isTRUE(dirty())) {
        notify(t("Save first: the study has unsaved changes."), "warning")
        run_ver(run_ver() + 1L)
        return()
      }
      done <- tryCatch(.ai_run_set(p, now), error = function(e) {
        message("tflplanner: ", conditionMessage(e))
        notify(.error_view(conditionMessage(e), t), "error")
        FALSE
      })
      if (isTRUE(done)) {
        reload_now()
        ver(ver() + 1L)
        notify(t("How the agent works written into study.yml (ai: run), and AGENTS.md made again."))
      }
      run_ver(run_ver() + 1L)
    })
    output$run_help <- shiny::renderUI({
      if (identical(input$run, "batch")) {
        shiny::div(class = "small text-muted",
                   t("In a batch, read every default the agent took (ai/defaults.md), not only the questions."))
      }
    })
    output$open_name <- shiny::renderUI({
      if (!identical(input$study_mode, "open")) return(NULL)
      if (!has_study()) {
        return(shiny::div(class = "small text-danger mb-2", t("Open a study, or make a new one.")))
      }
      shiny::div(class = "small text-muted mb-2", shiny::tags$b(rv$study$meta$study_id), " ",
                 rv$study$path)
    })
    output$new_where <- shiny::renderUI({
      id <- input$new_id %||% ""
      msg <- .ai_new_study_problem(id, t = t)
      if (!is.null(msg) && nzchar(trimws(id))) {
        return(shiny::div(class = "small text-danger mb-2", msg))
      }
      shiny::div(class = "small text-muted mb-2",
                 sprintf(t("made in: %s (studies_root)"), studies_root()))
    })
    output$adam_files <- shiny::renderUI({
      d <- trimws(input$adam_dir %||% "")
      if (!nzchar(d)) return(NULL)
      f <- .ai_adam_files(d)
      if (is.null(f)) return(shiny::div(class = "small text-danger mb-2", t("No such folder.")))
      if (!length(f)) {
        return(shiny::div(class = "small text-danger mb-2",
                          t("No .xpt, .sas7bdat or .rds file in it.")))
      }
      shiny::div(class = "small text-muted mb-2",
                 sprintf(t("%d files: %s"), length(f),
                         paste(c(utils::head(f, 8L), if (length(f) > 8L) "..."), collapse = ", ")))
    })
    # Browse...: the computer's own dialog fills the path (as typing it
    # does); cancelled, nothing changes
    # (it opens in the study's folder: .ai_browse_start(); a file's, where
    # step 1's other files are -- the reference chosen last, the TOC's)
    browse_start <- function(kind, field) {
      also <- if (!identical(kind, "adam")) {
        c(input$toc_path, input$shell_paths, input$adam_spec, refs())
      }
      .ai_browse_start(kind, field, study_dir = if (!is_new()) path(), root = studies_root(),
                       new_id = input$new_id %||% "", also = also)
    }
    shiny::observeEvent(input$adam_browse, {
      d <- browse_done(guarded(.ai_choose_dir(browse_start("adam", input$adam_dir))))
      if (length(d) == 1L && !is.na(d)) shiny::updateTextInput(session, "adam_dir", value = d)
    })
    shiny::observeEvent(input$adam_spec_browse, {
      f <- browse_done(guarded(.ai_choose_adam_spec(browse_start("adam_spec", input$adam_spec))))
      if (length(f) == 1L && !is.na(f)) shiny::updateTextInput(session, "adam_spec", value = f)
    })
    # (a workbook chosen from outside the study: copied into its docs/, the
    # copy read -- .ai_book_into_docs(); a study not made yet: as it is)
    into_docs <- function(f) {
      d <- if (!is_new()) path() else {
        id <- trimws(input$new_id %||% "")
        if (is.null(.ai_new_study_problem(id))) .study_path(studies_root(), id)
      }
      out <- guarded(.ai_book_into_docs(f, d))
      if (is.null(out)) return(f)
      if (!identical(out, f)) notify(sprintf(t("Copied into the study's docs/: %s"), basename(out)))
      out
    }
    shiny::observeEvent(input$toc_browse, {
      f <- browse_done(guarded(.ai_choose_file(browse_start("toc", input$toc_path))))
      if (length(f) == 1L && !is.na(f)) shiny::updateTextInput(session, "toc_path", value = into_docs(f))
    })
    # the workbook: the one given last, uploaded or its path typed
    toc_from <- shiny::reactiveVal("upload")
    shiny::observeEvent(input$toc_file, toc_from("upload"))
    shiny::observeEvent(input$toc_path, {
      if (nzchar(trimws(input$toc_path %||% ""))) toc_from("path")
    })
    # (an upload from before a study change is the other study's: ignored
    # -- its temp path, kept in step1_gone -- until another is given)
    step1_gone <- new.env()
    step1_gen <- shiny::reactiveVal(0L)
    fresh_upload <- function(f, key) {
      step1_gen()
      if (is.null(f) || !nrow(f) || identical(f$datapath, step1_gone[[key]])) NULL else f
    }
    toc_src <- function() {
      f <- fresh_upload(input$toc_file, "toc")
      p <- gsub('^"|"$', "", trimws(input$toc_path %||% ""))
      up <- if (!is.null(f) && nrow(f)) list(path = f$datapath[1L], name = f$name[1L], upload = TRUE)
      typed <- if (nzchar(p)) list(path = p, name = basename(p), upload = FALSE)
      if (identical(toc_from(), "path")) typed %||% up else up %||% typed
    }
    # the shell workbooks: those uploaded and those whose paths are typed
    shells_src <- function() {
      f <- fresh_upload(input$shell_files, "shells")
      up <- if (!is.null(f) && nrow(f)) lapply(seq_len(nrow(f)), function(i)
        list(path = f$datapath[i], name = f$name[i], upload = TRUE))
      lines <- trimws(strsplit(input$shell_paths %||% "", "\n", fixed = TRUE)[[1L]])
      lines <- gsub('^"|"$', "", lines[nzchar(lines)])
      c(up %||% list(), lapply(lines, function(p) list(path = p, name = basename(p), upload = FALSE)))
    }
    shells_problems <- function() {
      unlist(lapply(shells_src(), function(s) .ai_toc_problem(s$path, t)))
    }
    output$shells_check <- shiny::renderUI({
      s <- shells_src()
      if (!length(s)) return(NULL)
      msg <- shells_problems()
      if (length(msg)) return(shiny::div(class = "small text-danger mb-2", lapply(msg, shiny::div)))
      shiny::div(class = "small text-muted mb-2",
                 sprintf(t("Shells read from: %s"), paste(vapply(s, `[[`, "", "name"), collapse = ", ")))
    })
    shiny::observeEvent(input$shells_browse, {
      f <- browse_done(guarded(.ai_choose_files(browse_start("shells", input$shell_paths))))
      if (!length(f)) return()
      f <- vapply(f, into_docs, "", USE.NAMES = FALSE)
      had <- trimws(input$shell_paths %||% "")
      shiny::updateTextAreaInput(session, "shell_paths",
                                 value = paste(c(if (nzchar(had)) had, f), collapse = "\n"))
    })
    # add to the earlier requests: by default when the study has some
    add_for <- NULL
    shiny::observe({
      p <- path()
      new <- is_new()
      # (set when the study or the choice of a new one changes, not at each save)
      if (identical(add_for, list(p, new))) return()
      add_for <<- list(p, new)
      r <- if (!new && !is.null(p)) tryCatch(tfl_ai_requests(p), error = function(e) NULL)
      shiny::updateCheckboxInput(session, "add", value = !new && !is.null(r) && nrow(r) > 0L)
    })
    output$toc_check <- shiny::renderUI({
      src <- toc_src()
      if (is.null(src)) return(NULL)
      msg <- .ai_toc_problem(src$path, t)
      if (!is.null(msg)) return(shiny::div(class = "small text-danger mb-2", msg))
      shiny::div(class = "small text-muted mb-2",
                 sprintf(t("Read: %s (copied into the study's docs/ when the requests are written)"),
                         src$name))
    })
    # the reports a request holds: the agent's, one (each report its own
    # request: it asks before it writes)
    size_now <- function() as.integer(.ai_size_default("agent"))
    # what the read was for: the workbooks and their sheets (changed, the
    # read is out of date: read again); the size it counted the requests at
    read_key <- function() {
      list(toc = toc_src()$path, shells = vapply(shells_src(), `[[`, "", "path"),
           toc_sheet = nz(input$toc_sheet), sheets = sort(as.character(input$sheets)))
    }
    read_with <- shiny::reactiveVal(NULL)
    read_size <- shiny::reactiveVal(NULL)
    # (a sheet-first read: its requests group the
    # shell sheets, not countable again from its TOC -- another size, read
    # again)
    sheet_first <- function(p) !is.null(p$toc$toc_id)
    stale <- shiny::reactive({
      p <- prepared()
      !is.null(p) && isTRUE(p$dry_run) &&
        (!identical(read_with(), read_key()) ||
           (sheet_first(p) && !identical(size_now(), read_size())))
    })
    # the requests to write: the read's, counted again at the size now
    to_write <- shiny::reactive({
      p <- prepared()
      if (is.null(p) || !isTRUE(p$dry_run) || sheet_first(p) ||
          identical(size_now(), read_size())) return(p$requests)
      .ai_dry_requests(p$toc, size_now())
    })
    # the references the person chose (tfl_ai_prepare(docs = )): only
    # these, listed, each removable (another study's: restore_step1(); the same
    # study read again -- a connection chosen, a save -- keeps them)
    refs <- shiny::reactiveVal(character())
    ref_add <- function(f) {
      f <- trimws(gsub('^"|"$', "", as.character(f)))
      f <- f[nzchar(f)]
      gone <- f[!file.exists(f) | dir.exists(f)]
      if (length(gone)) notify(sprintf(t("No file %s."), paste(gone, collapse = ", ")), "warning")
      refs(unique(c(refs(), normalizePath(setdiff(f, gone), "/", mustWork = FALSE))))
    }
    shiny::observeEvent(input$ref_browse, {
      f <- browse_done(guarded(.ai_choose_refs(browse_start("refs", input$ref_path))))
      if (length(f)) ref_add(f)
    })
    # a path typed or pasted: added on Enter or when the field is left (the
    # page says so, with the path, and clears the field: .ai_draft_js)
    shiny::observeEvent(input$ref_commit, ref_add(input$ref_commit$value %||% ""))
    shiny::observeEvent(input$ref_remove, refs(setdiff(refs(), input$ref_remove$id)))
    output$ref_list <- shiny::renderUI({
      r <- refs()
      if (!length(r)) return(shiny::p(class = "small text-muted", t("No reference: the agent reads none.")))
      shiny::tags$ul(class = "small mb-2", lapply(r, function(f) shiny::tags$li(
        shiny::code(basename(f)), " ", shiny::span(class = "text-muted", dirname(f)), " ",
        # (kept with the study, a file that has gone since: said, not dropped)
        if (!file.exists(f) || dir.exists(f)) shiny::span(class = "text-danger", t("not found"), " "),
        shiny::tags$a(href = "#", class = "ai-ref-remove", `data-ns` = ns(""), `data-id` = f,
                      title = t("Remove"),
                      onclick = "Shiny.setInputValue(this.dataset.ns + 'ref_remove', {id: this.dataset.id, n: Date.now()}, {priority: 'event'}); return false;",
                      "\u00d7"))))
    })
    # -- step 1's settings kept with the study (ai/step1.yml, #512) -------------
    # What step 1 holds now, for the study folder `dir`: a workbook as it is
    # kept there (.ai_kept_path()), the sheet roles as corrected here (else
    # as kept, those of sheets that are gone too).
    step1_now <- function(dir) {
      src <- toc_src()
      kept <- function(s) .ai_kept_path(s$path, s$name, dir, upload = isTRUE(s$upload))
      list(toc = if (!is.null(src)) kept(src),
           toc_sheet = nz(input$toc_sheet),
           shells = vapply(shells_src(), kept, ""),
           adam = trimws(input$adam_dir %||% ""),
           adam_spec = gsub('^"|"$', "", trimws(input$adam_spec %||% "")),
           docs = refs(),
           language = input$language,
           templates = TRUE,  # (6-3-3-4-1: nothing can be made without them: no choice on the screen)
           agent_reads = as.character(input$agent_reads %||% character()),
           agent_max_reads = suppressWarnings(as.integer(input$agent_max_reads)),
           max_levels = suppressWarnings(as.integer(input$max_levels)),
           sheets = as.character(input$sheets %||% character()),
           datasets = if (is.null(ds_box$all)) step1_pending$datasets else if (!setequal(ds_box$ticked, ds_box$all)) ds_box$ticked,
           sheet_roles = roles_set() %||% roles_saved())
    }
    # Written into the study's ai/step1.yml.  A study with no ai/ folder yet
    # waits (`hold`) until the requests are written: an ai/ with no
    # spec/outputs would have the write put the study's reports apart.
    save_step1 <- function(dir, hold = TRUE) {
      if (is.null(dir) || (hold && !dir.exists(file.path(dir, "ai")))) return(invisible(FALSE))
      tryCatch({
        .ai_step1_write(dir, step1_now(dir))
        invisible(TRUE)
      }, error = function(e) {
        message("tflplanner: step 1's settings not kept: ", conditionMessage(e))
        notify(sprintf(t("Step 1's settings could not be kept in the study: %s"), conditionMessage(e)),
               "warning")
        invisible(FALSE)
      })
    }
    # (the agent's scope)
    scope_args <- function() {
      mr <- suppressWarnings(as.integer(input$agent_max_reads))
      c(list(agent_reads = as.character(input$agent_reads %||% character())),
        if (length(mr) && !is.na(mr) && mr >= 0L) list(agent_max_reads = mr),
        if (length(refs())) list(docs = refs()))
    }
    # The datasets to send: `all` those the last read found (NULL: none read
    # yet), `ticked` those ticked -- as the read ticked them until the page
    # says otherwise
    ds_box <- new.env()
    shiny::observeEvent(input$datasets, {
      if (!is.null(ds_box$all)) ds_box$ticked <- intersect(ds_box$all, input$datasets)
    }, ignoreNULL = FALSE, priority = 1)
    none_ticked <- function() {
      if (is.null(ds_box$all) || length(ds_box$ticked)) return(FALSE)
      notify(t("No dataset is ticked under \"Datasets to send\": tick at least one. No request was written."), "warning")
      TRUE
    }
    args_of <- function(p) {
      list(toc_sheet = nz(input$toc_sheet), sheets = as.character(input$sheets %||% character()),
           size = size_now(), language = nz(input$language),
           datasets = if (!is.null(p) && !is.null(ds_box$all) && !setequal(ds_box$ticked, ds_box$all)) ds_box$ticked,
           max_levels = as.integer(input$max_levels %||% 15L),
           templates = TRUE,  # (6-3-3-4-1: nothing can be made without them: no choice on the screen)
           add = isTRUE(input$add) && !is_new(),
           sheet_roles = roles_now(),
           numbers = numbers_now()) |>
        c(scope_args(), .ai_adam_spec_args(input$adam_spec))
    }
    inputs_ok <- function() {
      msg <- .ai_toc_problem(toc_src()$path, t)
      if (!is.null(msg)) {
        notify(msg, "warning")
        return(FALSE)
      }
      if (is.null(.ai_adam_files(input$adam_dir))) {
        notify(t("Give the ADaM folder (a full path)."), "warning")
        return(FALSE)
      }
      msg <- .ai_adam_spec_problem(input$adam_spec, t)
      if (!is.null(msg)) {
        notify(msg, "warning")
        return(FALSE)
      }
      msg <- shells_problems()
      if (length(msg)) {
        notify(msg[1L], "warning")
        return(FALSE)
      }
      TRUE
    }
    # the sheets to choose from, as soon as the workbooks are known (their
    # names only; what is chosen already kept)
    # (the choices kept with the study, ai/step1.yml, wait here until the
    # sheets are known: the TOC sheet and the sheets for every request)
    step1_pending <- new.env()
    update_sheets <- function(sh, bk, in_toc) {
      lab <- .ai_sheet_labels(sh, bk)
      toc_now <- shiny::isolate(input$toc_sheet) %||% ""
      toc_want <- if (toc_now %in% sh[in_toc]) toc_now
                  else if (isTRUE(step1_pending$toc_sheet %in% sh[in_toc])) step1_pending$toc_sheet else ""
      sheets_want <- intersect(c(shiny::isolate(input$sheets), step1_pending$sheets), sh)
      # 6-2-3-1-10-2: the shells' general sheets are chosen at first, seen in the field and
      # taken out there; what the person chose, or a study kept, stays
      gen <- sh[.ai_general_name(sh) & (!in_toc | all(in_toc))]
      if (!isTRUE(step1_pending$sheets_kept)) sheets_want <- union(sheets_want, setdiff(gen, step1_pending$general))
      step1_pending$general <- gen
      step1_pending$sheets_kept <- NULL
      step1_pending$toc_sheet <- NULL
      step1_pending$sheets <- NULL
      shiny::updateSelectInput(session, "toc_sheet",
                               choices = c(stats::setNames("", t("guess")),
                                           stats::setNames(sh[in_toc], lab[in_toc])),
                               selected = toc_want)
      shiny::updateSelectizeInput(session, "sheets", choices = stats::setNames(sh, lab),
                                  selected = sheets_want)
    }
    # the sheets of the workbooks given (sheet, book, toc), or NULL
    sheet_tbl <- shiny::reactive({
      src <- toc_src()
      shl <- vapply(shells_src(), `[[`, "", "path")
      if (is.null(src) || !is.null(.ai_toc_problem(src$path))) return(NULL)
      .ai_sheet_names(src$path, shl[vapply(shl, function(f) is.null(.ai_toc_problem(f)), TRUE)])
    })
    shiny::observe({
      s <- sheet_tbl()
      if (!is.null(s) && nrow(s)) shiny::isolate(update_sheets(s$sheet, s$book, s$toc))
    })
    # (Read and check, or the sheets' roles applied: read again)
    read_again <- shiny::reactiveVal(0L)
    tab_kept <- new.env()
    read_now <- function() {
      tab_kept$tab <- shiny::isolate(input$prep_tab)
      read_again(read_again() + 1L)
    }
    # the numbers in the sheets, changed on the Shells tab (R/ai_numbers_ui.R)
    numbers_now <- ai_numbers_server(input, output, session, prepared, read_now, t)
    shiny::observeEvent(list(input$read, read_again()), ignoreInit = TRUE, {
      if (is.null(input$read) && identical(read_again(), 0L)) return()
      if (!inputs_ok()) return()
      # step 1's settings kept with the study before anything else runs
      if (!is_new()) save_step1(path())
      src <- toc_src()
      a <- args_of(NULL)
      # every dataset read: the ones to send are ticked afterwards
      a$datasets <- NULL
      dir <- target_dir()
      p <- NULL
      shiny::withProgress(message = t("Reading the workbook and the ADaM data"), {
        shl <- vapply(shells_src(), `[[`, "", "path")
        p <- tryCatch(.ai_prepare(dir, src$path, input$adam_dir, a, dry_run = TRUE, shells = shl),
                      error = function(e) {
                        prep_error(conditionMessage(e))
                        NULL
                      })
      })
      if (is.null(p)) {
        prepared(NULL)
        return()
      }
      prep_error(NULL)
      prepared(p)
      prep_for(if (is_new()) NULL else dir)
      used_levels(a$max_levels)
      read_size(as.integer(a$size))
      sh <- p$sheets$sheet
      bk <- p$sheets$book
      # (the TOC is one of the TOC workbook's sheets)
      in_toc <- if (is.null(bk)) TRUE else bk == bk[1L]
      update_sheets(sh, bk, in_toc)
      ds <- p$adam$datasets$dataset
      # (the first read of a study just opened: the datasets its own saved
      # settings list, else all of them -- never the previous study's ticks)
      keep <- if (isTRUE(step1_pending$ds_fresh)) {
        intersect(step1_pending$datasets, ds)
      } else intersect(ds_box$ticked, ds)
      ds_box$all <- ds
      ds_box$ticked <- if (length(keep)) keep else ds
      step1_pending$ds_fresh <- FALSE
      step1_pending$datasets <- NULL
      shiny::updateCheckboxGroupInput(
        session, "datasets", inline = TRUE,
        choiceNames = lapply(seq_along(ds), function(i) sprintf(
          "%s (%d)", ds[i], p$adam$datasets$variables[i])),
        choiceValues = ds, selected = ds_box$ticked)
      read_with(read_key())
      # (read again by an Apply: the tab it was on kept)
      tab <- tab_kept$tab
      tab_kept$tab <- NULL
      bslib::nav_select("prep_tab", tab %||% if (nrow(p$toc) && all(p$toc$shell_found)) "adam" else "toc",
                        session = session)
    })
    write_now <- function(overwrite = FALSE) {
      p <- prepared()
      shiny::req(p)
      if (!inputs_ok() || none_ticked()) return()
      if (!is_new()) kit_wait()
      # (a new study's, or one with no ai/ yet: kept once the requests are written)
      if (!is_new()) save_step1(path())
      src <- toc_src()
      shl <- shells_src()
      a <- args_of(p)
      if (isTRUE(overwrite)) a$overwrite <- TRUE
      # the summary read is sent again unless its values' limit changed, or a
      # dataset ticked since is not in it
      if (identical(a$max_levels, used_levels()) && all(ds_box$ticked %in% p$adam$datasets$dataset)) a$adam_summary <- p$adam
      out <- NULL
      # (tflspec writes a request at a time and says where it is)
      a$progress <- function(step, i, n) {
        if (identical(step, "request") && n > 0L) {
          shiny::setProgress(i / n, detail = sprintf(t("request %d of %d"), i, n))
        }
      }
      shiny::withProgress(message = t("Writing the requests"), {
        out <- tryCatch(if (is_new()) {
          .ai_new_study(input$new_id, src$path, src$name, input$adam_dir, a,
                        title = nz(trimws(input$new_title %||% "")), shells = shl,
                        series = input$new_series)
        } else {
          list(study = NULL, prepared = .ai_write_requests(path(), src$path, src$name,
                                                           input$adam_dir, a, shells = shl))
        }, error = function(e) e)
      })
      if (inherits(out, "error")) {
        msg <- conditionMessage(out)
        # a report asked for already (add): said, and asked again if wished
        if (.ai_is_asked_again(msg) && !isTRUE(overwrite)) {
          shiny::showModal(shiny::modalDialog(
            title = t("A report is asked for already"), easyClose = TRUE,
            shiny::p(class = "small", msg),
            shiny::p(t("Write its request again (overwrite)? Its earlier request is replaced; the other requests and the answers are kept.")),
            footer = shiny::tagList(
              shiny::modalButton(t("Cancel")),
              .btn(ns("write_overwrite"), paste0(t("Write it again"), " (overwrite)"),
                   class = "btn-primary"))))
        } else {
          message("tflplanner: ", msg)
          notify(.error_view(msg, t), "error")
        }
        return()
      }
      # (the study's folder is there now: the uploads copied, the paths kept)
      save_step1(if (!is.null(out$study)) out$study$path else path(), hold = FALSE)
      if (!is.null(out$study)) {
        prep_for(out$study$path)
        # (the review depth chosen before the study was made: written now)
        rv_now <- review_in()
        if (!is.null(rv_now)) {
          tryCatch(.ai_review_set(out$study$path, rv_now), error = function(e) {
            message("tflplanner: ", conditionMessage(e))
            notify(.error_view(conditionMessage(e), t), "error")
          })
        }
        adopt(out$study)
      } else {
        # (the study's TOC may have new reports, spec/toc.yml: taken in)
        reload_now()
      }
      prepared(out$prepared)
      # (files the person had edited: kept in ai/.backup/, and said until it is closed)
      if (length(out$prepared$written_kept$files)) {
        notify(sprintf(t("These files were not as this version had written them (changed by hand, or by an earlier version): %s. They were made again from the data; the old ones are kept in %s."),
                       paste(out$prepared$written_kept$files, collapse = ", "), out$prepared$written_kept$backup),
               "warning", duration = Inf)
      }
      collected(NULL)
      ver(ver() + 1L)
      r <- out$prepared$requests
      notify(sprintf(t("%d requests written in ai/requests (the longest %s characters)."),
                     nrow(r), format(max(r$chars, 0L, na.rm = TRUE), big.mark = ",")))
      bslib::nav_select("step", "requests", session = session)
    }
    shiny::observeEvent(input$write, {
      if (isTRUE(dirty())) return(notify(t("Save first: the study has unsaved changes."), "warning"))
      shiny::req(prepared())
      if (isTRUE(stale())) return(notify(t(.ai_stale_msg), "warning"))
      if (none_ticked()) return()
      if (is_new()) {
        msg <- .ai_new_study_problem(input$new_id, t = t)
        if (!is.null(msg)) return(notify(msg, "warning"))
        return(write_now())
      }
      r <- requests()
      if (is.null(r) || !nrow(r) || isTRUE(input$add)) return(write_now())
      shiny::showModal(shiny::modalDialog(
        title = t("Write the requests again"), easyClose = TRUE,
        shiny::p(sprintf(t("ai/requests holds %d requests: they are written again (the answers are kept)."),
                         nrow(r))),
        if (length(gone <- .ai_requests_gone(r, to_write()))) {
          shiny::div(class = "alert alert-warning py-2", role = "alert",
                     sprintf(t("%d of them ask for reports that are not in this workbook, and go: %s. To keep them, cancel and tick \"Add to the earlier requests\"."),
                             length(gone), paste(gone, collapse = ", ")))
        },
        shiny::p(class = "small text-muted", t("The request files as they are now are kept in ai/.backup/.")),
        footer = shiny::tagList(shiny::modalButton(t("Cancel")),
                                .btn(ns("write_ok"), t("Write the requests"), class = "btn-primary"))))
    })
    shiny::observeEvent(input$write_ok, {
      shiny::removeModal()
      write_now()
    })
    shiny::observeEvent(input$write_overwrite, {
      shiny::removeModal()
      write_now(overwrite = TRUE)
    })
    # Write: after a read, never over unsaved changes
    shiny::observe({
      session$sendCustomMessage("ai-disable", list(id = ns("write"),
                                                   on = isTRUE(dirty()) || is.null(prepared()) ||
                                                     isTRUE(stale())))
    })
    output$write_note <- shiny::renderUI({
      if (isTRUE(dirty())) return(shiny::span(class = "small text-warning", t("Save first")))
      if (is.null(prepared())) return(shiny::span(class = "small text-muted", t("Read first.")))
      if (isTRUE(stale())) shiny::span(class = "small text-warning", t("Read again"))
    })
    output$prep_status <- shiny::renderUI({
      p <- prepared()
      if (is.null(p)) return(NULL)
      if (isTRUE(stale())) return(shiny::div(class = "small mt-2 text-warning", t(.ai_stale_msg)))
      r <- to_write()
      had <- if (!is_new()) requests() else NULL
      said <- shiny::div(
        class = "text-muted ai-sends",
        shiny::div(.ai_agent_reads_said(input$agent_reads, t)),
        shiny::div(.ai_api_sends_said(t)))
      shiny::div(
        class = "small mt-2",
        if (isTRUE(p$dry_run)) {
          if (!is.null(p$counts)) sprintf(t("%d requests to write (%d shells, %d TOC items)."), nrow(r),
                                           p$counts[["shells"]], p$counts[["toc_items"]])
          else sprintf(t("%d requests to write (%d reports)."), nrow(r), sum(r$n))
        }
        else sprintf(t("%d requests written; the longest %s characters."), nrow(r),
                     format(max(r$chars, 0L, na.rm = TRUE), big.mark = ",")),
        if (isTRUE(p$dry_run) && !is.null(had) && nrow(had) && !isTRUE(input$add)) shiny::span(
          class = "text-muted ms-1",
          sprintf(t("ai/requests holds %d already (written again; the answers kept)."), nrow(had))),
        if (isTRUE(p$dry_run) && isTRUE(input$add) && !is_new()) {
          again <- .ai_already_asked(path(), p$toc$toc_id %||% p$toc$output_id)
          if (nrow(again)) shiny::div(
            class = "text-warning",
            sprintf(t("Asked for already: %s. Write the requests will ask whether to write them again (overwrite)."),
                    paste(sprintf("%s (%s)", again$output_id, again$request), collapse = ", ")))
          else shiny::span(class = "text-muted ms-1",
                           sprintf(t("Added to the %d requests there (their answers kept)."), nrow(had)))
        },
        said)
    })

    # spec/data.yml against the ADaM given (tflspec's data_paths, #515): the
    # datasets that are missing or differ, and a button that points data.yml
    # at the files given -- only when the person presses it
    output$data_paths <- shiny::renderUI({
      p <- prepared()
      if (is.null(p) || is_new() || isTRUE(stale())) return(NULL)
      pr <- .data_paths_problems(p$data_paths, t)
      if (!nrow(pr)) return(NULL)
      can <- any(!is.na(pr$given) & nzchar(pr$given))
      shiny::div(
        class = "alert alert-warning py-2 small mt-2 ai-data-paths",
        shiny::div(t("spec/data.yml and the ADaM files given do not match (data.yml is not changed unless you press the button):")),
        shiny::tags$table(
          class = "table table-sm small mb-2",
          shiny::tags$thead(shiny::tags$tr(lapply(
            c(t("Dataset"), t("Path in spec/data.yml"), t("File given"), t("Problem")), shiny::tags$th))),
          shiny::tags$tbody(lapply(seq_len(nrow(pr)), function(i) shiny::tags$tr(
            shiny::tags$td(pr$dataset[i]),
            shiny::tags$td(shiny::code(if (is.na(pr$in_data_yml[i])) "" else pr$in_data_yml[i])),
            shiny::tags$td(if (is.na(pr$given[i])) t("(none)") else shiny::code(pr$given[i])),
            shiny::tags$td(pr$problem[i]))))),
        if (can) .btn(ns("data_paths_update"), t("Update spec/data.yml to the files given"),
                      class = "btn-sm btn-primary"))
    })
    shiny::observeEvent(input$data_paths_update, {
      p <- shiny::isolate(prepared())
      dir <- shiny::isolate(path())
      if (is.null(p) || is.null(dir)) return()
      if (isTRUE(dirty())) return(notify(t("Save first: the study has unsaved changes."), "warning"))
      dp <- p$data_paths
      done <- NULL
      ok <- reload_now(save = TRUE, after = function(pl) {
        x <- .data_paths_apply(pl, dp, dir)
        done <<- x$changed
        x$planner
      })
      if (!isTRUE(ok)) return()
      if (is.null(done) || !nrow(done)) return(notify(t("spec/data.yml already points at the files given.")))
      notify(sprintf(t("spec/data.yml updated: %s."),
                     paste(sprintf("%s %s -> %s", done$dataset, done$from, done$to), collapse = ", ")))
      read_now()
    })

    # what was read: the TOC, the ADaM summary, the sheets
    output$prep_empty <- shiny::renderUI({
      e <- prep_error()
      if (!is.null(e)) return(shiny::div(class = "alert alert-danger py-2 small", .error_view(e, t)))
      if (is.null(prepared())) shiny::p(class = "small text-muted", t("Read first."))
    })
    output$toc_head <- shiny::renderUI({
      p <- prepared()
      shiny::req(p)
      tc <- p$toc
      id <- tc$toc_id %||% tc$output_id
      no <- id[!tc$shell_found]
      n <- p$counts
      shiny::tagList(
        if (!nrow(tc)) shiny::div(
          class = "alert alert-danger py-2 small",
          sprintf(t("No TOC was found: name its sheet in (toc_sheet). The sheets: %s"),
                  paste(p$sheets$sheet, collapse = ", "))),
        shiny::p(class = "small mb-1",
                 if (!is.null(n)) sprintf(t("%d shells, %d TOC items, %d of them with no shell"),
                                          n[["shells"]], n[["toc_items"]], n[["no_shell"]])
                 else sprintf(t("%d reports, %d with a shell"), nrow(tc), sum(tc$shell_found))),
        if (length(no)) shiny::div(
          class = "alert alert-warning py-2 small",
          sprintf(t("%d TOC items with no shell (%s): their request says no shell. If their shell is a sheet read as something else, set its role on the Sheets tab and read again."),
                  length(no), paste(no, collapse = ", "))),
        if (length(p$hint)) shiny::div(class = "alert alert-warning py-2 small",
                                       lapply(p$hint, shiny::div)))
    })
    # (drawn again each time its tab is opened: a table drawn while hidden
    # can keep its old rows on the page)
    toc_seen <- shiny::reactiveVal(0L)
    shiny::observeEvent(input$prep_tab, if (identical(input$prep_tab, "toc")) toc_seen(toc_seen() + 1L))
    output$toc_table <- DT::renderDT({
      toc_seen()
      p <- prepared()
      shiny::req(p, nrow(p$toc))
      tc <- p$toc
      col <- function(v) if (is.null(v)) rep("", nrow(tc)) else ifelse(is.na(v), "", v)
      d <- data.frame(tc$toc_id %||% tc$output_id, col(tc$title), col(tc$type),
                      ifelse(tc$shell_found, paste("\u2713", col(tc$shell)), "\u2014"),
                      col(tc$request), col(tc$book), col(tc$info),
                      stringsAsFactors = FALSE)
      names(d) <- c(t("TOC item"), t("title"), t("type"), t("shell"), t("request"), t("Workbook"),
                    t("Other information"))
      dt <- DT::datatable(d, rownames = FALSE, selection = "none",
                          options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE))
      # (a TOC item with no shell: its shell cell in red)
      DT::formatStyle(dt, t("shell"), backgroundColor = DT::styleEqual("\u2014", "#f8d7da"),
                      color = DT::styleEqual("\u2014", "#842029"))
    }, server = FALSE)
    # (the heading drawn also while its tab is hidden: an Apply on another
    # tab keeps that tab open, and the counts must follow the numbers)
    shiny::outputOptions(output, "toc_head", suspendWhenHidden = FALSE)
    # the shells: a sheet each, the TOC items it was taken for
    output$shells_head <- shiny::renderUI({
      p <- prepared()
      shiny::req(p, !is.null(p$shells))
      g <- p$shells$sheet[p$shells$guessed %in% TRUE]
      shiny::tagList(
        shiny::p(class = "small mb-1",
                 t("One request a shell sheet: the TOC items it holds go in it (candidates: the items the sheet was matched with, and why).")),
        if (length(g)) shiny::div(
          class = "alert alert-warning py-2 small",
          sprintf(t("%d shells with no number and no TOC item of their own (%s): the AI is asked to say what they are."),
                  length(g), paste(g, collapse = ", "))))
    })
    output$shells_table <- DT::renderDT({
      p <- prepared()
      shiny::req(p, !is.null(p$shells), nrow(p$shells))
      sh <- p$shells
      col <- function(v) if (is.null(v)) rep("", nrow(sh)) else ifelse(is.na(v), "", as.character(v))
      d <- data.frame(col(sh$sheet), col(sh$request), col(sh$numbers_in_sheet), col(sh$title_in_sheet),
                      ifelse(sh$guessed %in% TRUE, "?", ""), col(sh$candidates), col(sh$book),
                      stringsAsFactors = FALSE)
      names(d) <- c(t("sheet"), t("request"), t("Numbers in the sheet"), t("Title in the sheet"),
                    t("No number"), t("Candidates"), t("Workbook"))
      DT::datatable(d, rownames = FALSE, selection = "none",
                    options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE))
    }, server = FALSE)
    output$adam_head <- shiny::renderUI({
      p <- prepared()
      shiny::req(p)
      ds <- p$adam$datasets
      shiny::div(
        class = "small text-muted mb-1",
        sprintf(t("%d datasets, %d variables; no records are sent."), nrow(ds), sum(ds$variables)),
        " ",
        sprintf(t("A variable's values are shown up to %d (max_levels); the data files go by their names only."),
                used_levels() %||% 15L))
    })
    output$adam_table <- DT::renderDT({
      p <- prepared()
      shiny::req(p)
      v <- p$adam$variables
      keep <- input$datasets
      if (length(keep)) v <- v[v$dataset %in% keep, , drop = FALSE] else v <- v[0, , drop = FALSE]
      d <- v[intersect(c("dataset", "variable", "label", "kind", "levels", "codes"), names(v))]
      d[is.na(d)] <- ""
      # (the headers and a variable's kind in the app's words; a kind not
      # listed stays as it is)
      if ("kind" %in% names(d)) d$kind <- vapply(d$kind, t, "", USE.NAMES = FALSE)
      names(d) <- vapply(names(d), t, "", USE.NAMES = FALSE)
      DT::datatable(d, rownames = FALSE, selection = "none",
                    options = list(dom = "tp", pageLength = 50, ordering = FALSE, scrollX = TRUE))
    }, server = FALSE)
    # the sheets' roles as read (toc / shell / other), changed here: each
    # read after a change says every sheet's (tfl_ai_prepare(sheet_roles = ))
    # (before any change here: the roles kept with the study, ai/step1.yml,
    # for the sheets of that name the workbooks have)
    roles_set <- shiny::reactiveVal(NULL)
    roles_saved <- shiny::reactiveVal(NULL)
    roles_now <- function() {
      r <- roles_set()
      if (!is.null(r)) return(r)
      kept <- roles_saved()
      if (is.null(kept)) return(NULL)
      .ai_step1_roles(kept, sheet_tbl()$sheet)$roles
    }
    output$roles_ui <- shiny::renderUI({
      p <- prepared()
      shiny::req(p, nrow(p$sheets))
      sh <- p$sheets
      pick <- function(id, label, role) shiny::selectizeInput(
        ns(id), label, choices = sh$sheet, selected = sh$sheet[sh$role %in% role], multiple = TRUE,
        width = "100%")
      shiny::div(
        class = "small mb-2",
        shiny::p(class = "mb-1", t("What each sheet is read as. Move a sheet, then Apply and read again: a TOC sheet read as a shell (a topline TOC), a shell read as other (its number not in the TOC).")),
        shiny::div(class = "d-flex flex-wrap gap-2",
                   shiny::div(style = "flex: 1 1 12rem;", pick("role_toc", t("TOC sheets"), "toc")),
                   shiny::div(style = "flex: 1 1 12rem;", pick("role_other", t("Other sheets (not shells)"), "other"))),
        shiny::p(class = "text-muted mb-1", t("The rest are shells.")),
        .btn(ns("roles_apply"), t("Apply and read again"), class = "btn-sm btn-outline-primary"))
    })
    shiny::observeEvent(input$roles_apply, {
      p <- prepared()
      shiny::req(p)
      sh <- p$sheets$sheet
      r <- stats::setNames(rep("shell", length(sh)), sh)
      r[intersect(input$role_other, sh)] <- "other"
      r[intersect(input$role_toc, sh)] <- "toc"
      roles_set(r)
      read_now()
    })
    output$sheets_table <- DT::renderDT({
      p <- prepared()
      shiny::req(p)
      d <- p$sheets
      # (the roles and the hidden mark in the app's words, the headers too)
      if ("role" %in% names(d)) d$role <- vapply(as.character(d$role), t, "", USE.NAMES = FALSE)
      if ("hidden" %in% names(d)) d$hidden <- ifelse(d$hidden %in% TRUE, t("hidden"), "")
      names(d) <- vapply(names(d), t, "", USE.NAMES = FALSE)
      DT::datatable(d, rownames = FALSE, selection = "none",
                    options = list(dom = "t", paging = FALSE, ordering = FALSE))
    }, server = FALSE)

    # -- a coding agent (mode = "agent") ---------------------------------------
    # The study's mode: what was written last here, else the study's
    # AGENTS.md (tfl_ai_prepare(mode = "agent") writes it)
    # (one way now: the agent writes the SPEC drafts)
    mode_now <- shiny::reactive("agent")
    output$mode_now <- shiny::renderText(mode_now())
    shiny::outputOptions(output, "mode_now", suspendWhenHidden = FALSE)
    # the agent's prompt: tfl_ai_prepare()'s, else made again from the
    # study's folder (the app opened again)
    agent_prompt <- function() {
      pr <- shiny::isolate(prepared())
      if (!is.null(pr) && !isTRUE(pr$dry_run) && length(pr$agent_prompt) &&
          !is.na(pr$agent_prompt)) return(pr$agent_prompt)
      .aitab_agent_prompt(path())
    }
    # the one prompt for the agent: it works through the requests in the
    # folder's order, asks in its chat, stops and goes on there ("go on")
    output$agent_card <- shiny::renderUI({
      if (is.null(path())) return(NULL)
      ver()
      prepared()
      bslib::card(
        class = "mb-3",
        bslib::card_header(
          class = "d-flex flex-wrap gap-2 align-items-center",
          shiny::span(class = "me-auto", with_tip(
            t("The prompt"),
            t("One prompt for the whole study: paste it into the agent's chat. The agent does the requests below in their order and asks there; to stop and go on, say so in the chat."))),
          shiny::HTML(act("agent", "agent", c(copy = t("Copy the prompt"), view = t("View as text"))))),
        # (what the agent reads, before the prompt is handed over)
        shiny::div(class = "small text-muted ai-sends px-3 pt-2",
                   .ai_agent_reads_said(input$agent_reads, t)),
        shiny::tags$pre(class = "small mb-0 ai-prompt", agent_prompt()))
    })
    output$check_note_agent <- shiny::renderUI({
      if (isTRUE(dirty())) shiny::span(class = "small text-warning", t("Save first"))
    })
    shiny::observe({
      session$sendCustomMessage("ai-disable", list(id = ns("status_reread"), on = isTRUE(dirty())))
    })
    # Check: the drafts read and checked again (the reports taken in)
    shiny::observeEvent(input$status_reread, check_all())
    # A report's row of the check, opened: what its draft's `ai:` block says
    # -- what the agent assumed, what it left to confirm -- read only; a
    # place to confirm opens the report in the builder, its card in view
    # (the report copied into the study first)
    ai_block <- function(id, file) {
      cf <- collected()$confirm
      cf <- if (is.null(cf)) NULL else cf[cf$output_id == id, , drop = FALSE]
      f <- if (!is.na(file) && nzchar(file)) file.path(path(), file)
      y <- if (!is.null(f) && file.exists(f)) tryCatch(tflspec::tfl_read_output(f)$ai, error = function(e) NULL)
      asm <- y$assumptions %||% list()
      # (copied into the study: its own spec/outputs/<id>.yml -- the check
      # reads the draft, ai/spec/outputs, either way)
      adopted <- file.exists(file.path(tflspec::.study_path("outputs", path()), paste0(id, ".yml")))
      .ai_notes_block(asm, cf, id, adopted, ns(""), t)
    }
    output$result_all <- shiny::renderUI({
      co <- collected()
      # (6-6-1-2-7: at its report; above the table where that has no row)
      gone <- api_fix$rewritten()
      gone_at <- function(ids) lapply(unique(gone$output_id[gone$output_id %in% ids]), function(id) {
        .ai_rewritten_note(gone[gone$output_id == id, , drop = FALSE], ns, t)
      })
      if (is.null(co)) {
        return(shiny::tagList(gone_at(gone$output_id), shiny::p(
          class = "small text-muted mt-2", t("Check reads the AI's SPEC drafts. Every report the AI drafted is in step 4."))))
      }
      r <- co$reports
      cls <- c(ok = "text-success", warning = "text-warning-emphasis", error = "text-danger",
               `no answer` = "text-muted")
      cf <- co$confirm
      n_cf <- function(id) if (is.null(cf)) 0L else sum(cf$output_id == id)
      lv_cls <- c(OK = "text-success", WARNING = "text-warning-emphasis", ERROR = "text-danger",
                  `no draft` = "text-muted")
      # an ERROR or WARNING row's fix text, for the agent's chat (its
      # request's: one report a request)
      # each report's level: r$status, the one the status line and step 4
      # have too (the collect's, raised by the check -- the build -- where it
      # finds worse: .ai_merge_levels()); its fix text, tflspec's
      # (tfl_check_fix_text())
      fixes <- co$checks$fix
      # (6-6-1-2-2: sent from here through the API; when it cannot be, why)
      off <- if (any(r$status %in% c("error", "warning"))) api_fix$why() else ""
      level_of <- function(i) .ai_check_level(.ai_state_of(r)[i])
      # (WARNING whose finding still stops a program says so, 6-5-1-8)
      cell_of <- function(i) {
        if (isTRUE(r$noprog[i])) .ai_noprog_cell(t("WARNING (no program yet)")) else t(level_of(i))
      }
      fix_btn <- function(i) {
        id <- r$output_id[i]
        if (length(fixes) && id %in% names(fixes) && !is.na(fixes[[id]])) {
          return(shiny::tagList(shiny::HTML(act("fix", id, c(copy = t("Copy the fix text"), view = t("View")))),
                                .ai_fix_button(ns, id, nzchar(off), t)))
        }
        if (!r$status[i] %in% c("error", "warning") || is.na(r$repair[i])) return(NULL)
        shiny::tagList(
          shiny::HTML(act("repair", r$request[i], c(copy = t("Copy the fix text"), view = t("View")))),
          # (not where only another draft of the request has the error)
          if (!identical(r$first[i], .ai_other_error_text(r$request[i]))) .ai_fix_button(ns, id, nzchar(off), t))
      }
      shiny::tagList(
        if (!is.null(co$time)) shiny::div(class = "small text-muted mt-2",
                                          sprintf(if (isTRUE(co$kept)) {
                                            t("Checked %s (kept from before the app was closed; the drafts have not changed since)")
                                          } else t("Checked %s"), format(co$time, "%Y-%m-%d %H:%M"))),
        if (check_old()) shiny::div(class = "small text-warning-emphasis ai-check-old",
                                    t("The drafts have changed since this check: check again.")),
        gone_at(setdiff(gone$output_id, r$output_id)),
        shiny::tags$table(
          class = "table table-sm small mt-2 ai-result-all",
          if (nzchar(off)) shiny::tags$caption(class = "caption-top small text-muted py-1", off),
          shiny::tags$thead(shiny::tags$tr(lapply(c(t("Report ID (output_id)"), t("Check"), t("To confirm"),
                                                    t("first problem"), ""), function(h) shiny::tags$th(class = "text-nowrap", h)))),
          shiny::tags$tbody(lapply(seq_len(nrow(r)), function(i) {
            k <- n_cf(r$output_id[i])
            shiny::tagList(
              shiny::tags$tr(
                shiny::tags$td(r$output_id[i]),
                shiny::tags$td(class = { lc <- unname(lv_cls[level_of(i)]); if (is.na(lc)) "" else lc },
                               cell_of(i)),
                shiny::tags$td(class = "text-nowrap",
                               if (k) shiny::span(class = "text-warning", sprintf(t("%d to confirm"), k)) else ""),
                # (gives way: a long path in it breaks anywhere, the buttons keep their column)
                shiny::tags$td(style = "overflow-wrap: anywhere; min-width: 8rem;",
                               if (is.na(r$first[i])) "" else .ai_reason_words(r$first[i], t)),
                # (the buttons one below the other, none broken inside: the column is as wide as they need)
                shiny::tags$td(class = "text-nowrap", shiny::div(class = "d-flex flex-column align-items-start gap-1", fix_btn(i)))),
              if (r$output_id[i] %in% gone$output_id) shiny::tags$tr(shiny::tags$td(
                colspan = 5, class = "border-0 pt-0", gone_at(r$output_id[i]))),
              # (opened: what the draft's ai: block says)
              if (!r$status[i] %in% "no answer") shiny::tags$tr(shiny::tags$td(
                colspan = 5, class = "border-0 pt-0",
                shiny::tags$details(
                  shiny::tags$summary(class = "text-muted", t("What the agent assumed and left to confirm")),
                  ai_block(r$output_id[i], r$file[i])))))
          }))))
    })

    # step 1 filled from outside the tab (the New study dialog's AI sample):
    # a new study, its ID and title, the workbooks, the ADaM folder, its spec
    # and the references -- what a person would type; nothing is read yet
    # (mode = "open": the study just made and opened, `path` its folder --
    # its references kept when the study's change reaches the tab)
    prefill <- function(x) {
      open <- identical(x$mode, "open")
      shiny::updateRadioButtons(session, "study_mode", selected = if (open) "open" else "new")
      if (!open) {
        shiny::updateTextInput(session, "new_id", value = x$study_id %||% "")
        shiny::updateTextInput(session, "new_title", value = x$title %||% "")
      }
      kept_for <<- x$path
      shiny::updateTextInput(session, "toc_path", value = x$toc %||% "")
      shiny::updateTextAreaInput(session, "shell_paths",
                                 value = paste(x$shells %||% character(), collapse = "\n"))
      shiny::updateTextInput(session, "adam_dir", value = x$adam %||% "")
      shiny::updateTextInput(session, "adam_spec", value = x$adam_spec %||% "")
      refs(character())
      if (length(x$docs)) ref_add(x$docs)
      bslib::nav_select("step", "prepare", session = session)
      invisible(TRUE)
    }

    # -- step 1 filled from the study's ai/prepare.yml (else ai/step1.yml) ------
    # tflspec's file (the last call that wrote the requests) and ai/step1.yml
    # (also written at a dry run): the newer one, to the second, a tie
    # prefers tflspec's; one only, that one (a tflspec without it: step1.yml);
    # tflspec's file it cannot read leaves the fields at their defaults and
    # says so (step1_note).  A field the file does
    # not have keeps its default.
    # When a study is opened (or the tab first shows one).  A path kept that
    # is not there now is still put in -- the field's own check says so
    # (the docs list too); the roles apply to the sheets of that name, and
    # those of sheets that are gone are listed (step1_note).
    step1_from <- shiny::reactiveVal(NULL)
    step1_error <- shiny::reactiveVal(NULL)
    # Step 1 back to empty (and the defaults): every input, the read and
    # what hangs on it -- another study's step 1 never shows the last one's
    reset_step1 <- function(p) {
      prepared(NULL)
      prep_for(NULL)
      prep_error(NULL)
      used_levels(NULL)
      read_with(NULL)
      read_size(NULL)
      refs(character())
      roles_set(NULL)
      step1_pending$ds_fresh <- TRUE
      step1_pending$datasets <- NULL
      ds_box$all <- ds_box$ticked <- NULL
      step1_gone$toc <- shiny::isolate(input$toc_file)$datapath
      step1_gone$shells <- shiny::isolate(input$shell_files)$datapath
      step1_gen(shiny::isolate(step1_gen()) + 1L)
      session$sendCustomMessage("ai-clear-uploads", list(ids = c(ns("toc_file"), ns("shell_files"))))
      # (an update only for a field that is not at its default: a study
      # opened on a fresh screen sends nothing)
      off <- function(id, default) {
        v <- shiny::isolate(input[[id]])
        !is.null(v) && !identical(as.character(v), as.character(default))
      }
      if (off("toc_path", "")) shiny::updateTextInput(session, "toc_path", value = "")
      if (off("shell_paths", "")) shiny::updateTextAreaInput(session, "shell_paths", value = "")
      # (the ADaM folder: the study's own follows the study, above; one
      # typed or chosen for the other study goes to this study's)
      now <- trimws(shiny::isolate(input$adam_dir) %||% "")
      if (nzchar(now) && !identical(now, adam_auto)) {
        adam_auto <<- .ai_adam_auto(if (!is.null(p)) shiny::isolate(rv$study), new_id = "", root = studies_root())
        shiny::updateTextInput(session, "adam_dir", value = adam_auto)
      }
      if (off("adam_spec", "")) shiny::updateTextInput(session, "adam_spec", value = "")
      lang_now <- if (identical(lang, "ja")) "Japanese" else "English"
      if (off("language", lang_now)) shiny::updateSelectInput(session, "language", selected = lang_now)
      if (off("agent_reads", character())) {
        shiny::updateCheckboxGroupInput(session, "agent_reads", selected = character())
      }
      if (off("agent_max_reads", 3L)) shiny::updateNumericInput(session, "agent_max_reads", value = 3L)
      if (off("ref_path", "")) shiny::updateTextInput(session, "ref_path", value = "")
      if (off("max_levels", 15L)) shiny::updateNumericInput(session, "max_levels", value = 15L)
      if (off("datasets", character())) {
        shiny::updateCheckboxGroupInput(session, "datasets", choices = character(), selected = character())
      }
      if (off("toc_sheet", "")) {
        shiny::updateSelectInput(session, "toc_sheet", choices = stats::setNames("", t("guess")), selected = "")
      }
      if (off("sheets", character())) {
        shiny::updateSelectizeInput(session, "sheets", choices = character(), selected = character())
      }
      toc_from("upload")
      invisible(TRUE)
    }
    # (not for the study the requests were just written for, or just made
    # with step 1 filled from outside: its fields are those)
    kept_for <- NULL
    restore_step1 <- function(p) {
      np <- function(x) if (is.null(x)) "" else normalizePath(x, "/", mustWork = FALSE)
      same <- identical(np(kept_for), np(p)) || identical(np(shiny::isolate(prep_for())), np(p))
      if (is.null(p) || !same) reset_step1(p)
      kept_for <<- NULL
      pr <- if (!is.null(p)) .ai_step1_prepared(p)
      from <- "ai/prepare.yml"
      x <- pr$x
      if (is.null(pr$error) && !is.null(p)) {
        f1 <- .ai_step1_file(p)
        newer <- !is.null(x) && file.exists(f1) &&
          floor(as.numeric(file.mtime(f1))) > floor(as.numeric(pr$time))
        if (is.null(x) || newer) {
          x <- .ai_step1_read(p)
          from <- "ai/step1.yml"
        }
      }
      step1_error(pr$error)
      roles_set(NULL)
      roles_saved(x$sheet_roles)
      step1_pending$toc_sheet <- NULL
      step1_pending$sheets <- NULL
      step1_pending$general <- NULL
      # (6-2-3-1-10-2: kept with the study, chosen or left empty -- the
      # screen's own file always says it, ai/prepare.yml only what was chosen)
      step1_pending$sheets_kept <- !is.null(x$sheets) || (!is.null(p) && file.exists(.ai_step1_file(p)))
      step1_from(if (!is.null(x)) from)
      # (no step 1 kept yet: the documents the study already has in ai/docs/ stand in the list
      # at once, so that nobody adds them a second time)
      if (is.null(x)) {
        refs(if (!is.null(p)) .ai_docs_in_study(p) else character())
        return(invisible(FALSE))
      }
      shiny::updateTextInput(session, "toc_path", value = x$toc %||% "")
      shiny::updateTextAreaInput(session, "shell_paths", value = paste(x$shells, collapse = "\n"))
      if (length(x$adam)) shiny::updateTextInput(session, "adam_dir", value = x$adam)
      shiny::updateTextInput(session, "adam_spec", value = x$adam_spec %||% "")
      if (!is.null(x$language)) shiny::updateSelectInput(session, "language", selected = x$language)
      if (!is.null(x$agent_reads)) shiny::updateCheckboxGroupInput(session, "agent_reads", selected = x$agent_reads)
      if (!is.null(x$agent_max_reads)) shiny::updateNumericInput(session, "agent_max_reads", value = x$agent_max_reads)
      if (!is.null(x$max_levels)) shiny::updateNumericInput(session, "max_levels", value = x$max_levels)
      refs(x$docs %||% character())
      # (the sheets: chosen once the workbooks' sheet names are known; until
      # then, and when the workbook is gone, the names kept are the choices)
      step1_pending$toc_sheet <- x$toc_sheet
      step1_pending$sheets <- x$sheets
      step1_pending$datasets <- x$datasets
      if (length(x$toc_sheet) && nzchar(x$toc_sheet)) {
        shiny::updateSelectInput(session, "toc_sheet",
                                 choices = c(stats::setNames("", t("guess")), stats::setNames(x$toc_sheet, x$toc_sheet)),
                                 selected = x$toc_sheet)
      }
      if (length(x$sheets)) {
        shiny::updateSelectizeInput(session, "sheets", choices = x$sheets, selected = x$sheets)
      }
      invisible(TRUE)
    }
    # (the study read again -- a connection chosen, a save -- is the same study:
    # what is typed in step 1 stays)
    step1_of <- NULL
    shiny::observeEvent(path(), {
      p <- path()
      if (!is.null(p) && identical(p, step1_of)) return()
      step1_of <<- p
      restore_step1(p)
    }, ignoreNULL = FALSE)
    output$step1_note <- shiny::renderUI({
      from <- step1_from()
      err <- step1_error()
      kept <- roles_saved()
      gone <- if (is.null(roles_set()) && !is.null(kept) && !is.null(sheet_tbl())) {
        .ai_step1_roles(kept, sheet_tbl()$sheet)$gone
      }
      shiny::tagList(
        if (!is.null(from)) shiny::div(class = "small text-muted mb-2",
                                       if (identical(from, "ai/prepare.yml")) {
                                         t("Step 1 was filled from the study's ai/prepare.yml.")
                                       } else t("Step 1 was filled from the study's ai/step1.yml.")),
        if (!is.null(err)) shiny::div(class = "small text-danger mb-2",
                                      sprintf(t("The saved settings of step 1 could not be read: %s"), err)),
        if (length(gone)) shiny::div(
          class = "small text-warning mb-2",
          sprintf(t("Sheet roles kept for sheets that are not in the workbooks now (kept until the roles are applied again): %s"),
                  paste(gone, collapse = ", "))))
    })
    output$adam_spec_check <- shiny::renderUI({
      msg <- .ai_adam_spec_problem(input$adam_spec, t)
      if (!is.null(msg)) shiny::div(class = "small text-danger mb-2", msg)
    })

    list(requests = requests, collected = collected, prepared = prepared, kit = kit,
         mode = mode_now, prefill = prefill, api_jobs = api_jobs, api_questions = api_questions,
         text = function(id, what = "request") shiny::isolate(text_of(what, id)))
  })
}

# What an agent reads on this PC, in a line (6-6-4-3-1); `reads`: the files
# it may open besides ai/ (agent_reads): the ADaM's hold the subjects' rows
.ai_agent_reads_said <- function(reads, t) {
  paste(c(t("The agent reads, on this PC: the prompt files in ai/, each report's program, the numbers in its tables, and the pictures of its figures (not of a figure that shows single subjects). Those hold no rows of the data; a subject's ID you write in an answer or a draft is read too, so do not write one. The built files (a listing's RTF, the picture of such a figure) do hold them: the agent is told not to open them."),
          if ("adam" %in% reads) t("You let the agent open the ADaM folder (agent_reads): it can read the subjects' rows and IDs there.")),
        collapse = " ")
}

# What the API is sent, in a line (6-6-4-3-1)
.ai_api_sends_said <- function(t) {
  t("The API is sent: the prompt files, each report's program, the numbers in its tables, and the pictures of its figures (not of a figure that shows single subjects; the words in a picture are not looked at). The rows of the data are never sent. A subject's ID in a text you wrote stops the send. An ID that is only a number may not be found: do not write one in an answer or a draft.")
}
