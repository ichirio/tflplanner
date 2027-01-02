# app_server(): double -- moved from R/app.R as it was.  Run in
# app_server()'s environment (.srv_part()); what it makes is copied back
# there for the parts after it (.srv_keep()).
.srv_double <- function() {
  # double programming: the report's own ARD against the one taken in
  imp_compare <- function(id, file) {
    cmp <- guarded(compare_imported_ard(imp_study(), id, file))
    if (is.null(cmp)) return()
    same <- isTRUE(cards::is_ard_equal(cmp))
    shiny::showModal(shiny::modalDialog(
      title = sprintf(t("%s: its own ARD and %s"), id, file), size = "l", easyClose = TRUE,
      shiny::div(class = if (same) "alert alert-success py-1" else "alert alert-warning py-1",
                 if (same) t("They agree.") else t("They differ:")),
      if (!same) shiny::div(class = "rp-code",
                            shiny::pre(paste(utils::capture.output(print(cmp)), collapse = "\n"))),
      footer = shiny::modalButton(t("Close"))))
  }
  shiny::observeEvent(input$imp_compare, {
    r <- imp_row()
    shiny::req(r)
    o <- trimws(strsplit(r$outputs %||% "", "|", fixed = TRUE)[[1L]])
    id <- if (!is.null(current()) && current() %in% c(o, .imports_used_by(rv$p$spec$outputs, r$file)))
      current() else o[nzchar(o)][1L]
    if (is.na(id %||% NA)) return(notify(t("The ARD names no report: choose one in Make a report."), "warning"))
    imp_compare(id, r$file)
  })
  shiny::observeEvent(input$imp_compare_cur, {
    f <- .ard_import_of(rv$p, current())
    shiny::req(f)
    imp_compare(current(), f)
  })
  # a double click on a report's row: its ARD definition, on the left
  shiny::observeEvent(input$ard_state_dbl, {
    id <- input$ard_state_dbl
    if (!id %in% output_ids(rv$p)) return()
    shiny::updateCheckboxInput(session, "ard_all", value = FALSE)
    shiny::updateSelectInput(session, "target", selected = id)
    bslib::nav_select("ard_sheet", "analyses")
  })
  # below the table: what the last preview printed, or -- a row chosen --
  # that output's log in the latest official run of the ARD
  output$ard_log <- shiny::renderText({
    shiny::req(has_study())
    ard_log_ver()
    rv$status_ver
    d <- ard_state()
    i <- input$ard_state_rows_selected
    if (!length(i)) {
      pv <- ard_preview_out()
      if (is.null(pv)) return(t("Choose a row to see its log in the latest official run."))
      return(paste(c(sprintf(t("# Preview of %s (not kept)"), pv$id), "",
                     pv$text), collapse = "\n"))
    }
    id <- d$output_id[i]
    b <- list_batches(current_study())
    b <- b[b$what %in% c("ard", "all"), , drop = FALSE]
    log <- if (nrow(b)) file.path(b$path, "logs", "ard",
                                  sub("[.][Rr]$", ".log", .ard_prog_name(id))) else character()
    log <- log[file.exists(log)]
    if (!length(log)) {
      return(sprintf(t("%s has no official run yet."), id))
    }
    paste(c(paste("#", normalizePath(log[1L], "/", FALSE)), "",
            readLines(log[1L], warn = FALSE, encoding = "UTF-8")),
          collapse = "\n")
  })

  # -- listings and figures ------------------------------------------------
  # The form is drawn per report with fresh input ids (as the builder's),
  # so an input of another report's form is never read as this one's.
  lf_env <- new.env()
  session$userData$lf_env <- lf_env
  lf_env$n <- 0L
  lf_drawn <- shiny::reactiveVal(0L)
  lf_id <- function(x) paste0("lf", lf_env$n, "_", x)
  # what is typed in a field and refused, by report and field (`value`; `was`,
  # the report's own then): in the field again when the form is drawn again
  lf_env$refused <- list()
  shiny::observeEvent(list(study_open(), rv$discard_ver), lf_env$refused <- list(), priority = 10000)
  # (said again only when it is another: the form hangs on it, and drawn anew
  # at any change of the study it lost an edit that waited to be written)
  lf_type <- shiny::reactiveVal("none")
  shiny::observe({
    id <- current()
    lf_type(if (is.null(id)) "none" else report_info(rv$p, id)$type)
  }, priority = 10000)
  catalog <- shiny::reactive({
    d <- .study_rows(rv$p, "datasets")
    d[!is.na(d$dataset), , drop = FALSE]
  })
  dataset_columns <- function(ds) {
    d <- catalog()
    pth <- d$path[match(ds, d$dataset)]
    if (length(pth) != 1L || is.na(pth)) return(character())
    made <- .dataset_made(rv$study$path, rv$p, ds)
    if (!is.null(made)) return(names(made))
    f <- .data_file(rv$study$path, pth)
    if (!file.exists(f)) return(character())
    k <- paste(f, file.mtime(f))
    if (is.null(ard_cols[[k]])) {
      ard_cols[[k]] <- tryCatch(names(read_data_head(f, 1L)),
                                error = function(e) character())
    }
    ard_cols[[k]]
  }
  output$lf_note <- shiny::renderUI({
    msg <- switch(lf_type(),
      none = t("Choose a Listing report on the left."),
      table = sprintf(t("This is a Table: it is made in step %s, the table builder's cards."), .step_no("content")),
      figure = t("This is a Figure: it is made in Make the figure."))
    # a listing's: the (i) of its form's heading
    if (identical(lf_type(), "listing")) return(NULL)
    shiny::div(class = "alert alert-info py-2 small", msg)
  })
  # ---- a step of the report's own code (R/step_code.R) -----------------------
  # Each of the data step and the content step is the definition (GUI) or
  # the report's own R: a step whose code is not blank is that code.  The
  # switch at the top of each step shows the code's editor; [GUI] again
  # with code there asks before the code goes.
  code_wanted <- shiny::reactiveValues()
  step_is_code <- function(step) {
    id <- current()
    if (is.null(id) || !has_study()) return(FALSE)
    .is_code_step(rv$p, id, step) || isTRUE(code_wanted[[paste(id, step)]])
  }
  yes <- function(x) if (isTRUE(x)) "yes" else "no"
  output$data_is_code <- shiny::renderText(yes(step_is_code("data")))
  output$content_is_code <- shiny::renderText(yes(step_is_code("content")))
  # what a step of its own code reads (its datasets, its ARD): above the
  # data step's code; a figure of its own code reads them for its content
  output$data_inputs <- shiny::renderText({
    id <- current()
    yes(step_is_code("data") ||
          (identical(report_kind(), "figure") && !is.null(id) && step_is_code("content")))
  })
  for (o in c("data_is_code", "content_is_code", "data_inputs")) {
    shiny::outputOptions(output, o, suspendWhenHidden = FALSE)
  }
  mode_bar <- function(step) {
    id <- current()
    shiny::req(!is.null(id), has_study())
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-center mb-2 small",
      shiny::radioButtons(paste0(step, "_mode"), NULL,
                          stats::setNames(c("gui", "code"), c("GUI", t("R program"))),
                          selected = if (step_is_code(step)) "code" else "gui",
                          inline = TRUE),
      help_tip(t("R program: this step is your own R code instead of the definition.")),
      # the rules the code follows, in full
      shiny::actionLink(paste0(step, "_rules"), t("The rules"), class = "small"))
  }
  rules_dialog <- function() shiny::showModal(shiny::modalDialog(
    title = t("A step of your own R: the rules"), .code_rules_ui(t),
    easyClose = TRUE, footer = shiny::modalButton(t("Close"))))
  shiny::observeEvent(input$data_rules, rules_dialog())
  shiny::observeEvent(input$content_rules, rules_dialog())
  output$data_mode_bar <- shiny::renderUI({
    rv$ver
    mode_bar("data")
  })
  output$content_mode_bar <- shiny::renderUI({
    rv$ver
    mode_bar("content")
  })
  mode_pending <- shiny::reactiveVal(NULL)
  for (st in c("data", "content")) local({
    step <- st
    shiny::observeEvent(input[[paste0(step, "_mode")]], {
      id <- current()
      shiny::req(!is.null(id))
      key <- paste(id, step)
      want <- input[[paste0(step, "_mode")]]
      if (identical(want, "code")) {
        code_wanted[[key]] <- TRUE
        return()
      }
      code_wanted[[key]] <- FALSE
      # code there: it goes only when asked
      if (.is_code_step(rv$p, id, step)) {
        mode_pending(list(id = id, step = step))
        shiny::showModal(shiny::modalDialog(
          title = t("Back to the definition?"),
          shiny::p(sprintf(t("%s's %s step is your code: it goes, and the definition makes the step again."),
                           id, t(step))),
          footer = shiny::tagList(.btn("mode_keep", t("Keep the code")),
                                  .btn("mode_drop", t("Remove the code"), class = "btn-danger"))))
      }
    }, ignoreInit = TRUE)
  })
  shiny::observeEvent(input$mode_keep, {
    shiny::removeModal()
    m <- mode_pending()
    if (!is.null(m)) {
      code_wanted[[paste(m$id, m$step)]] <- TRUE
      shiny::updateRadioButtons(session, paste0(m$step, "_mode"), selected = "code")
    }
  })
  shiny::observeEvent(input$mode_drop, {
    shiny::removeModal()
    m <- mode_pending()
    shiny::req(!is.null(m))
    p2 <- guarded(set_step_code(rv$p, m$id, m$step, NA))
    if (!is.null(p2)) rv$p <- p2
    bump()
  })
  # the datasets a step of its own code reads, and its ARD
  output$uc_inputs <- shiny::renderUI({
    rv$ver
    id <- current()
    shiny::req(!is.null(id), has_study())
    p <- shiny::isolate(rv$p)
    cat_ds <- shiny::isolate(catalog())
    have <- report_datasets(p, id)
    k <- report_kind()
    shiny::div(
      class = "rp-b-card mb-2",
      .for_report(shiny::selectizeInput(
        "uc_ds", t("Data it reads (the program reads them first, by their names in lower case)"),
        .ds_choices(cat_ds, have), selected = have, multiple = TRUE, width = "100%"), id),
      # its ARD as `ard`: a table's own or taken in; a figure's as its ARD
      # source says (below)
      shiny::uiOutput("uc_ard_state"))
  })
  output$uc_ard_state <- shiny::renderUI({
    id <- current()
    shiny::req(!is.null(id), has_study())
    rv$ard_ver
    rv$ver
    # (a figure's: a table's data code makes its data itself)
    if (!identical(report_kind(), "figure")) return(NULL)
    s <- rv$study
    s$planner <- rv$p
    st <- .code_ard_state(s, id)
    line <- switch(st$kind,
      import = shiny::div(class = "small text-success",
                          sprintf(t("It reads the ARD taken in (%s)."), st$file)),
      table = shiny::div(class = "small text-success",
                         sprintf(t("It reads %s's ARD."), st$id)),
      own = shiny::div(class = if (st$built) "small text-success" else "small text-warning",
                       if (st$built) sprintf(t("Its ARD definition has %d analyses (built)."), st$n) else
                         sprintf(t("Its ARD definition has %d analyses, not built yet: build them in step %s (analysis)."), st$n, .step_no("ard"))),
      none = shiny::div(class = "small text-muted",
                        t("No ARD: `ard` is not in reach (add analyses, or take an ARD in, to have it).")))
    shiny::tagList(line, if (!identical(st$kind, "none")) shiny::div(
      class = "small text-muted",
      t("`ard` is this report's rows of the ARD (a cards ARD); normalize_ard(ard) makes it a table's shape.")))
  })
  # only the user's change, of the report it was drawn for (#418): a value
  # sent as it is drawn (none, for a report without data) can arrive after
  # the next report is chosen
  shiny::observeEvent(input$uc_ds_by, {
    id <- current()
    shiny::req(!is.null(id), has_study())
    ds <- .report_pick(input$uc_ds_by, id)
    if (is.null(ds)) return()
    if (!identical(sort(toupper(ds)), sort(report_datasets(rv$p, id)))) {
      p2 <- guarded(set_report_datasets(rv$p, id, ds))
      if (!is.null(p2)) rv$p <- p2
    }
  }, ignoreInit = TRUE, ignoreNULL = FALSE)
  # the rules' check of a step's code (tflspec::tfl_check_code()), under it
  code_check_ui <- function(step) {
    id <- current()
    shiny::req(!is.null(id), has_study())
    r <- tryCatch(.check_step_code(rv$p, id, step), error = function(e) NULL)
    if (!NROW(r)) return(NULL)
    r <- .review_language(r, lang)
    shiny::tagList(lapply(seq_len(nrow(r)), function(i) shiny::div(
      class = paste("small", if (identical(r$level[i], "error")) "text-danger" else "text-warning-emphasis"),
      r$message[i])))
  }
  output$dc_check <- shiny::renderUI(code_check_ui("data"))
  output$cc_check <- shiny::renderUI(code_check_ui("content"))
  # the code run as its program runs it, up to the report: what it left
  uc_res <- shiny::reactiveVal(NULL)
  # (of the study, the report, the code run and the lines it reads of the setup,
  # the last save's: another of these, and the result goes)
  uc_of <- function() {
    id <- current()
    s <- rv$study
    s$planner <- rv$p
    # safe: code that cannot be made is not the code that was run
    list(study_open(), id, tryCatch(
      list(data_lines(s$planner, id, todo = FALSE), .ard_made_now(s, id)$setup_code(id, s$path)),
      error = function(e) NULL))
  }
  uc_ran <- new.env(parent = emptyenv())
  shiny::observe({
    rv$saved
    # (a program file written in the study: its setup may be another one)
    rv$status_ver
    if (!is.null(uc_res()) && !identical(uc_of(), uc_ran$of)) uc_res(NULL)
  }, priority = 9000)
  uc_run <- function() {
    id <- current()
    shiny::req(!is.null(id))
    s <- rv$study
    s$planner <- rv$p
    # (a note from an earlier run, "no code yet", is gone once it has run)
    res <- guarded(preview_code(s, id), note_id = "uc_run_error", duration = 6)
    if (!is.null(res)) shiny::removeNotification("uc_run_error")
    uc_ran$of <- uc_of()
    uc_res(res)
  }
  shiny::observeEvent(input$dc_run, uc_run())
  shiny::observeEvent(input$cc_run, uc_run())
  uc_result <- function() {
    res <- uc_res()
    if (is.null(res)) return(shiny::p(class = "small text-muted", t("Not run yet.")))
    if (!is.null(res$error)) {
      miss <- regmatches(res$error, regexec("object '([A-Za-z0-9_.]+)' not found", res$error))[[1L]]
      ds <- catalog()$dataset
      hint <- if (length(miss) == 2L && toupper(miss[2L]) %in% toupper(ds))
        sprintf(t("Add %s to the data it reads."), toupper(miss[2L]))
      where <- if (!is.na(res$code_line %||% NA)) sprintf(
        t("Line %d of the %s step's code: "), res$code_line, t(res$code_step))
      return(shiny::tagList(
        shiny::div(class = "alert alert-danger py-1 small",
                   if (!is.null(where)) shiny::strong(where),
                   res$error, if (!is.null(hint)) shiny::div(hint)),
        shiny::tags$details(shiny::tags$summary(class = "small", t("Log")),
                            shiny::div(class = "rp-code", shiny::pre(res$log)))))
    }
    parts <- .code_preview_parts(res$content)
    shiny::tagList(
      shiny::div(class = "alert alert-success py-1 small",
                 sprintf(t("It ran: %d table page(s), %d figure(s)."),
                         length(parts$pages), length(parts$figures))),
      if (length(parts$pages)) preview_html(parts$pages[1L], max_pages = 1L),
      if (length(parts$figures)) shiny::tags$img(
        src = paste0("data:image/png;base64,", jsonlite::base64_enc(parts$figures[[1L]])),
        style = "max-width: 100%; height: auto; display: block;"))
  }
  output$dc_result <- shiny::renderUI(uc_result())
  output$cc_result <- shiny::renderUI(uc_result())
  # The listing's form, drawn once in two places: its data (the dataset and
  # the condition) in the data step, the rest (type, rows per page,
  # code lists, order) in Content.  One reactive makes both, so the inputs
  # are drawn together (their ids share the counter) and read together.
  lf_datasets <- p_part(function(p) .study_rows(p, "datasets")$dataset)
  lf_form_parts <- shiny::reactive({
    rv$ver
    lf_datasets()
    type <- lf_type()
    shiny::req(identical(type, "listing"))
    id <- current()
    p <- shiny::isolate(rv$p)
    lf_env$n <- lf_env$n + 1L
    lf_drawn(lf_env$n)
    lf_env$id <- id
    l <- lf_rows(p, "listings", id)
    lv <- function(k, d = "") if (nrow(l) && !is.na(l[[k]][1L])) l[[k]][1L] else d
    lt <- listing_types()
    # a value the choices do not have (a type of one's own, a dataset not
    # in the catalog) is offered as it is, not replaced by the first
    type_ch <- stats::setNames(lt$type, lt$label)
    if (nzchar(lv("type")) && !lv("type") %in% type_ch) {
      type_ch <- c(type_ch, stats::setNames(lv("type"), lv("type")))
    }
    ds_choices <- .ds_choices(shiny::isolate(catalog()), lv("dataset"))
    mr <- suppressWarnings(as.numeric(lv("max_rows", NA)))
    # the fields as drawn: an edit writes only the fields that differ
    lf_env$last <- list(type = lv("type", .copy_setting("listing_type", "multiline")),
                        dataset = lv("dataset"), where = lv("where"),
                        sort = lv("sort"), then = .listing_then(p, id),
                        max_rows = if (is.na(mr)) "" else as.character(mr))
    shown <- function(k) {
      x <- lf_env$refused[[id]][[k]]
      if (!is.null(x) && identical(x$was, lf_env$last[[k]])) x$value else lf_env$last[[k]]
    }
    lf_env$marked <- character()
    # (a condition and an order are of a dataset's records)
    of_data <- function(field) {
      if (nzchar(lf_env$last$dataset)) return(field)
      q <- htmltools::tagQuery(field)
      for (tag in c("input", "textarea")) q$find(tag)$addAttrs(disabled = NA)
      q$allTags()
    }
    list(
      data = shiny::div(
        class = "rp-b-card",
        shiny::h6(with_tip(t("The data the listing reads"), t("The listing's data: a dataset of the catalog, a condition, and R of your own after them."))),
        shiny::div(
          class = "d-flex flex-wrap gap-2",
          shiny::selectInput(lf_id("dataset"), t("Dataset"),
                             c(stats::setNames("", "-"), ds_choices),
                             selected = lv("dataset"), width = "200px")),
        of_data(shiny::textInput(lf_id("where"), with_tip(t("Condition (R)"), t(.lf_greyed)), value = shown("where"),
                                 width = "100%",
                                 placeholder = paste(t("e.g."), "AESEV == \"SEVERE\""))),
        of_data(shiny::textAreaInput(lf_id("then"), with_tip(t("R code added (then)"), c(
          t("One more step of the data's pipe. It runs after the condition and the order."), t(.lf_greyed))),
          value = shown("then"), rows = 2, width = "100%", resize = "vertical",
          placeholder = paste(t("e.g."), "dplyr::mutate(AESEV = toupper(AESEV))")))),
      main = shiny::div(
        class = "rp-b-card",
        shiny::h6(with_tip(t("Listing"), t("A listing: its data (a dataset of the catalog, a condition, an order) and its columns."))),
        shiny::div(
          class = "d-flex flex-wrap gap-2",
          shiny::selectInput(lf_id("type"), t("Type"), type_ch,
                             selected = lf_env$last$type, width = "200px"),
          # (rp-number: the page says a text the browser cannot read)
          htmltools::tagQuery(shiny::numericInput(lf_id("max_rows"), t("Rows per page"),
                                                  value = shown("max_rows"), min = 1, width = "140px"))$
            find("input")$addClass("rp-number")$allTags()),
        of_data(shiny::textInput(lf_id("sort"), with_tip(t("Order"), c(
          t("| between variables, - for descending; a column with a code list sorts in the list's order"), t(.lf_greyed))),
          value = shown("sort"), width = "100%",
          placeholder = paste(t("e.g."), "TRTA | USUBJID | ASTDT")))))
  })
  output$lf_form <- shiny::renderUI(lf_form_parts()$main)
  output$lf_data_form <- shiny::renderUI(lf_form_parts()$data)
  # (both are drawn while the other step is shown: the form is read whole)
  shiny::outputOptions(output, "lf_form", suspendWhenHidden = FALSE)
  shiny::outputOptions(output, "lf_data_form", suspendWhenHidden = FALSE)
  # the form's values back to the listing's row
  lf_values <- shiny::reactive({
    lf_drawn()
    shiny::req(identical(lf_env$id, current()), identical(lf_type(), "listing"))
    get <- function(x) input[[lf_id(x)]]
    # (the form is drawn in two places: wait for both)
    shiny::req(!is.null(get("type")), !is.null(get("dataset")), !is.null(get("where")))
    mr <- get("max_rows")
    list(sheet = "listings", values = list(
      type = get("type"), dataset = get("dataset") %||% "",
      where = get("where") %||% "", sort = get("sort") %||% "", then = get("then") %||% lf_env$last$then,
      # (a text that is no number: refused as one, not an empty field)
      max_rows = if (isTRUE(get("max_rows__bad"))) "?" else if (is.null(mr) || is.na(mr)) "" else as.character(mr)))
  })
  # the refused fields (`bad`: value and message) marked, those now right not
  lf_mark <- function(id, bad) {
    for (k in union(lf_env$marked, names(bad))) {
      session$sendCustomMessage("rp-field-problem", list(id = lf_id(k), msg = bad[[k]]$msg))
    }
    lf_env$marked <- names(bad)
    keep <- Filter(function(x) !identical(x$value, "?"), bad)
    lf_env$refused[[id]] <- if (length(keep)) keep
  }
  # the form's fields into the report's row: only those changed since drawn
  # (or last written); the row's other columns (blank_row, wrap ...) as they are
  .waiting(session, lf_values, ms = 400, drawn = lf_drawn, apply = function(v) {
    id <- lf_env$id
    last <- lf_env$last
    new <- v$values[!vapply(names(v$values), function(k) identical(v$values[[k]], last[[k]]), NA)]
    shiny::removeNotification("lf_form_error")
    if (!length(new)) return(lf_mark(id, list()))
    # (field by field when they do not go in together: a refused one keeps what
    # is typed, says why, and holds up no other; a list shows what the report
    # has again)
    bad <- list()
    # safe: refused or failed all together, each field is tried alone below and says why
    p2 <- tryCatch(.set_listing_form(rv$p, id, new), error = function(e) NULL)
    if (is.null(p2)) {
      p2 <- rv$p
      for (k in names(new)) {
        p3 <- if (k %in% c("type", "dataset")) {
          guarded(.set_listing_form(p2, id, new[k]), note_id = "lf_form_error")
        } else tryCatch(.set_listing_form(p2, id, new[k]), error = function(e) {
          bad[[k]] <<- list(value = new[[k]], was = last[[k]], msg = .error_text(e, t))
          NULL
        })
        if (!is.null(p3)) {
          p2 <- p3
          next
        }
        new[[k]] <- NULL
        if (k %in% c("type", "dataset")) shiny::updateSelectInput(session, lf_id(k), selected = last[[k]])
      }
    }
    lf_env$last[names(new)] <- new
    lf_mark(id, bad)
    if ("dataset" %in% names(new)) for (k in c("where", "sort", "then")) {
      session$sendCustomMessage("rp-disable", list(id = lf_id(k), on = !nzchar(new$dataset)))
    }
    if (identical(p2, rv$p)) return()
    lf_row_note(rv$p, p2, id)
    rv$p <- p2
  })
  # (a data row made for the listing by an edit: said)
  lf_row_note <- function(before, after, id) {
    n <- .listing_rows_made(before, after, id)
    if (length(n)) notify(sprintf(t(.lf_own_row_words), paste(n, collapse = ", ")))
  }
  output$lf_cols_box <- shiny::renderUI({
    shiny::req(identical(lf_type(), "listing"))
    shiny::div(
      class = "rp-b-card",
      shiny::h6(with_tip(t("Columns, in order"),
                         t("vars: variables stacked in the column (| between them); label: \\n breaks the header; width: characters; collapse_repeats: print a repeated value once."))),
      .lf_more_note(rv$p, current(), t),
      rhandsontable::rHandsontableOutput("hot_lf_cols"))
  })
  lf_cols_key <- shiny::reactive(paste("lf_cols", current(), rv$ver,
                                       sep = "|"))
  lf_cols_rows <- .grid_same_rows()
  output$hot_lf_cols <- rhandsontable::renderRHandsontable({
    shiny::req(identical(lf_type(), "listing"))
    id <- current()
    p <- shiny::isolate(rv$p)
    d <- lf_rows(p, "listing_cols", id)
    d$output_id <- NULL
    l <- lf_rows(p, "listings", id)
    cols <- if (nrow(l)) dataset_columns(l$dataset[1L]) else character()
    grids_drawn()
    lf_cols_rows$drew(lf_cols_key(), id, lf_rows(p, "listing_cols", id))
    .grid(d, "listing_cols", lf_cols_key(),
          list(vars = cols, collapse_repeats = .bool), read_only = "more")
  })
  shiny::observeEvent(input$hot_lf_cols, {
    h <- input$hot_lf_cols
    if (is.null(h$changes$changes) &&
        !h$changes$event %in% c("afterCreateRow", "afterRemoveRow")) return()
    if (!lf_cols_rows$same(h, current(), lf_rows(rv$p, "listing_cols", current())) &&
          .grid_old(h, lf_cols_key(), notify, t)) return()
    d <- read_grid(h)
    if (is.null(d)) return()
    p2 <- guarded(set_lf_rows(rv$p, "listing_cols", current(), d))
    # (refused: the table shows the report's own again)
    if (is.null(p2)) grids_drawn(grids_drawn() + 1L) else rv$p <- p2
  })
  lf_key <- shiny::reactive(paste("lf_listings", current(), rv$ver, sep = "|"))
  output$hot_lf_listings <- rhandsontable::renderRHandsontable({
    shiny::req(identical(lf_type(), "listing"))
    id <- current()
    p <- shiny::isolate(rv$p)
    d <- lf_rows(p, "listings", id)
    d$output_id <- NULL
    grids_drawn()
    .grid(d, "listings", lf_key(),
          list(type = listing_types()$type, dataset = shiny::isolate(catalog())$dataset),
          read_only = "content_more")
  })
  lf_edits <- .grid_own_edits()
  shiny::observeEvent(input$hot_lf_listings, {
    h <- input$hot_lf_listings
    if (is.null(h$changes$changes) &&
        !h$changes$event %in% c("afterCreateRow", "afterRemoveRow")) return()
    if (!lf_edits$next_of(h, rv$p, current()) && .grid_old(h, lf_key(), notify, t)) return()
    d <- read_grid(h)
    if (is.null(d)) return()
    p2 <- guarded(set_lf_rows(rv$p, "listings", current(), d))
    if (is.null(p2)) {
      grids_drawn(grids_drawn() + 1L)
    } else {
      # (a grid drawn again says its spare row as an edit: written and drawn
      # once more for it, it would never come to rest)
      if (identical(p2, rv$p)) return()
      lf_row_note(rv$p, p2, current())
      rv$p <- p2
      lf_edits$took(h, rv$p, current())
      bump()
    }
  })
  lf_pv <- shiny::reactiveVal(NULL)
  shiny::observeEvent(current(), {
    if (!identical(lf_pv()$id, current())) lf_pv(NULL)
  })
  lf_show_preview <- function(id) {
    # (a template listing's columns are the template's `columns` argument,
    # not rows of the table: its definition says when they are missing)
    if (!.is_template_listing(rv$p, id) && !nrow(lf_rows(rv$p, "listing_cols", id))) {
      return(lf_pv(list(error = t("The listing has no columns yet: add them to the table of columns (below the form)."))))
    }
    r <- NULL
    shiny::withProgress(message = sprintf(t("Preview of %s"), id), {
      r <- tryCatch(list(pages = preview_listing(current_study(), id)),
                    error = function(e) list(error = .error_text(e, t)))
    })
    r$id <- id
    r$key <- lf_def_key(id)
    lf_pv(r)
  }
  # what the preview was made from: as a figure's, and the listing's rows and
  # columns; the pane says when it has changed
  # safe: a definition that does not hold has no print; its preview says why
  lf_def_key <- function(id) tryCatch(.listing_print(current_study(), id), error = function(e) NULL)
  output$lf_preview_out <- shiny::renderUI({
    # a template listing with a required argument empty (no columns left):
    # said, and no old pages to preview again
    id <- current()
    tp <- if (!is.null(id)) .tpl_of(rv$p, id)
    miss <- if (!is.null(tp) && .is_template_listing(rv$p, id)) .tpl_missing(tp$name, tp$args, rv$p$spec$study)
    if (length(miss)) return(tpl_missing_alert(tpl_missing_items(id)))
    r <- lf_pv()
    if (is.null(r)) {
      return(run_made_note(id) %||% shiny::p(class = "small text-muted",
                      t("Trial run shows the listing's first pages.")))
    }
    if (!is.null(r$error)) {
      return(shiny::div(class = "alert alert-danger py-1 small",
                        shiny::tags$pre(class = "mb-0", style = "white-space: pre-wrap;", r$error)))
    }
    shiny::tagList(
      if (!is.null(r$key) && !identical(r$key, lf_def_key(r$id))) {
        shiny::p(class = "small text-warning mb-1", t("Changed since this preview"))
      },
      shiny::p(class = "small text-muted",
               sprintf(t("%d pages"), length(r$pages))),
      preview_html(r$pages, max_pages = 2L, align = "left"))
  })
  .srv_keep(environment())
}
