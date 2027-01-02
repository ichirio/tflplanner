# app_server(): first table -- moved from R/app.R as it was.  Run in
# app_server()'s environment (.srv_part()); what it makes is copied back
# there for the parts after it (.srv_keep()).
.srv_first_table <- function() {
  # a copy or a new name, with its note of what an ID the TOC plans keeps
  plan_said <- function(expr) {
    withCallingHandlers(guarded(expr), tflplanner_plan_note = function(n) notify(.plan_note_text(n$notes, t)))
  }
  shiny::observeEvent(input$copy, {
    if (need_current() && !leave_stop()) ask_id(sprintf(t("Copy %s"), current()), "copy_ok",
                               paste0(current(), "_2"))
  })
  shiny::observeEvent(input$copy_ok, {
    if (!dlg_require(c(modal_id = t("Report ID (output_id)")))) return()
    id <- trimws(input$modal_id)
    # (pressed twice: the second is the same copy again)
    if (identical(dlg_made$id, id)) return()
    after_id_change(plan_said(copy_output(rv$p, current(), id)), id)
  })
  shiny::observeEvent(input$rename, {
    if (need_current() && !leave_stop()) ask_id(sprintf(t("Rename %s"), current()),
                               "rename_ok", current())
  })
  shiny::observeEvent(input$rename_ok, {
    if (!dlg_require(c(modal_id = t("Report ID (output_id)")))) return()
    id <- trimws(input$modal_id)
    was <- rv$p
    from <- current()
    p <- plan_said(rename_output(was, from, id))
    if (!is.null(p) && !identical(from, id)) renamed_note(was, from)
    after_id_change(p, id)
  })
  shiny::observeEvent(input$remove, {
    if (!need_current() || leave_stop()) return()
    readers <- .figs_reading_table(rv$p, current())
    shiny::showModal(shiny::modalDialog(
      title = sprintf(t("Delete %s"), current()),
      t("Its definition, its ARD program and its line in the TOC go when you save. Its report program and outputs stay on disk."),
      if (length(readers)) shiny::p(class = "text-danger mt-2 mb-0",
        sprintf(t("%s print numbers from its ARD: they will have none until their step %s names another table."),
                paste(readers, collapse = ", "), .step_no("ard"))),
      footer = shiny::tagList(
        shiny::modalButton(t("Cancel")),
        .btn("remove_ok", t("Delete"), class = "btn-danger"))))
  })
  shiny::observeEvent(input$remove_ok, {
    p <- guarded(remove_output(rv$p, current()))
    if (!is.null(p)) rv$p <- p
    shiny::removeModal()
    bump()
  })
  move <- function(by) {
    id <- current()
    if (is.null(id)) return()
    ids <- output_ids(rv$p)
    i <- match(id, ids)
    j <- i + by
    if (is.na(i) || j < 1L || j > length(ids)) return()
    ids[c(i, j)] <- ids[c(j, i)]
    p <- guarded(.set_list_order(rv$p, ids))
    if (!is.null(p)) rv$p <- p
  }
  shiny::observeEvent(input$up, move(-1L))
  shiny::observeEvent(input$down, move(1L))
  # the whole list in its ids' order, asked first (the order is the order
  # the reports are made in)
  shiny::observeEvent(input$sort_ids, {
    ids <- output_ids(rv$p)
    moved <- sum(ids != .natural_order(ids))
    if (!moved) {
      notify(t("The reports are in their ids' order already."))
      return()
    }
    shiny::showModal(shiny::modalDialog(
      title = t("Sort the reports by ID?"),
      sprintf(t("%d of %d reports move: the list goes in its ids' order, by the numbers in the id (T-14-1-2 before T-14-1-10, T-14-0-1 before F-14-2-1), then its letters. The list's order is the order the reports are made in; the up and down arrows still move one."),
              moved, length(ids)),
      footer = shiny::tagList(
        shiny::modalButton(t("Cancel")),
        .btn("sort_ids_ok", t("Sort"), class = "btn-primary"))))
  })
  shiny::observeEvent(input$sort_ids_ok, {
    shiny::removeModal()
    p <- guarded(sort_outputs(rv$p))
    if (!is.null(p)) rv$p <- p
  })

  # -- data ----------------------------------------------------------------
  data_ver <- shiny::reactiveVal(0L)
  data_files <- shiny::reactive({
    data_ver()
    input$data_refresh
    # (the folder is looked at again at a save)
    rv$save_ver
    shiny::req(has_study())
    study_files(rv$study, "data")
  })
  # the folder open (the pill): where Add files puts them
  data_pill <- shiny::reactive(input$data_pill %||% "adam")
  # the catalog's rows of the folder open whose file is there (1-10-1-2;
  # the file in another form counts, 1-10-4): by their file's folder.  The
  # rows with no file are not shown, and stay in the catalog as they are.
  ds_sub <- shiny::reactive({
    shiny::req(has_study())
    data_files()
    d <- ard_rows(rv$p, "datasets", "")
    d[.dataset_pill(d$path, d$level) == data_pill() &
        .dataset_file_there(rv$study$path, d$path), , drop = FALSE]
  })
  # the rows the grid shows, by dataset and path: an edit goes back to them
  # (.datasets_put_back()), never to a row not shown
  ds_shown <- new.env()
  ds_shown$keys <- character()
  ds_shown$told <- character()
  ds_keys <- function(d) paste(d$dataset, d$path, sep = "\r")
  # the grid is the catalog's rows of the folder, with the file's size beside
  # (display only: it is not written back)
  ds_key <- shiny::reactive(paste("datasets", data_pill(), rv$ver, data_ver(), sep = "|"))
  output$hot_ard_datasets <- rhandsontable::renderRHandsontable({
    shiny::req(has_study())
    grids_drawn()
    key <- ds_key()
    d <- shiny::isolate(ds_sub())
    lay <- study_layout()
    f <- shiny::isolate(data_files())
    mine <- f[f$folder == lay[[data_pill()]], , drop = FALSE]
    ds_shown$keys <- ds_keys(d)
    # no dataset with a file in the folder: the request to add files instead
    shiny::req(nrow(d) > 0L)
    p <- .data_file(rv$study$path,
                    vapply(d$path, function(x) .dataset_delivered(rv$study$path, x), ""))
    d$then <- NULL
    d$size_kb <- sprintf("%.1f", file.size(p) / 1024)
    # a file outside the study folder (ADaM kept elsewhere), said (its
    # folder under the grid)
    out <- .data_outside(rv$study$path, d$path)
    if (any(out)) d$where <- ifelse(out, t("outside the study folder"), "")
    h <- .grid(d, "datasets", key,
               list(path = file.path(mine$folder, mine$file)),
               closed = character(), select = TRUE)
    h <- suppressWarnings(rhandsontable::hot_col(h, "size_kb", readOnly = TRUE))
    if (any(out)) h <- suppressWarnings(rhandsontable::hot_col(h, "where", readOnly = TRUE))
    h
  })
  shiny::observeEvent(input$hot_ard_datasets, {
    h <- input$hot_ard_datasets
    if (is.null(h$changes$changes) &&
        !h$changes$event %in% c("afterCreateRow", "afterRemoveRow")) return()
    if (.grid_old(h, ds_key(), notify, t)) return()
    d <- read_grid(h)
    if (is.null(d)) return()
    d$size_kb <- d$where <- NULL
    d <- .drop_blank_rows(d)
    # a new row of ADaM / SDTM is of that level (it stays under its pill)
    lv <- c(adam = "ADaM", sdtm = "SDTM")[data_pill()]
    if (!is.na(lv)) {
      blank <- (is.na(d$path) | !nzchar(d$path)) & (is.na(d$level) | !nzchar(d$level))
      d$level[blank] <- lv
    }
    full <- ard_rows(rv$p, "datasets", "")
    shown <- ds_keys(full) %in% ds_shown$keys
    d$then <- .datasets_then(full[shown, , drop = FALSE], d)
    if (is.null(grid_write(rv$p <- set_ard_rows(
      rv$p, "datasets", "", .datasets_put_back(full, d, data_pill(), shown))))) return()
    ds_shown$keys <- ds_keys(d)
    went <- setdiff(full$dataset[!is.na(full$then)], c(d$dataset[!is.na(d$then)], full$dataset[!shown]))
    if (length(went)) notify(sprintf(t("The R code of %s (ADaM pre-processing) went with it."), paste(went, collapse = ", ")), "warning")
    # a row typed whose file is not there: it leaves the list when the list
    # is drawn again (said once a row)
    nm <- ifelse(is.na(d$dataset) | !nzchar(d$dataset), d$path, d$dataset)
    gone <- setdiff(nm[!.dataset_file_there(rv$study$path, d$path)], ds_shown$told)
    if (length(gone)) {
      ds_shown$told <- c(ds_shown$told, gone)
      notify(sprintf(t("%s: kept in the data catalog, and listed here once its file is there."),
                     paste(gone, collapse = ", ")))
    }
  })
  # no dataset of the folder has a file (1-10-1-3): say to add files
  output$data_empty <- shiny::renderUI({
    shiny::req(has_study())
    if (nrow(ds_sub())) return(NULL)
    shiny::tagList(
      # (the grid's place, which fills the card, given up while it is empty)
      shiny::tags$style("#hot_ard_datasets { display: none; }"),
      shiny::div(class = "alert alert-info py-2 small mb-2",
                 sprintf(t("No dataset with a file in %s yet. Add the files below (Add files), or put them in the folder and press Refresh."),
                         paste0(study_layout()[[data_pill()]], "/"))))
  })
  # the files of the folder that have no row, and the names that have
  # several files (the row uses one)
  output$catalog_files_note <- shiny::renderUI({
    shiny::req(has_study())
    f <- data_files()
    lay <- study_layout()
    f <- f[f$folder == lay[[data_pill()]] &
             tolower(tools::file_ext(f$file)) %in% .data_exts, , drop = FALSE]
    rel <- file.path(f$folder, f$file)
    d <- .study_rows(rv$p, "datasets")
    bare <- rel[!rel %in% d$path & !.dataset_name(f$file) %in% d$dataset]
    cl <- catalog_name_clashes(rv$p, data_files())
    cl <- cl[cl$dataset %in% .dataset_name(f$file), , drop = FALSE]
    # the folders outside the study folder the rows of this folder read
    mine <- ds_sub()$path
    away <- unique(dirname(.data_file(rv$study$path, mine[.data_outside(rv$study$path, mine)])))
    shiny::tagList(
      if (length(away)) shiny::p(
        class = "small text-muted mt-1 mb-0",
        sprintf(t("Outside the study folder: %s"), paste0(away, "/", collapse = ", "))),
      if (length(bare)) shiny::p(
        class = "small text-muted mt-1 mb-0",
        sprintf(t("Files with no row yet: %s (Refresh makes the rows)."),
                paste(bare, collapse = ", "))),
      if (nrow(cl)) shiny::p(
        class = "small text-warning mt-1 mb-0",
        sprintf(t("More than one file of a name: %s. The row uses the file in its path; choose another there."),
                paste(unique(cl$dataset), collapse = ", "))),
      if (anyDuplicated(d$dataset[!is.na(d$dataset)])) shiny::p(
        class = "small text-warning mt-1 mb-0",
        sprintf(t("A dataset name is in the catalog twice: %s. Only the first row is read."),
                paste(unique(d$dataset[duplicated(d$dataset)]), collapse = ", "))))
  })
  output$data_folder_where <- shiny::renderUI(shiny::code(paste0(study_layout()[[data_pill()]], "/")))
  shiny::observeEvent(input$data_upload, {
    f <- input$data_upload
    dest <- file.path(rv$study$path, study_layout()[[data_pill()]])
    dir.create(dest, recursive = TRUE, showWarnings = FALSE)
    there <- file.exists(file.path(dest, f$name))
    ok <- file.copy(f$datapath, file.path(dest, f$name), overwrite = TRUE)
    data_ver(data_ver() + 1L)
    if (any(ok & !there)) {
      notify(sprintf(t("%d files added to %s"), sum(ok & !there), study_layout()[[data_pill()]]))
    }
    if (any(ok & there)) {
      notify(sprintf(t("Replaced in %s: %s"), study_layout()[[data_pill()]], paste(f$name[ok & there], collapse = ", ")))
    }
    to_catalog()
  })
  shiny::observeEvent(input$data_refresh, to_catalog(), ignoreInit = TRUE)
  .srv_keep(environment())
}
