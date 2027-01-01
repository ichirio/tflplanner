# app_server(): the card of the report's code lists, at the top of its data
# step -- one place for every kind of report (R/codelists.R).  Run in
# app_server()'s environment (.srv_part()); what it makes is copied back
# there for the parts after it (.srv_keep()).
.srv_codelists <- function() {
  # every code list of the report, in a dialog
  cl_dialog <- .codelist_dialog_server(
    input, output, session, "cl21", rv, report = current, t = t, notify = notify,
    guarded = guarded, bump = bump, read_grid = read_grid,
    grids_drawn = grids_drawn, has_study = has_study)
  # how the report's data is made (NULL: the step has no data of the
  # definition, so no card)
  rep_cl_place <- function() {
    id <- current()
    if (is.null(id) || !has_study() || step_is_code("data")) return(NULL)
    kind <- report_kind()
    if (!kind %in% c("table", "listing", "figure") ||
        (kind != "table" && step_is_code("content"))) return(NULL)
    if (!is.null(.tpl_of(rv$p, id))) "template" else kind
  }
  # the analysis data a template report makes, as tflspec resolves them
  rep_cl_tpl_rows <- function() .tpl_resolved(rv$p, current())$ard$analysis_data
  # the columns it knows: what a list can be started for (the dialog's too)
  rep_cl_vars <- function() {
    place <- rep_cl_place()
    if (is.null(place)) return(character())
    id <- current()
    cols_of <- function(ds) unlist(lapply(ds, dataset_columns))
    if (place == "template") {
      return(unique(cols_of(.tpl_row_datasets(rep_cl_tpl_rows()))))
    }
    if (place == "listing") {
      cols <- unlist(lapply(lf_rows(rv$p, "listing_cols", id)$vars, .split_bar))
      return(unique(c(names(rep_cl_lf_data()), cols)))
    }
    # a table's, a figure's: the datasets it reads, what its analysis data
    # add, make and keep -- and the form's, when one is open
    ad <- .adata_rows(rv$p, id)
    made <- lapply(seq_len(nrow(ad)), function(i) {
      c(.split_bar(ad$add[i]), .split_bar(ad$keep[i]),
        vapply(.drv_read_all(ad$derive[i]), function(x) x$name, ""))
    })
    form <- if (place == "table" && !is.null(adata_edit())) {
      c(adata_cols(adata_root(input$adata_from %||% "")),
        vapply(.drv_read_all(adata_derive_now()), function(x) x$name, ""),
        input$adata_add, input$adata_keep)
    }
    unique(c(cols_of(.report_datasets(rv$p, id, place)), unlist(made), form))
  }
  rep_cl_lf_data <- function() {
    l <- lf_rows(rv$p, "listings", current() %||% "")
    if (!nrow(l) || .is_blank(l$dataset[1L])) return(NULL)
    .rows_where(an_data(l$dataset[1L]), l$where[1L])
  }
  # the data the lists are compared with (read only when there is a list):
  # the rows the data step keeps
  rep_cl_data <- function() {
    switch(rep_cl_place() %||% "",
      template = .tpl_kept_data(rep_cl_tpl_rows(), .study_set_rows(rv$p), an_data),
      listing = rep_cl_lf_data(),
      # (a table's: the analysis data of the open form)
      table = if (!is.null(adata_edit())) {
        ds <- adata_root(input$adata_from %||% "")
        if (!.is_blank(ds)) .rows_where(an_data(ds), adata_where_now())
      })
  }
  rep_cl_ids <- .codelist_part_ids("rep_cl", "cl21")
  rep_cl_part <- .codelist_part_server(
    input, output, rv, current, rep_cl_ids, vars = rep_cl_vars, data = rep_cl_data,
    title = function() sprintf(t("Code lists: the columns of %s's data"), current()),
    dialog = cl_dialog, t = t, notify = notify, guarded = guarded, bump = bump,
    has_study = has_study, read_grid = read_grid, grids_drawn = grids_drawn)
  output$rep_cl <- shiny::renderUI({
    shiny::req(!is.null(rep_cl_place()))
    cl <- sheet_rows(rv$p, "codelists", current())
    .codelist_part_ui(
      .codelist_lines(cl), rep_cl_part$missing(), t, rep_cl_ids,
      t("Used in this report only (the study's code lists are on the Data tab). The program puts them on the data where it is made (set_levels()): each column a factor in the list's order, its values the labels. A value a list does not have stops the program."),
      open = rep_cl_part$open(), others = .codelist_others(cl, rep_cl_vars()),
      held = .codelist_held_lines(rv$p, current()))
  })
  .srv_keep(environment())
}
