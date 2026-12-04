# app_server(): [Study] -> Study code lists (#706, #933).  Run in
# app_server()'s environment (.srv_part()).  On the left the study's lists
# (spec/defaults.yml `codelists:`), on the right the open list's values; a
# new list typed in, lists taken in from the company standards, a list
# taken out.  A change a report's reference would lose (a list it refers
# to, a value it picks) is not made: it is said, with the reports.  A
# company list that differs from the study's is shown, not written over.
# Every change is an edit of the study: on disk at the next save
# (R/study_codelists.R).
.srv_study_codelists <- function() {
  scl <- shiny::reactiveValues(open = NULL, drawn = 0L, company = NULL)
  redraw <- function() scl$drawn <- shiny::isolate(scl$drawn) + 1L
  summary_now <- shiny::reactive({
    shiny::req(has_study())
    .scl_summary(rv$p)
  })
  # the open list: the one clicked, else the first
  open_name <- shiny::reactive({
    s <- summary_now()
    if (!is.null(scl$open) && scl$open %in% s$name) scl$open else if (nrow(s)) s$name[1L]
  })
  set_lists <- function(cl, done = NULL) {
    msgs <- .scl_guard(rv$p, cl, t = t)
    if (length(msgs)) {
      notify(paste(msgs, collapse = "\n"), "warning")
      redraw()
      return(FALSE)
    }
    p2 <- guarded(.scl_set(rv$p, cl, t = t))
    if (is.null(p2)) {
      redraw()
      return(FALSE)
    }
    rv$p <- p2
    if (!is.null(done)) notify(done)
    TRUE
  }
  output$scl_note <- shiny::renderUI({
    shiny::req(has_study())
    if (is.null(rv$p$spec)) {
      return(shiny::div(class = "alert alert-warning py-1 px-2 small",
                        t("This study has no YAML spec: save it once, then its code lists can be changed here.")))
    }
    if (!nrow(summary_now())) {
      shiny::p(class = "small text-muted", t("The study has no code lists yet."))
    }
  })
  output$scl_lists <- DT::renderDT({
    s <- summary_now()
    d <- stats::setNames(s, c(t("Name"), t("Values"), t("First values"), t("Reports")))
    sel <- match(shiny::isolate(open_name()), s$name)
    DT::datatable(d, rownames = FALSE,
                  selection = list(mode = "single", selected = if (!is.na(sel)) sel),
                  class = "compact", options = list(dom = "t", paging = FALSE, ordering = FALSE, autoWidth = FALSE))
  })
  shiny::observeEvent(input$scl_lists_rows_selected, {
    s <- summary_now()
    i <- input$scl_lists_rows_selected
    if (length(i) == 1L && i <= nrow(s)) scl$open <- s$name[i]
  })
  output$scl_open_title <- shiny::renderText({
    nm <- open_name()
    if (is.null(nm)) "" else sprintf(t("Values of %s"), nm)
  })
  grid_key <- shiny::reactive(paste("scl", open_name() %||% "", scl$drawn, sep = "|"))
  output$hot_scl <- rhandsontable::renderRHandsontable({
    nm <- open_name()
    shiny::req(nm)
    grids_drawn()
    x <- shiny::isolate(.scl_lists(rv$p))[[nm]]
    d <- .scl_list_rows(x)
    .grid(d, "study_codelists", grid_key(), list())
  })
  shiny::observeEvent(input$hot_scl, {
    h <- input$hot_scl
    if (is.null(h$changes$changes) &&
        !h$changes$event %in% c("afterCreateRow", "afterRemoveRow")) return()
    if (!identical(h$params$planner_key, shiny::isolate(grid_key()))) return()
    nm <- open_name()
    d <- read_grid(h)
    if (is.null(d) || is.null(nm)) return()
    x <- guarded(.scl_rows_list(d, nm, t = t))
    if (is.null(x)) return(redraw())
    cl <- .scl_lists(rv$p) %||% list()
    if (identical(unclass(x), unclass(cl[[nm]]))) return()
    if (!length(x)) {
      notify(sprintf(t("%s keeps at least one value: to take the list out, press [Remove the list]."), nm),
             "warning")
      return(redraw())
    }
    set_lists(.scl_put(cl, nm, x))
  })
  # under the grid: the reports that refer to the open list, and those with
  # their own list of a variable of its name (theirs replaces the study's)
  output$scl_refs <- shiny::renderUI({
    nm <- open_name()
    shiny::req(nm)
    refs <- .scl_refs(rv$p)
    refs <- refs[refs$list == nm, , drop = FALSE]
    own <- .scl_own_reports(rv$p, nm)
    one <- function(i) {
      if (is.na(refs$codes[i])) sprintf(t("%s (%s: all values)"), refs$output_id[i], refs$variable[i]) else
        sprintf(t("%s (%s: %s)"), refs$output_id[i], refs$variable[i], refs$codes[i])
    }
    shiny::tagList(
      shiny::div(class = "small mt-2",
                 if (nrow(refs)) {
                   sprintf(t("Reports that refer to it: %s"),
                           paste(vapply(seq_len(nrow(refs)), one, ""), collapse = ", "))
                 } else {
                   shiny::span(class = "text-muted", t("No report refers to it."))
                 }),
      if (length(own)) {
        shiny::div(class = "small text-muted",
                   sprintf(t("Reports with their own list of %s, which replaces this one for them: %s"),
                           nm, paste(own, collapse = ", ")))
      })
  })
  # a new list: its name and its values typed in
  shiny::observeEvent(input$scl_new, {
    if (!has_study()) return(notify(t("Open a study first"), "warning"))
    shiny::showModal(shiny::modalDialog(
      title = t("New code list"), easyClose = TRUE,
      shiny::textInput("scl_new_name", paste0(t("Name"), " (codelists: <name>)"), width = "100%"),
      shiny::textAreaInput("scl_new_values", t("Values: one a line, a value or value = label"),
                           rows = 6, width = "100%"),
      footer = shiny::tagList(shiny::modalButton(t("Cancel")),
                              .btn("scl_new_ok", t("Add"), class = "btn-primary"))))
  })
  shiny::observeEvent(input$scl_new_ok, {
    nm <- trimws(input$scl_new_name %||% "")
    cl <- .scl_lists(rv$p) %||% list()
    if (!.scl_name_ok(nm)) {
      return(notify(t("A list's name is a letter, then letters, digits, _ or ."), "warning"))
    }
    if (!is.null(cl[[nm]])) return(notify(sprintf(t("The study has a list %s already."), nm), "warning"))
    x <- guarded(.scl_rows_list(.scl_typed_rows(input$scl_new_values), nm, t = t))
    if (is.null(x)) return()
    if (!length(x)) return(notify(t("Type at least one value."), "warning"))
    if (set_lists(.scl_put(cl, nm, x), sprintf(t("%s is added. Save to keep it."), nm))) {
      scl$open <- nm
      shiny::removeModal()
    }
  })
  # a list taken out (not one a report refers to)
  shiny::observeEvent(input$scl_remove, {
    nm <- open_name()
    if (is.null(nm)) return()
    set_lists(.scl_put(.scl_lists(rv$p), nm, NULL), sprintf(t("%s is taken out. Save to keep it."), nm))
  })
  # from the company standards: each set with how it stands against the
  # study's; the new ones are taken in, one that differs is shown
  shiny::observeEvent(input$scl_company, {
    if (!has_study()) return(notify(t("Open a study first"), "warning"))
    company <- guarded(.scl_company(standard_codelists()))
    if (is.null(company)) return()
    if (!length(company)) return(notify(t("The company standards have no code lists."), "warning"))
    scl$company <- company
    cl <- .scl_lists(rv$p) %||% list()
    st <- vapply(names(company), function(s) as.character(.scl_compare(cl[[s]], company[[s]])), "")
    what <- c(new = t("new"), same = t("the same as the study's"),
              differs = t("differs from the study's: not taken in"))
    shiny::showModal(shiny::modalDialog(
      title = t("Code lists from the company standards"), easyClose = TRUE, size = "l",
      shiny::checkboxGroupInput(
        "scl_company_sets", NULL,
        choiceNames = sprintf("%s (%s)", names(company), what[st]),
        choiceValues = names(company), selected = names(company)[st == "new"]),
      shiny::p(class = "small text-muted",
               t("A list the study has already is never written over: one that differs is shown, and stays as the study has it. Change it in the grid if the study should follow the company.")),
      footer = shiny::tagList(shiny::modalButton(t("Cancel")),
                              .btn("scl_company_ok", t("Take in"), class = "btn-primary"))))
  })
  shiny::observeEvent(input$scl_company_ok, {
    company <- scl$company
    sets <- intersect(input$scl_company_sets %||% character(), names(company))
    if (!length(sets)) return(notify(t("Choose at least one."), "warning"))
    p2 <- guarded(.scl_take_company(rv$p, company, sets, t = t))
    if (is.null(p2)) return()
    taken <- attr(p2, "taken")
    differs <- attr(p2, "differs")
    attributes(p2)[c("taken", "same", "differs")] <- NULL
    rv$p <- p2
    if (length(taken)) {
      notify(sprintf(t("Taken in: %s. Save to keep them."), paste(taken, collapse = ", ")))
      scl$open <- taken[1L]
    }
    if (!length(differs)) {
      shiny::removeModal()
      if (!length(taken)) notify(t("Nothing to take in: the study has the same lists."))
      return()
    }
    cl <- .scl_lists(rv$p)
    shiny::showModal(shiny::modalDialog(
      title = t("Lists that differ from the company's"), easyClose = TRUE, size = "l",
      shiny::p(class = "small", t("These stay as the study has them. Each value that is not the same:")),
      lapply(differs, function(s) {
        r <- attr(.scl_compare(cl[[s]], company[[s]]), "rows")
        shiny::tagList(
          shiny::h6(class = "mt-3", s),
          .scl_diff_table(r, t))
      }),
      footer = shiny::modalButton(t("Close"))))
  })
}

# The values typed in the new list's box as grid rows: one a line, a value
# or "value = label"; blank lines skipped
.scl_typed_rows <- function(text) {
  lines <- trimws(strsplit(text %||% "", "\n", fixed = TRUE)[[1L]])
  lines <- lines[nzchar(lines)]
  has <- grepl("=", lines, fixed = TRUE)
  data.frame(value = trimws(ifelse(has, sub("=.*$", "", lines), lines)),
             label = ifelse(has, trimws(sub("^[^=]*=", "", lines)), NA_character_),
             order = as.character(seq_along(lines)), stringsAsFactors = FALSE)
}

# The values of a list that differ from the company's, as a table
.scl_diff_table <- function(r, t = identity) {
  pl <- function(x) ifelse(is.na(x), "-", x)
  head <- shiny::tags$tr(shiny::tags$th(t("Value")), shiny::tags$th(t("The study's label")),
                         shiny::tags$th(t("The company's label")), shiny::tags$th(t("Place (study / company)")))
  body <- lapply(seq_len(nrow(r)), function(i) {
    shiny::tags$tr(shiny::tags$td(r$value[i]), shiny::tags$td(r$study[i]), shiny::tags$td(r$company[i]),
                   shiny::tags$td(paste(pl(r$study_order[i]), "/", pl(r$company_order[i]))))
  })
  shiny::tags$table(class = "table table-sm small", shiny::tags$thead(head), shiny::tags$tbody(body))
}
