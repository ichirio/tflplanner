# The Data tab's Code lists (1-7-1, 1-7-1-1): the study's code lists in one
# place, where each comes from, and one list's values when its row is
# clicked.  Shown only: study_codelists() and study_codelist() say what is
# there; a list is changed by set_study_codelist() or in spec/defaults.yml.

# Where a list comes from, in words (study_codelists()'s `from`)
.scl_from_words <- c(series = "As the series has it", changed = "The series', changed in this study",
                     added = "Added in this study", define = "define.xml")

# The Data tab's page
.scl_page <- function(t, head) {
  title <- t("codelists: code list")
  bslib::nav_panel(
    title, value = "codelists",
    head(title, t("The values of a variable, their order and their labels, for every report of the study. A report with a code list of its own uses its own. A click on a list shows its values.")),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, xl = c(8, 4)),
      DT::DTOutput("scl_list", height = "auto", fill = FALSE),
      shiny::uiOutput("scl_values")))
}

# The lists as the table shows them
.scl_table <- function(d, t) {
  bars <- function(x) ifelse(is.na(x), "-", gsub(" | ", ", ", x, fixed = TRUE))
  v <- data.frame(d$name, bars(d$variables), d$n, t(unname(.scl_from_words[d$from])),
                  bars(d$own_list), stringsAsFactors = FALSE)
  names(v) <- t(c("Name", "Variables", "Number of values", "From", "Reports with their own list"))
  v
}

# One list's card: its values in their order.  A value the series' list has
# not is said in a changed list only (an added list has none to compare)
.scl_card <- function(name, from, d, t) {
  own <- identical(from, "changed") & d$in_series %in% FALSE
  cell <- function(...) shiny::tags$td(class = "py-1", ...)
  bslib::card(
    bslib::card_header(shiny::strong(name), " ",
                       shiny::span(class = "small text-muted", t(unname(.scl_from_words[from])))),
    shiny::tags$table(
      class = "table table-sm mb-0",
      shiny::tags$thead(shiny::tags$tr(lapply(c("", t("Value"), t("Label")), shiny::tags$th))),
      shiny::tags$tbody(lapply(seq_len(nrow(d)), function(i) {
        shiny::tags$tr(
          cell(class = "text-muted text-end", i), cell(shiny::code(d$value[i])),
          cell(d$label[i], if (own[i]) {
            shiny::span(class = "badge text-bg-light ms-1", t("not in the series' list"))
          }))
      }))))
}

# Run in app_server()'s environment (.srv_part())
.srv_study_codelists <- function() {
  # (read when its page is looked at: the planner changes at every edit)
  scl_shown <- shiny::reactive(has_study() && identical(input$nav, "study_data") &&
                                 identical(input$data_nav, "codelists"))
  scl_lists <- shiny::reactive({
    shiny::req(scl_shown())
    guarded(study_codelists(rv$p))
  })
  output$scl_list <- DT::renderDT({
    d <- scl_lists()
    shiny::req(!is.null(d))
    was <- shiny::isolate(scl_name())
    at <- match(was %||% NA_character_, d$name)
    .dt(.scl_table(d, t), selection = list(mode = "single", selected = if (!is.na(at)) at),
        language = list(emptyTable = t("The study has no code list.")))
  }, server = FALSE)
  scl_name <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$scl_list_rows_selected, {
    d <- scl_lists()
    scl_name(d$name[input$scl_list_rows_selected])
  })
  output$scl_values <- shiny::renderUI({
    d <- scl_lists()
    at <- match(scl_name() %||% NA_character_, d$name)
    if (is.na(at)) return(shiny::p(class = "small text-muted", t("Click a list to see its values.")))
    .scl_card(d$name[at], d$from[at], study_codelist(rv$p, d$name[at]), t)
  })
}
