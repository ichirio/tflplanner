# [Study] -> the Study code lists card (#706, #933): on the left the
# study's lists, on the right the open list's values; the server is
# R/srv_study_codelists.R
.study_codelists_card <- function(t) {
  bslib::card(
    bslib::card_header(with_tip(
      paste0(t("Study code lists"), " (defaults.yml codelists:)"),
      t("The study's code lists (spec/defaults.yml codelists:). A report uses one by its name ({list: SEX}), all its values or those it picks. Its values and labels are changed only here. They come from the company standards or are typed in: company -> study -> report."))),
    shiny::uiOutput("scl_note"),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(6, 6)),
      shiny::div(
        DT::DTOutput("scl_lists"),
        shiny::div(
          class = "d-flex flex-wrap gap-2 mt-2",
          .btn("scl_new", t("New list...")),
          .btn("scl_company", t("From the company standards...")),
          .btn("scl_remove", t("Remove the list"), class = "btn-sm btn-outline-danger"))),
      shiny::div(
        shiny::h6(shiny::textOutput("scl_open_title", inline = TRUE)),
        rhandsontable::rHandsontableOutput("hot_scl"),
        shiny::uiOutput("scl_refs"),
        shiny::p(class = "small text-muted mt-2",
                 t("value: the code in the ADaM data; label: what the reports print; order: its place. Save to keep a change.")))))
}
