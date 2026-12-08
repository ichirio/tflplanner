#' The legend's place and look of KM curves (a sample part function)
#'
#' A sample of a series function and its definition (tflspec_v1/R/): any R
#' function of the series becomes a card once its roxygen has a
#' `@section tflspec:` (its dictionary entry, below).  It is a part function: one card among
#' the template's other cards (sample_km_hybrid).  tflspec_v1's
#' templates build this with cards (km_1's derive and `theme` card), the template to use; this
#' sample shows how a company defines a function of its own, and may be
#' deleted from its copy of the series.
#'
#' @param position bottom, right, top, inside or none.
#' @param inside The corner of an inside legend: top_right, top_left,
#'   bottom_right or bottom_left.
#' @param title The legend's title; empty for none.
#' @return A ggplot2 theme.
#' @section tflspec:
#' ```yaml
#' # label: the card's title in the card editor and the dictionary (en, ja).
#' label: {en: "Legend (KM)"}
#' # description: one line saying what the function does (the editor's
#' # help, the AI kit's dictionary).
#' description: "The legend's place, an inside legend's corner and box, and its title shown or not."
#' # figure: for a figure's function, what it adds: plot (it starts the
#' # figure), layer, scale, theme ...; a table's function has none.
#' figure: theme
#' # stage: where its card goes in the content: mapping (it makes the
#' # table's plan or the plot), finishing (it changes them), output.
#' stage: finishing
#' # rank: its place in the recommended order of the cards (lower first).
#' rank: 701
#' # args: an argument's type (the card's widget and the check).  The
#' # names and defaults come from the function's formals, the help from
#' # @param: write only what they cannot say.
#' args:
#'   position: {type: "enum[bottom|right|top|inside|none]"}
#'   inside: {type: "enum[top_right|top_left|bottom_right|bottom_left]"}
#'   title: {type: string}
#' ```
sample_km_legend_theme <- function(position = "bottom", inside = "top_right", title = NULL) {
  th <- list(legend.position = position)
  if (identical(position, "inside")) {
    corner <- list(top_right = c(0.98, 0.98, 1, 1), top_left = c(0.02, 0.98, 0, 1),
                   bottom_right = c(0.98, 0.02, 1, 0), bottom_left = c(0.02, 0.02, 0, 0))[[inside]]
    th <- c(th, list(legend.position.inside = corner[1:2], legend.justification = corner[3:4],
                     legend.background = ggplot2::element_rect(colour = "black", fill = "white",
                                                               linewidth = 0.3)))
  }
  th$legend.title <- if (length(title)) ggplot2::element_text() else ggplot2::element_blank()
  do.call(ggplot2::theme, th)
}
